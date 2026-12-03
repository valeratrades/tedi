//! Accounts: each viewer's GitHub is the connection their gate's account holds ([`super::connections`]). What its
//! token reaches through the App's installations is all they see, and they act as it there.

use std::{
	collections::{BTreeMap, BTreeSet},
	path::PathBuf,
};

use color_eyre::eyre::{Result, WrapErr as _, bail, eyre};
use dioxus::server::http::HeaderMap;
use jiff::Timestamp;
use serde::{Deserialize, Serialize};
use tedi_task_operations::{
	github::{self, RepoHead, client::Actor},
	reach::Reach,
};
use tokio::sync::Mutex;

use super::{
	Viewer,
	connections::{Connected, Connections, Unconnected},
	settings, signed,
};
use crate::api::{self, Outcome, Stored};

pub async fn account(headers: &HeaderMap) -> Result<api::Account> {
	let connections = connections()?;
	let Some(key) = signed(headers)? else {
		return Ok(api::Account {
			login: None,
			unusable: Some("you are not signed in: sign in, then connect your GitHub".to_string()),
			manage: connections.page().map(str::to_owned),
			consent: None,
			scopes: Vec::new(),
		});
	};
	let connected = connections.of(&key, false).await?;
	let account = read(&key)?.unwrap_or_default(); // not pulled yet: it reaches nothing of its own
	Ok(api::Account {
		login: connected.as_ref().ok().map(|c| c.login.clone()),
		consent: match &connected {
			Err(Unconnected::NotConsented(page)) => Some(page.clone()),
			_ => None,
		},
		unusable: connected.err().map(|why| why.to_string()),
		manage: connections.page().map(str::to_owned),
		scopes: account
			.scopes
			.iter()
			.map(|(scope, s)| Stored {
				scope: scope.clone(),
				repos: s.listed.len(),
				outcome: s.outcome.clone(),
			})
			.collect(),
	})
}

/// A request's viewer.
pub(super) struct Caller {
	pub(super) reach: Reach,
	/// `None`: the instance itself, ungated.
	actor: Option<Actor>,
}
impl Caller {
	pub(super) async fn of(headers: &HeaderMap) -> Result<Self> {
		let connections = match &settings().viewer {
			Viewer::Operator { .. } => return Ok(Self { reach: Reach::All, actor: None }),
			Viewer::Header { connections, .. } => connections,
		};
		let nobody = || -> Result<Self> {
			Ok(Self {
				reach: Reach::Of(BTreeSet::new()),
				actor: Some(Actor::try_new(None, &BTreeMap::new())?),
			})
		};
		let Some(key) = signed(headers)? else { return nobody() };
		let connected = match connections.of(&key, false).await? {
			Ok(connected) => connected,
			Err(_) => return nobody(), // what an earlier connection listed is no longer theirs
		};
		let account = seen(&key).await?;
		Ok(Self {
			reach: account.reach(),
			actor: Some(account.actor(&connected)?),
		})
	}

	/// `f`, done as them.
	pub(super) async fn act<F: Future>(&self, f: F) -> F::Output {
		match &self.actor {
			Some(actor) => github::client::acting(actor.clone(), f).await,
			None => f.await,
		}
	}
}

/// What tedi keeps of a viewer: what their connection reached when last pulled. Never a token.
#[derive(Default, Deserialize, Serialize)]
pub(super) struct Account {
	/// Whom their connection signed as when last pulled.
	pub(super) login: Option<String>,
	/// By owner the connection's token reached through the App's installations, lowercased.
	scopes: BTreeMap<String, Scoped>,
}
impl Account {
	fn reach(&self) -> Reach {
		Reach::Of(self.scopes.values().flat_map(|s| s.listed.iter().cloned()).collect())
	}

	/// As `connected` on every owner it reached, as the instance elsewhere.
	fn actor(&self, connected: &Connected) -> Result<Actor> {
		let keys = self.scopes.keys().map(|owner| (owner.clone(), connected.token.clone())).collect();
		Ok(Actor::try_new(Some(connected.login.clone()), &keys)?)
	}
}

#[derive(Default, Deserialize, Serialize)]
struct Scoped {
	/// What the connection listed of it on its last pull.
	listed: BTreeSet<String>,
	outcome: Option<Outcome>,
}

/// The owners `key`'s connection reaches, each pulled as them; of those, only the one holding `only` when that is given.
/// `key`'s account, kept from its first sight connected: what it reaches is pulled then.
pub(super) async fn seen(key: &str) -> Result<Account> {
	let _held = ACCOUNTS.lock().await;
	if let Some(account) = read(key)? {
		return Ok(account);
	}
	write(key, &Account::default())?;
	super::announce(super::Pull::Account(key.to_string()));
	Ok(Account::default())
}

pub(super) async fn pull(key: &str, only: Option<&str>) -> Result<()> {
	let connections = connections()?;
	let installations = async |connected: &Result<Connected, _>| match connected {
		Ok(c) => Ok(Some(github::client::get()?.installations_of(&c.token).await)),
		Err(_) => Result::<_>::Ok(None),
	};
	let mut connected = connections.of(key, false).await?;
	let mut owners = installations(&connected).await?;
	if let Some(Err(e)) = &owners
		&& e.is_unauthorized()
	{
		connected = connections.of(key, true).await?; // GitHub refused the token held: concierge learns why now
		owners = installations(&connected).await?;
	}
	let scopes: Vec<String> = {
		let _held = ACCOUNTS.lock().await;
		let mut account = read(key)?.unwrap_or_default(); // dropped meanwhile: kept anew, as its connection says
		match &owners {
			Some(Ok(owners)) => {
				let owners: BTreeSet<String> = owners.iter().map(|o| o.to_lowercase()).collect();
				account.scopes.retain(|owner, _| owners.contains(owner));
				for owner in owners {
					account.scopes.entry(owner).or_default();
				}
			}
			Some(Err(e)) if e.is_transient() => {}         // GitHub didn't say: what it last listed stands
			Some(Err(_)) | None => account.scopes.clear(), // reached by that connection alone
		}
		account.login = connected.as_ref().ok().map(|c| c.login.clone());
		write(key, &account)?;
		account.scopes.keys().filter(|owner| only.is_none_or(|repo| names(owner, repo))).cloned().collect()
	};
	let Ok(connected) = connected else { return Ok(()) };
	let actor = read(key)?.expect("written above").actor(&connected)?;
	for scope in scopes {
		let listed = github::client::acting(actor.clone(), tedi_task_operations::pull::heads(&scope)).await;
		let pulled = match &listed {
			Ok(repos) => {
				let own: Vec<RepoHead> = repos
					.iter()
					.filter(|r| only.is_none_or(|o| o.eq_ignore_ascii_case(&r.repo.to_string())))
					.cloned()
					.collect();
				github::client::acting(actor.clone(), tedi_task_operations::pull::pull_listed(&own, &settings().workflows, Timestamp::now())).await
			}
			Err(e) => Err(eyre!("{e}")),
		};
		let _held = ACCOUNTS.lock().await;
		let mut account = read(key)?.expect("never dropped");
		let Some(scoped) = account.scopes.get_mut(&scope) else { continue }; // its installation went meanwhile
		match listed {
			Ok(repos) => scoped.listed = repos.iter().map(|r| r.repo.to_string()).collect(),
			Err(e) if e.is_transient() => {} // GitHub didn't say: what it last listed stands
			Err(_) => scoped.listed.clear(),
		}
		scoped.outcome = Some(Outcome {
			at: Timestamp::now(),
			error: pulled.err().map(|e| format!("{e:#}")),
		});
		write(key, &account)?;
	}
	Ok(())
}

/// The accounts reaching an owner `repo` is under.
pub(super) fn naming(repo: &str) -> Result<Vec<String>> {
	let mut out = Vec::new();
	for key in keys()? {
		if read(&key)?.expect("listed").scopes.keys().any(|owner| names(owner, repo)) {
			out.push(key);
		}
	}
	Ok(out)
}

/// Each account's login, by viewer, as their connection last signed.
pub(super) fn people() -> Result<BTreeMap<String, String>> {
	let mut out = BTreeMap::new();
	for key in keys()? {
		if let Some(login) = read(&key)?.expect("listed").login {
			out.insert(key, login);
		}
	}
	Ok(out)
}

pub(super) fn keys() -> Result<Vec<String>> {
	let entries = match std::fs::read_dir(dir()) {
		Ok(entries) => entries,
		Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(Vec::new()), // nobody connected yet
		Err(e) => return Err(e.into()),
	};
	let mut out = Vec::new();
	for entry in entries {
		let path = entry?.path();
		if path.extension().is_some_and(|e| e == "json")
			&& let Some(key) = path.file_stem().and_then(|s| s.to_str())
		{
			out.push(key.to_string());
		}
	}
	Ok(out)
}

/// Held across each account's read-modify-write.
static ACCOUNTS: Mutex<()> = Mutex::const_new(());

fn connections() -> Result<&'static Connections> {
	match &settings().viewer {
		Viewer::Header { connections, .. } => Ok(connections),
		Viewer::Operator { .. } => bail!("this instance is ungated: it acts as its operator, who reaches all of it"),
	}
}

//#[codestyle::skip(swappable-args)]
fn names(owner: &str, repo: &str) -> bool {
	repo.split_once('/').map_or(repo, |(o, _)| o).eq_ignore_ascii_case(owner)
}

fn dir() -> PathBuf {
	tedi_task_operations::paths::data_dir("web/accounts")
}

/// None: never seen connected.
pub(super) fn read(key: &str) -> Result<Option<Account>> {
	let file = dir().join(format!("{key}.json"));
	match std::fs::read_to_string(&file) {
		Ok(json) => Ok(Some(serde_json::from_str(&json).wrap_err_with(|| format!("{} doesn't read as an account", file.display()))?)),
		Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(None),
		Err(e) => Err(e.into()),
	}
}

pub(super) fn write(key: &str, account: &Account) -> Result<()> {
	let file = dir().join(format!("{key}.json"));
	std::fs::create_dir_all(dir())?;
	let fresh = file.with_extension("json.new");
	std::fs::write(&fresh, serde_json::to_string_pretty(account)?)?;
	std::fs::rename(&fresh, &file)?; // whole or not at all
	Ok(())
}
