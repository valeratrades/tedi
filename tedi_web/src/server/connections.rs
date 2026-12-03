//! Each viewer's GitHub: the connection the gate's account holds of them. tedi keeps no token of theirs.

use std::{
	collections::{BTreeMap, HashMap},
	path::PathBuf,
	time::{Duration, SystemTime},
};

use color_eyre::eyre::{Result, WrapErr as _, eyre};
use evconcierge_client::{
	ConciergeClient, ConnectionToken, ConnectionUnusable,
	proto::{ConnectionProvider, ConnectionState},
};
use tokio::sync::Mutex;

/// Where viewers' GitHub connections are held.
pub enum Connections {
	/// concierge's, the gate's own identity plane, by the account id the gate names.
	Concierge {
		client: Box<ConciergeClient>, // its channel is a kilobyte; the mock's a path
		/// Where a viewer connects and manages it.
		page: String,
		/// By viewer, the token last brokered: concierge refreshes it ahead of its end, so one is asked for again near it.
		held: Mutex<HashMap<String, ConnectionToken>>,
	},
	/// `--mock`: by viewer, `{ login, token }`, as the file holds them when asked.
	Mock(PathBuf),
}
impl Connections {
	/// tedi as `client_id` of concierge at `endpoint` (its gRPC listener); `page` is where a viewer connects GitHub.
	pub fn concierge(endpoint: String, client_id: String, client_secret: String, page: String) -> Result<Self> {
		Ok(Self::Concierge {
			client: Box::new(ConciergeClient::connect_lazy(evconcierge_client::ClientConfig::new(endpoint, client_id, client_secret)).map_err(|e| eyre!("concierge at its endpoint: {e}"))?),
			page,
			held: Mutex::default(),
		})
	}

	/// `fresh`: past any token held, as after GitHub refused it; concierge then learns of a revocation at once.
	pub(super) async fn of(&self, viewer: &str, fresh: bool) -> Result<Result<Connected, Unconnected>> {
		match self {
			Connections::Concierge { client, held, .. } => {
				const AHEAD: Duration = Duration::from_secs(5 * 60);
				let mut held = held.lock().await;
				if let Some(token) = held.get(viewer).filter(|t| !fresh && t.expires_at > SystemTime::now() + AHEAD) {
					return Ok(Ok(Connected::from(token)));
				}
				let user = uuid::Uuid::parse_str(viewer).wrap_err_with(|| format!("{viewer:?} is no concierge account id: the gate names its accounts by it"))?;
				match client.connection_token(user, ConnectionProvider::Github, fresh).await.map_err(|e| eyre!("concierge: {e}"))? {
					Ok(token) => {
						let connected = Connected::from(&token);
						held.insert(viewer.to_string(), token);
						Ok(Ok(connected))
					}
					Err(why) => {
						held.remove(viewer);
						Ok(Err(Unconnected::from(why)))
					}
				}
			}
			Connections::Mock(file) => {
				let held: BTreeMap<String, Connected> = match std::fs::read_to_string(file) {
					Ok(json) => serde_json::from_str(&json).wrap_err_with(|| format!("{} doesn't read as connections", file.display()))?,
					Err(e) if e.kind() == std::io::ErrorKind::NotFound => Default::default(), // nobody connected anything
					Err(e) => return Err(e.into()),
				};
				Ok(held.get(viewer).cloned().ok_or(Unconnected::NotConnected))
			}
		}
	}

	/// Where a viewer manages their connection; none: nowhere they can reach.
	pub(super) fn page(&self) -> Option<&str> {
		match self {
			Connections::Concierge { page, .. } => Some(page),
			Connections::Mock(_) => None,
		}
	}

	/// Each viewer whose connection changed, as concierge tells it, pulled anew, for as long as the server runs; a mock's never change.
	pub(super) async fn follow(&self) -> Result<()> {
		let Connections::Concierge { client, held, .. } = self else {
			return std::future::pending().await;
		};
		let cursor = tedi_task_operations::paths::data_dir("web").join("connections.position");
		let mut after: i64 = match std::fs::read_to_string(&cursor) {
			Ok(at) => at.trim().parse().wrap_err_with(|| format!("{} holds no position", cursor.display()))?,
			Err(e) if e.kind() == std::io::ErrorKind::NotFound => 0, // never followed: every connection there is
			Err(e) => return Err(e.into()),
		};
		//LOOP follows concierge's stream for the life of the server
		loop {
			match client.pull_connection_events(after, 0).await {
				Ok(page) => {
					for event in &page.events {
						held.lock().await.remove(&event.user_id); // asked anew: the event may be its end
						if event.connection.as_ref().is_some_and(|c| c.state() == ConnectionState::Active) {
							super::accounts::seen(&event.user_id).await?;
						}
						super::announce(super::Pull::Account(event.user_id.clone()));
					}
					if page.next_position != after {
						after = page.next_position;
						let fresh = cursor.with_extension("new");
						std::fs::write(&fresh, after.to_string())?;
						std::fs::rename(&fresh, &cursor)?;
					}
					if !page.events.is_empty() {
						continue; // more may wait
					}
				}
				Err(e) => tracing::warn!("concierge's connection events: {e}"), // unreachable for now: the next round asks again
			}
			tokio::time::sleep(Duration::from_secs(30)).await;
		}
	}
}

/// A viewer's GitHub, as their connection lets one act.
#[derive(Clone, serde::Deserialize)]
pub(super) struct Connected {
	pub(super) login: String,
	pub(super) token: String,
}
impl From<&ConnectionToken> for Connected {
	fn from(token: &ConnectionToken) -> Self {
		Self {
			login: token.login.clone(),
			token: token.access_token.clone(),
		}
	}
}

/// Why a viewer acts as nobody on GitHub: each is undone on their account page.
#[derive(Clone, Debug)]
pub(super) enum Unconnected {
	/// Not this board's to use until they allow it at this page, which wants `&return_to=<absolute URL>` appended.
	NotConsented(String),
	NotConnected,
	/// It signs them in, and grants nothing yet.
	NotAuthorized,
	/// `revoked` or `expired`.
	Broken(String),
}
impl From<ConnectionUnusable> for Unconnected {
	fn from(why: ConnectionUnusable) -> Self {
		match why {
			ConnectionUnusable::NotConsented { consent_url } => Unconnected::NotConsented(consent_url),
			ConnectionUnusable::NotConnected => Unconnected::NotConnected,
			ConnectionUnusable::NotAuthorized => Unconnected::NotAuthorized,
			ConnectionUnusable::Broken { reason } => Unconnected::Broken(reason),
		}
	}
}
impl std::fmt::Display for Unconnected {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		match self {
			Unconnected::NotConsented(_) => f.write_str("this board may not use your GitHub yet: allow it"),
			Unconnected::NotConnected => f.write_str("no GitHub is connected to your account"),
			Unconnected::NotAuthorized => f.write_str("your GitHub signs you in, and grants this board nothing yet: grant it access"),
			Unconnected::Broken(why) => write!(f, "your GitHub connection is {why}: reconnect it"),
		}
	}
}
