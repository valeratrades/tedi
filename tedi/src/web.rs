//! `tedi web`: this store, served as the board.

use std::{net::SocketAddr, path::PathBuf};

use color_eyre::eyre::{Result, bail};
use tedi_task_operations::open_interactions::SyncMode;

use crate::config::{LiveSettings, States};

#[derive(clap::Args)]
pub struct WebArgs {
	#[arg(long)]
	addr: SocketAddr,
	/// The client bundle (`dx bundle -p tedi_web` output). Without it only the API is served, as `dx serve` wants.
	#[arg(long)]
	public: Option<PathBuf>,
	/// Pull this often (`10m`) what this board pulls, catching what no webhook announced: every viewer's connection, or
	/// ungated the config's `watch`.
	#[arg(long)]
	pull_every: Option<jiff::Span>,
	/// The header a gate in front of this board names the signed-in user in (`X-Auth-User`): each sees what their GitHub
	/// connection reaches and keeps their own library. Without it the board is ungated, the instance's GitHub user's.
	#[arg(long)]
	viewer_header: Option<String>,
}

pub async fn web_command(settings: &LiveSettings, args: WebArgs, mode: SyncMode, mock: bool) -> Result<()> {
	let config = settings.config()?;
	let States::Here(board) = config.states()? else {
		bail!("`tedi web` reads the config's `board` (`workflows`, `views`, `scopes`)");
	};
	let pull_every = match args.pull_every {
		Some(every) => Some(every.to_duration(jiff::SpanRelativeTo::days_are_24_hours())?.unsigned_abs()),
		None => None,
	};
	let viewer = match (args.viewer_header, mock) {
		(Some(_), _) if config.watch.is_some() => bail!("a gated board shows each viewer what their own GitHub connection reaches: it pulls no `watch`"),
		(Some(name), true) => tedi_web::Viewer::Header {
			name,
			connections: tedi_web::Connections::Mock(
				std::env::var(concat!("tedi", "_MOCK_CONNECTIONS"))
					.map_err(|_| color_eyre::eyre::eyre!("a gated mock reads viewers' connections from `tedi_MOCK_CONNECTIONS`"))?
					.into(),
			),
		},
		(Some(name), false) => {
			let crate::config::Concierge {
				endpoint,
				client_id,
				client_secret,
				account_page,
			} = config
				.concierge
				.ok_or_else(|| color_eyre::eyre::eyre!("a gated board acts through each viewer's GitHub connection, and no `concierge` holds them"))?;
			tedi_web::Viewer::Header {
				name,
				connections: tedi_web::Connections::concierge(endpoint, client_id, client_secret, account_page)?,
			}
		}
		(None, _) => tedi_web::Viewer::Operator {
			watch: match (config.watch, pull_every, &config.github_webhook_secret) {
				(Some(watch), ..) => watch,
				(None, Some(_), _) => bail!("--pull-every pulls the config's `watch`, and there is none"),
				(None, _, Some(_)) => bail!("a webhook delivery is pulled only for what the config's `watch` names, and there is none"),
				(None, None, None) => Vec::new(),
			},
		},
	};
	tedi_web::serve(tedi_web::Settings {
		addr: args.addr,
		public: args.public,
		mode,
		workflows: board.workflows()?,
		views: board.views,
		orgs: config.orgs,
		scopes: board.scopes,
		workspaces: board.workspaces,
		source: board.source,
		pull_every,
		webhook_secret: config.github_webhook_secret,
		viewer,
	})
	.await
}
