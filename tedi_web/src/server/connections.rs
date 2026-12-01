//! Each viewer's GitHub: the connection the gate's account holds of them. tedi keeps no token of theirs.

use std::{collections::BTreeMap, path::PathBuf};

use color_eyre::eyre::{Result, WrapErr as _};

/// Where viewers' GitHub connections are held.
pub enum Connections {
	/// `--mock`: by viewer, `{ login, token }`, as the file holds them when asked.
	Mock(PathBuf),
}
impl Connections {
	pub(super) async fn of(&self, viewer: &str) -> Result<Result<Connected, Unconnected>> {
		match self {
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
			Connections::Mock(_) => None,
		}
	}
}

/// A viewer's GitHub, as their connection lets one act.
#[derive(Clone, serde::Deserialize)]
pub(super) struct Connected {
	pub(super) login: String,
	pub(super) token: String,
}

/// Why a viewer acts as nobody on GitHub.
#[derive(Clone, Debug)]
pub(super) enum Unconnected {
	NotConnected,
}
impl std::fmt::Display for Unconnected {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		match self {
			Unconnected::NotConnected => f.write_str("no GitHub is connected to your account"),
		}
	}
}
