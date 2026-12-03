//! `tedi web`: its webhook pulls only what `watch` names (the GitHub App is public, so a stranger's install delivers signed with
//! our secret), each viewer's library is their own, and the board wears its labels' colours.

use std::{
	io::{Read as _, Write as _},
	net::TcpStream,
	path::PathBuf,
	process::{Child, Command, Stdio},
	time::{Duration, Instant},
};

use hmac::{KeyInit as _, Mac as _};
use tedi_core::board::{Board, Part};

use crate::common::{BINARY_ENV, TestContext, get_binary_path};

pub(crate) const SECRET: &str = "webhook secret";

pub(crate) const BOARD: &str =
	"[board]\nworkflows = { kanban = \"preset:kanban\" }\nviews = [{ name = \"Triage\", group_by = \"state:kanban\", shown = [] }]\n\n[board.scopes.Main]\nrepos = [\"o/*\"]\n";

/// The team's config at `o/config`, as it stands after each commit.
const CONFIG_REPO: &str = "o/config";

pub(crate) fn deliver(port: u16, repo: &str) -> u16 {
	let body = format!(r#"{{"repository":{{"full_name":"{repo}"}}}}"#);
	let mut mac = hmac::Hmac::<sha2::Sha256>::new_from_slice(SECRET.as_bytes()).unwrap();
	mac.update(body.as_bytes());
	let signature = hex::encode(mac.finalize().into_bytes());
	let mut stream = TcpStream::connect(("127.0.0.1", port)).unwrap();
	write!(
		stream,
		"POST /webhook HTTP/1.1\r\nHost: board\r\nContent-Type: application/json\r\nX-Hub-Signature-256: sha256={signature}\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
		body.len()
	)
	.unwrap();
	let mut response = String::new();
	stream.read_to_string(&mut response).unwrap();
	response.split(' ').nth(1).expect("an HTTP status line").parse().unwrap()
}

/// Each viewer's GitHub connection, as the gate's accounts hold them: `{ viewer: { login, token } }`.
pub(crate) fn connections_file(ctx: &TestContext) -> PathBuf {
	ctx.xdg.inner.root.join("connections.json")
}

/// `(viewer, login, token)`: who is connected now, and as whom; anyone else is not.
pub(crate) fn connect(ctx: &TestContext, connected: &[(&str, &str, &str)]) {
	let held: serde_json::Map<String, serde_json::Value> = connected
		.iter()
		.map(|(viewer, login, token)| (viewer.to_string(), serde_json::json!({ "login": login, "token": token })))
		.collect();
	std::fs::write(connections_file(ctx), serde_json::Value::from(held).to_string()).unwrap();
}

pub(crate) struct Server(Child);
impl Drop for Server {
	fn drop(&mut self) {
		self.0.kill().unwrap(); // a failed assert must not leave it serving, holding the harness' stderr open
		self.0.wait().unwrap();
	}
}

/// `tedi --mock web` over `ctx`'s store, with `config` as its config and `args` after `web`; serving once this returns.
pub(crate) fn serve(ctx: &TestContext, config: &str, args: &[&str]) -> (Server, u16) {
	std::fs::write(ctx.xdg.inner.root.join("config/tedi.toml"), config).unwrap();
	let port = std::net::TcpListener::bind("127.0.0.1:0").unwrap().local_addr().unwrap().port();
	let mut cmd = Command::new(get_binary_path());
	cmd.args(["--mock", "web", "--addr", &format!("127.0.0.1:{port}")]).args(args);
	cmd.envs(BINARY_ENV);
	cmd.env(concat!("tedi", "_GITHUB_TOKEN"), "test_token");
	for (key, value) in ctx.xdg.env_vars() {
		cmd.env(key, value);
	}
	cmd.env(concat!("tedi", "_MOCK_STATE"), &ctx.mock_state_path);
	cmd.env(concat!("tedi", "_MOCK_CONNECTIONS"), connections_file(ctx));
	cmd.env(crate::common::ENV_MOCK_CALL_LOG, ctx.call_log_path());
	let mut server = Server(cmd.stdout(Stdio::null()).stderr(Stdio::inherit()).spawn().unwrap());
	let up = Instant::now();
	while TcpStream::connect(("127.0.0.1", port)).is_err() {
		assert!(server.0.try_wait().unwrap().is_none(), "`tedi web` exited before serving");
		assert!(up.elapsed() < Duration::from_secs(30), "`tedi web` never listened");
		std::thread::sleep(Duration::from_millis(20));
	}
	(server, port)
}

#[test]
fn the_board_answers_while_it_pulls() {
	let ctx = TestContext::build();
	let children: String = (2..=20)
		.map(|n| format!("\n  - [ ] Task {n} <!-- @mock_user https://github.com/o/r/issues/{n} -->\n    body\n"))
		.collect();
	let tree = crate::common::parse_virtual(&format!("- [ ] Root <!-- @mock_user https://github.com/o/r/issues/1 -->\n  body\n{children}"));
	ctx.remote_in(("o", "r").into(), &tree, Some(crate::common::Seed::new(0)));

	let (_server, port) = serve(&ctx, "watch = [\"o\"]\n\n[board]\nviews = []\n", &[]);
	assert_eq!(call(port, "POST", "/api/refresh", None, Some(serde_json::json!({}))).0, 200);
	let since = Instant::now();
	let cursor = ctx.xdg.data_dir().join("issues/o/r/.meta.json");
	let pulled = || std::fs::read_to_string(&cursor).is_ok_and(|m| m.contains("\"pulled_at\": \""));
	while !pulled() {
		let asked = Instant::now();
		assert_eq!(call(port, "GET", "/api/setup", None, None).0, 200);
		assert!(asked.elapsed() < Duration::from_secs(2), "answered after {:?}", asked.elapsed());
		assert!(since.elapsed() < Duration::from_secs(20), "the pull takes too long");
		std::thread::sleep(Duration::from_millis(20));
	}
	assert!(ctx.xdg.data_dir().join("issues/o/r/1_-_Root/20_-_Task_20.md").exists());
}

#[test]
fn a_delivery_for_a_repo_outside_watch_is_not_pulled() {
	let ctx = TestContext::build();
	let (server, port) = serve(&ctx, &format!("watch = [\"o\"]\ngithub_webhook_secret = \"{SECRET}\"\n\n[board]\nviews = []\n"), &[]);

	assert_eq!(deliver(port, "stranger/r"), 204);
	assert_eq!(deliver(port, "o/r"), 202);
	// the puller is serial: once the watched repo is read, the stranger's would have been before it
	let listed = Instant::now();
	while !ctx.github_calls().iter().any(|c| c.starts_with("repo_head(o/r")) {
		assert!(listed.elapsed() < Duration::from_secs(30), "the watched repo was never pulled: {:?}", ctx.github_calls());
		std::thread::sleep(Duration::from_millis(20));
	}
	drop(server);
	assert!(!ctx.github_calls().iter().any(|c| c.contains("stranger")), "{:?}", ctx.github_calls());
}

/// `(status, body)` of one request; `user` rides in `X-Auth-User`.
pub(crate) fn call(port: u16, method: &str, path: &str, user: Option<&str>, body: Option<serde_json::Value>) -> (u16, String) {
	let body = body.map(|b| b.to_string()).unwrap_or_default();
	let user = user.map(|u| format!("X-Auth-User: {u}\r\n")).unwrap_or_default();
	let mut stream = TcpStream::connect(("127.0.0.1", port)).unwrap();
	write!(
		stream,
		"{method} {path} HTTP/1.0\r\nHost: board\r\n{user}Content-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
		body.len()
	)
	.unwrap();
	let mut response = String::new();
	stream.read_to_string(&mut response).unwrap();
	let status = response.split(' ').nth(1).expect("an HTTP status line").parse().unwrap();
	let body = response.split_once("\r\n\r\n").expect("headers end").1.to_string();
	(status, body)
}

/// The board, put together of its parts.
pub(crate) fn board(port: u16) -> serde_json::Value {
	let (status, body) = call(port, "POST", "/api/board", None, Some(serde_json::json!({ "first": [] })));
	assert_eq!(status, 200, "{body}");
	let parts: Vec<Part> = body.lines().map(|l| serde_json::from_str(l).unwrap()).collect();
	assert!(parts.iter().any(|p| matches!(p, Part::Ranks(_))), "{body}");
	let mut board = Board::default();
	board.extend(parts);
	serde_json::to_value(board).unwrap()
}

fn library(port: u16, user: Option<&str>) -> serde_json::Value {
	let (status, body) = call(port, "GET", "/api/library", user, None);
	assert_eq!(status, 200, "{body}");
	serde_json::from_str(&body).unwrap()
}

fn edit(port: u16, user: Option<&str>, edit: serde_json::Value) -> (u16, String) {
	call(port, "POST", "/api/library/edit", user, Some(serde_json::json!({ "edit": edit })))
}

fn lens(scope: &str, search: &str, sort: &str) -> serde_json::Value {
	serde_json::json!({ "scope": scope, "search": search, "sort": sort })
}

fn keep_workspace(name: &str, band: &str, layout: &str) -> serde_json::Value {
	serde_json::json!({ "Keep": { "Workspace": { "name": name, "workspace": { "tiles": { band: layout }, "lens": lens("", "", "rank") } } } })
}

fn tiled(workspace: &str, band: &str, layout: &str) -> serde_json::Value {
	serde_json::json!({ "Workspace": { "workspace": workspace, "part": { "Tiles": { "band": band, "layout": layout } } } })
}

fn lensed(workspace: &str, part: &str, to: &str) -> serde_json::Value {
	serde_json::json!({ "Workspace": { "workspace": workspace, "part": { part: to } } })
}

fn boxed(view: &str, part: serde_json::Value) -> serde_json::Value {
	serde_json::json!({ "View": { "view": view, "part": part } })
}

#[test]
fn a_viewer_who_never_opened_the_board_has_ws_1_selected_and_empty() {
	let ctx = TestContext::build();
	let (_server, port) = serve(&ctx, BOARD, &["--viewer-header", "X-Auth-User"]);
	let fresh = library(port, Some("alice"));
	assert_eq!(fresh["workspace"], "ws 1");
	assert_eq!(fresh["workspaces"], serde_json::json!({ "ws 1": { "tiles": {}, "lens": lens("", "", "rank") } }));
	let first = id(&fresh, serde_json::json!({ "Workspace": "ws 1" }));

	assert_eq!(edit(port, Some("alice"), serde_json::json!("NewWorkspace")).0, 200);
	let library = library(port, Some("alice"));
	assert_eq!(library["workspace"], "ws 2");
	assert_eq!(library["workspaces"]["ws 2"], fresh["workspaces"]["ws 1"]);
	assert_eq!(id(&library, serde_json::json!({ "Workspace": "ws 1" })), first, "the id it was first read under");

	assert_eq!(edit(port, Some("alice"), serde_json::json!({ "Drop": { "shelf": "Workspaces", "name": "ws 1" } })).0, 200);
	assert_eq!(edit(port, Some("alice"), serde_json::json!("NewWorkspace")).0, 200);
	let library = self::library(port, Some("alice"));
	assert_eq!(library["workspaces"].as_object().unwrap().keys().collect::<Vec<_>>(), ["ws 1", "ws 2"], "the lowest free");
	assert_eq!(edit(port, Some("alice"), serde_json::json!({ "Drop": { "shelf": "Workspaces", "name": "ws 1" } })).0, 200);
	assert_eq!(self::library(port, Some("alice"))["workspace"], serde_json::Value::Null, "the one selected is gone: none is");
}

#[test]
fn behind_a_gate_each_viewer_keeps_their_own_library() {
	let ctx = TestContext::build();
	let (_server, port) = serve(&ctx, BOARD, &["--viewer-header", "X-Auth-User"]);

	let (status, body) = edit(port, Some("alice"), keep_workspace("focus", "Xl", "{}"));
	assert_eq!(status, 200, "{body}");
	assert_eq!(library(port, Some("alice"))["workspaces"]["focus"]["tiles"]["Xl"], "{}");
	assert!(library(port, Some("bob"))["workspaces"].get("focus").is_none());

	assert_eq!(library(port, None)["workspaces"], library(port, Some("carol"))["workspaces"], "a request the gate let in signed out keeps nothing");
	assert_ne!(edit(port, None, keep_workspace("focus", "Xl", "{}")).0, 200, "nor can it");
	let (status, _) = call(port, "GET", "/api/library", Some("../alice"), None);
	assert_ne!(status, 200, "a viewer that isn't a plain name");
}

#[test]
fn ungated_the_library_is_the_instances_github_user() {
	let ctx = TestContext::build();
	let (_server, port) = serve(&ctx, BOARD, &[]);
	let (status, body) = edit(port, None, keep_workspace("focus", "Xl", "{}"));
	assert_eq!(status, 200, "{body}");
	assert_eq!(library(port, None)["workspaces"]["focus"]["tiles"]["Xl"], "{}");
	let (status, _) = call(port, "GET", "/api/library", Some("alice"), None);
	assert_eq!(status, 200, "ungated, a header names nobody");
	assert_eq!(library(port, Some("alice"))["workspaces"]["focus"]["tiles"]["Xl"], "{}");
}

#[test]
fn a_library_keeps_each_band_and_its_names_straight() {
	let ctx = TestContext::build();
	let (_server, port) = serve(&ctx, BOARD, &["--viewer-header", "X-Auth-User"]);
	let me = Some("alice");
	assert_eq!(edit(port, me, keep_workspace("focus", "Xl", "wide")).0, 200);
	assert_eq!(edit(port, me, tiled("focus", "Sm", "narrow")).0, 200);
	assert_eq!(library(port, me)["workspaces"]["focus"]["tiles"], serde_json::json!({ "Sm": "narrow", "Xl": "wide" }));

	assert_eq!(edit(port, me, keep_workspace("other", "Xl", "x")).0, 200);
	let rename = |to: &str| serde_json::json!({ "Rename": { "shelf": "Workspaces", "from": "focus", "to": to } });
	assert_ne!(edit(port, me, rename("other")).0, 200, "renamed onto a name that's taken");

	assert_eq!(edit(port, me, serde_json::json!({ "Favorite": { "what": { "Workspace": "focus" }, "on": true } })).0, 200);
	assert_eq!(edit(port, me, serde_json::json!({ "Favorite": { "what": { "Scope": "Main" }, "on": true } })).0, 200);
	assert_ne!(
		edit(port, me, serde_json::json!({ "Favorite": { "what": { "View": "nowhere" }, "on": true } })).0,
		200,
		"no such view"
	);
	assert_eq!(edit(port, me, rename("deep")).0, 200);
	assert_eq!(
		library(port, me)["favorites"],
		serde_json::json!([{ "Scope": "Main" }, { "Workspace": "deep" }]),
		"a favorite follows its rename"
	);

	assert_eq!(edit(port, me, serde_json::json!({ "Drop": { "shelf": "Workspaces", "name": "deep" } })).0, 200);
	let library = library(port, me);
	assert_eq!(library["favorites"], serde_json::json!([{ "Scope": "Main" }]), "a dropped workspace takes its favorite with it");
	assert_eq!(library["workspaces"].as_object().unwrap().keys().collect::<Vec<_>>(), ["other", "ws 1"]);
	assert_ne!(edit(port, me, tiled("deep", "Xl", "late")).0, 200, "an edit of one that is gone");
}

#[test]
fn lens_parts_edited_from_two_tabs_both_stand() {
	let ctx = TestContext::build();
	let (_server, port) = serve(&ctx, BOARD, &["--viewer-header", "X-Auth-User"]);
	let me = Some("alice");
	assert_eq!(edit(port, me, lensed("ws 1", "Scope", "repo:o/*")).0, 200);
	assert_eq!(edit(port, me, lensed("ws 1", "Search", "is:open crash")).0, 200);
	assert_eq!(edit(port, me, lensed("ws 1", "Sort", "importance,-hours")).0, 200);
	assert_eq!(edit(port, me, tiled("ws 1", "Xl", "wide")).0, 200);
	assert_eq!(
		library(port, me)["workspaces"]["ws 1"],
		serde_json::json!({ "tiles": { "Xl": "wide" }, "lens": lens("repo:o/*", "is:open crash", "importance,-hours") })
	);
	assert_ne!(edit(port, me, lensed("ws 1", "Search", "i:many")).0, 200, "a search that doesn't parse");
	assert_ne!(edit(port, me, lensed("ws 1", "Scope", "repo:o/* words")).0, 200, "a scope of words");
	assert_eq!(library(port, me)["workspaces"]["ws 1"]["lens"], lens("repo:o/*", "is:open crash", "importance,-hours"));
}

#[test]
fn what_a_page_leaves_is_applied_in_order_whatever_of_it_no_longer_does() {
	let ctx = TestContext::build();
	let (_server, port) = serve(&ctx, BOARD, &["--viewer-header", "X-Auth-User"]);
	let me = Some("alice");
	let edits = [
		lensed("ws 1", "Search", "is:open"),
		lensed("gone", "Search", "is:open"),
		boxed("Triage", serde_json::json!({ "Tints": { "done": "red" } })),
		boxed("Triage", serde_json::json!({ "Shown": ["repo"] })),
		boxed("Triage", serde_json::json!({ "Tints": { "done": "blue" } })),
	];
	let (status, body) = call(port, "POST", "/api/library/left", me, Some(serde_json::json!({ "edits": edits })));
	assert_eq!(status, 200, "{body}");
	let held = library(port, me);
	assert_eq!(held["workspaces"]["ws 1"]["lens"], lens("", "is:open", "rank"));
	assert_eq!(
		held["drafts"]["views"]["Triage"],
		serde_json::json!({ "name": "Triage", "group_by": "state:kanban", "shown": ["repo"], "tints": { "done": "blue" } })
	);
	let (status, _) = call(port, "POST", "/api/library/left", None, Some(serde_json::json!({ "edits": [] })));
	assert_ne!(status, 200, "a request the gate didn't name a viewer on");
}

#[test]
fn an_edit_naming_one_workspace_leaves_the_other_alone() {
	let ctx = TestContext::build();
	let (_server, port) = serve(&ctx, BOARD, &["--viewer-header", "X-Auth-User"]);
	let me = Some("alice");
	assert_eq!(edit(port, me, keep_workspace("focus", "Xl", "focus")).0, 200);
	for selected in ["focus", "ws 1"] {
		assert_eq!(edit(port, me, serde_json::json!({ "Open": selected })).0, 200);
		assert_eq!(edit(port, me, tiled("ws 1", "Xl", selected)).0, 200);
		assert_eq!(edit(port, me, lensed("ws 1", "Search", selected)).0, 200);
		let library = library(port, me);
		assert_eq!(
			library["workspaces"]["ws 1"],
			serde_json::json!({ "tiles": { "Xl": selected }, "lens": lens("", selected, "rank") })
		);
		assert_eq!(library["workspaces"]["focus"], serde_json::json!({ "tiles": { "Xl": "focus" }, "lens": lens("", "", "rank") }));
		assert_eq!(library["workspace"], selected, "an edit selects nothing");
	}
}

#[test]
fn a_team_workspace_edited_is_a_draft_the_teams_untouched() {
	let ctx = TestContext::build();
	let board = format!("{BOARD}\n[board.workspaces.Desk]\ntiles = {{ Xl = \"theirs\" }}\nlens = {{ scope = \"repo:o/*\", search = \"\", sort = \"rank\" }}\n");
	let (_server, port) = serve(&ctx, &board, &["--viewer-header", "X-Auth-User"]);
	let me = Some("alice");
	assert_eq!(edit(port, me, serde_json::json!({ "Open": "Desk" })).0, 200);
	assert_eq!(edit(port, me, lensed("Desk", "Search", "is:open")).0, 200);
	assert_eq!(edit(port, me, tiled("Desk", "Xl", "mine")).0, 200);
	let drafted = library(port, me);
	assert_eq!(
		drafted["drafts"]["workspaces"],
		serde_json::json!({ "Desk": { "tiles": { "Xl": "mine" }, "lens": lens("repo:o/*", "is:open", "rank") } })
	);
	assert!(drafted["workspaces"].get("Desk").is_none());
	let (status, body) = call(port, "GET", "/api/setup", me, None);
	assert_eq!(status, 200, "{body}");
	let setup: serde_json::Value = serde_json::from_str(&body).unwrap();
	assert_eq!(
		setup["workspaces"]["Desk"],
		serde_json::json!({ "tiles": { "Xl": "theirs" }, "lens": lens("repo:o/*", "", "rank") })
	);
	assert_eq!(library(port, Some("bob"))["drafts"]["workspaces"], serde_json::json!({}));

	assert_eq!(edit(port, me, serde_json::json!({ "Revert": { "Workspace": "Desk" } })).0, 200);
	assert_eq!(library(port, me)["drafts"]["workspaces"], serde_json::json!({}));
	assert_eq!(edit(port, me, lensed("Desk", "Search", "is:open")).0, 200);
	assert_eq!(edit(port, me, lensed("Desk", "Search", "")).0, 200);
	assert_eq!(library(port, me)["drafts"]["workspaces"], serde_json::json!({}), "edited back to the team's: nothing is drafted");
}

#[test]
fn a_scope_edited_after_being_applied_changes_no_workspace() {
	let ctx = TestContext::build();
	let (_server, port) = serve(&ctx, BOARD, &["--viewer-header", "X-Auth-User"]);
	let me = Some("alice");
	let keep = |scope: serde_json::Value| edit(port, me, serde_json::json!({ "Keep": { "Scope": { "name": "mine", "scope": scope } } })).0;
	assert_eq!(keep(serde_json::json!({ "repos": ["o/core"], "terms": "assignee:@me" })), 200);
	assert_eq!(edit(port, me, lensed("ws 1", "Scope", "repo:o/core assignee:@me")).0, 200);
	assert_eq!(keep(serde_json::json!({ "terms": "t:bug" })), 200, "terms alone make a scope");
	let held = library(port, me);
	assert_eq!(held["scopes"]["mine"], serde_json::json!({ "terms": "t:bug" }));
	assert_eq!(held["workspaces"]["ws 1"]["lens"]["scope"], "repo:o/core assignee:@me");
	assert_ne!(keep(serde_json::json!({})), 200, "neither repos, nor scopes, nor terms");
	assert_ne!(keep(serde_json::json!({ "terms": "crash on save" })), 200, "a scope of words");
	assert_eq!(edit(port, me, serde_json::json!({ "Drop": { "shelf": "Scopes", "name": "mine" } })).0, 200);
	assert_eq!(library(port, me)["workspaces"]["ws 1"]["lens"]["scope"], "repo:o/core assignee:@me");
}

/// The id `of` (`{ids: {id: item}}`) gives `item`.
fn id(of: &serde_json::Value, item: serde_json::Value) -> String {
	let ids = of["ids"].as_object().expect("a map of ids").iter();
	let held: Vec<&String> = ids.filter(|(_, held)| **held == item).map(|(id, _)| id).collect();
	let [id] = held.as_slice() else { panic!("{item} has ids {held:?}") };
	id.to_string()
}

#[test]
fn an_object_keeps_its_id_through_a_rename() {
	let ctx = TestContext::build();
	let (_server, port) = serve(&ctx, BOARD, &["--viewer-header", "X-Auth-User"]);
	let me = Some("alice");
	let kept = |name: &str| keep_view(view(name, &[]));
	assert_eq!(edit(port, me, kept("first")).0, 200);
	let first = id(&library(port, me), serde_json::json!({ "View": "first" }));
	assert_eq!(edit(port, me, kept("first")).0, 200);
	assert_eq!(id(&library(port, me), serde_json::json!({ "View": "first" })), first, "kept again");

	assert_eq!(edit(port, me, serde_json::json!({ "Rename": { "shelf": "Views", "from": "first", "to": "second" } })).0, 200);
	assert_eq!(id(&library(port, me), serde_json::json!({ "View": "second" })), first);
	assert_eq!(edit(port, me, kept("first")).0, 200);
	assert_ne!(id(&library(port, me), serde_json::json!({ "View": "first" })), first, "another view under the old name");

	assert_eq!(edit(port, me, serde_json::json!({ "Drop": { "shelf": "Views", "name": "second" } })).0, 200);
	assert!(library(port, me)["ids"].get(&first).is_none(), "a dropped view's id names nothing");

	assert_eq!(edit(port, me, keep_workspace("focus", "Xl", "{}")).0, 200);
	id(&library(port, me), serde_json::json!({ "Workspace": "focus" }));
}

#[test]
fn a_library_kept_before_ids_is_given_lasting_ones() {
	let ctx = TestContext::build();
	let (_server, port) = serve(&ctx, BOARD, &["--viewer-header", "X-Auth-User"]);
	let me = Some("alice");
	assert_eq!(edit(port, me, keep_workspace("focus", "Xl", "{}")).0, 200);
	let file = ctx.xdg.inner.root.join("data/tedi/web/alice.json");
	let mut old: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&file).unwrap()).unwrap();
	old.as_object_mut().unwrap().remove("ids");
	std::fs::write(&file, old.to_string()).unwrap();

	let given = id(&library(port, me), serde_json::json!({ "Workspace": "focus" }));
	assert_eq!(edit(port, me, serde_json::json!({ "Favorite": { "what": { "Workspace": "focus" }, "on": true } })).0, 200);
	assert_eq!(id(&library(port, me), serde_json::json!({ "Workspace": "focus" })), given);
}

fn setup(port: u16, user: Option<&str>) -> serde_json::Value {
	let (status, body) = call(port, "GET", "/api/setup", user, None);
	assert_eq!(status, 200, "{body}");
	serde_json::from_str(&body).unwrap()
}

#[test]
fn every_layout_is_a_view_of_the_team_under_its_own_name() {
	let ctx = TestContext::build();
	let board = format!("{BOARD}\n[[board.views]]\nname = \"repo\"\ngroup_by = \"repo\"\nshown = [\"number\"]\n")
		.replace("views = [{ name = \"Triage\", group_by = \"state:kanban\", shown = [] }]", "");
	let (_server, port) = serve(&ctx, &board, &["--viewer-header", "X-Auth-User"]);
	let me = Some("alice");
	let layout = |name: &str, group_by: &str| serde_json::json!({ "name": name, "group_by": group_by, "shown": [] });
	let mut repo = layout("repo", "repo");
	repo["shown"] = serde_json::json!(["number"]);
	let published = setup(port, me);
	assert_eq!(
		published["views"],
		serde_json::json!([
			layout("kanban", "state:kanban"),
			repo,
			layout("assignee", "assignee"),
			layout("type", "type"),
			layout("importance", "importance"),
			layout("chain", "chain"),
		])
	);
	id(&published, serde_json::json!({ "View": "kanban" }));
	assert_ne!(edit(port, me, keep_view(view("kanban", &[]))).0, 200, "the team's name");
	assert_eq!(edit(port, me, serde_json::json!({ "Fork": { "from": { "Team": { "View": "kanban" } }, "name": "mine" } })).0, 200);
	assert_eq!(library(port, me)["views"]["mine"], layout("mine", "state:kanban"));

	for (bad, why) in [
		(board.replace("group_by = \"repo\"", "group_by = \"type\""), "a layout's view written as another's"),
		(board.replace("{ kanban =", "{ repo ="), "a workflow named as a grouping is"),
	] {
		std::fs::write(ctx.xdg.inner.root.join("config/tedi.toml"), bad).unwrap();
		let out = ctx.run(&["--mock", "web", "--addr", "127.0.0.1:0"]);
		assert!(!out.status.success(), "{why}");
		assert!(out.stderr.contains("repo"), "{why}: {}", out.stderr);
	}
}

#[test]
fn a_views_boxes_are_drafted_a_part_at_a_time_and_kept_with_it() {
	let ctx = TestContext::build();
	let (_server, port) = serve(&ctx, BOARD, &["--viewer-header", "X-Auth-User"]);
	let me = Some("alice");
	let arranged = |view: &str, band: &str, layout: &str| boxed(view, serde_json::json!({ "Arrangement": { "band": band, "layout": layout } }));
	assert_eq!(edit(port, me, arranged("Triage", "Xl", "tabbed")).0, 200);
	assert_eq!(edit(port, me, arranged("Triage", "Sm", "narrow")).0, 200);
	assert_eq!(edit(port, me, boxed("Triage", serde_json::json!({ "Tints": { "triage": "red" } }))).0, 200);
	let drafted = library(port, me)["drafts"]["views"]["Triage"].clone();
	assert_eq!(
		drafted,
		serde_json::json!({
			"name": "Triage", "group_by": "state:kanban", "shown": [],
			"arrangement": { "Sm": "narrow", "Xl": "tabbed" }, "tints": { "triage": "red" },
		})
	);

	let mut main = drafted;
	main["name"] = "main".into();
	let (status, body) = edit(port, me, keep_view(main.clone()));
	assert_eq!(status, 200, "{body}");
	assert_eq!(library(port, me)["views"]["main"], main);

	assert_eq!(edit(port, me, arranged("main", "Xl", "split")).0, 200);
	let held = library(port, me);
	assert_eq!(held["drafts"]["views"]["main"]["arrangement"]["Xl"], "split");
	assert_eq!(held["views"]["main"]["arrangement"]["Xl"], "tabbed", "kept as it was until saved");
	assert_eq!(held["drafts"]["views"]["Triage"]["arrangement"]["Xl"], "tabbed", "each is its own from then on");
	assert_eq!(edit(port, me, keep_view(held["drafts"]["views"]["main"].clone())).0, 200);
	assert!(library(port, me)["drafts"]["views"].get("main").is_none(), "saved: nothing is drafted");

	assert_eq!(edit(port, me, boxed("main", serde_json::json!({ "Shown": ["repo"] }))).0, 200);
	assert_ne!(edit(port, me, boxed("main", serde_json::json!({ "GroupBy": "repo" }))).0, 200, "a view is of one layout");
	assert_eq!(edit(port, me, serde_json::json!({ "Revert": { "View": "main" } })).0, 200);
	assert!(library(port, me)["drafts"]["views"].get("main").is_none());
	assert_ne!(edit(port, me, arranged("nowhere", "Xl", "x")).0, 200);

	let node = |at: &str, layout: &str| boxed("chain", serde_json::json!({ "Arrangement": { "of": at, "band": "Sm", "layout": layout } }));
	assert_eq!(edit(port, me, node("https://github.com/o/r/milestone/1", "stacked")).0, 200);
	assert_eq!(edit(port, me, node("https://github.com/o/r/issues/2", "split")).0, 200);
	assert_ne!(edit(port, me, node("repo:o/r", "split")).0, 200, "terms are no node");
	assert_eq!(
		library(port, me)["drafts"]["views"]["chain"],
		serde_json::json!({
			"name": "chain", "group_by": "chain", "shown": [],
			"nodes": { "https://github.com/o/r/issues/2": { "Sm": "split" }, "https://github.com/o/r/milestone/1": { "Sm": "stacked" } },
		}),
		"each node's leaves are laid out apart"
	);
}

#[test]
fn the_board_carries_its_repos_label_colors_as_of_the_last_pull() {
	let ctx = TestContext::build();
	ctx.remote(
		&crate::common::parse_virtual("- [ ] (t:bug, wontfix) Fix it <!-- @mock_user https://github.com/o/r/issues/1 -->\n  body\n"),
		Some(crate::common::Seed::new(0)),
	);
	ctx.remote_labels("o", "r", &["t:bug", "wontfix"]);
	assert!(ctx.run(&["--mock", "pull", "o/r"]).status.success());
	ctx.remote_labels("o", "r", &["t:bug", "won't fix"]);
	assert!(ctx.run(&["--mock", "pull", "o/r"]).status.success());

	let (_server, port) = serve(&ctx, BOARD, &[]);
	assert_eq!(board(port)["colors"], serde_json::json!({ "o/r": { "t:bug": "ededed", "won't fix": "ededed" } }));
}

#[test]
fn the_board_is_read_in_the_order_of_what_is_shown() {
	let ctx = TestContext::build();
	for (repo, state) in [("a", " "), ("a", "x"), ("b", " "), ("b", "x")] {
		let n = if state == "x" { 2 } else { 1 };
		ctx.remote_in(
			("o", repo).into(),
			&crate::common::parse_virtual(&format!("- [{state}] Task <!-- @mock_user https://github.com/o/{repo}/issues/{n} -->\n  body\n")),
			Some(crate::common::Seed::new(0)),
		);
	}
	let out = ctx.run(&["--mock", "pull", "o/a", "o/b"]);
	assert!(out.status.success(), "{}", out.stderr);

	let (_server, port) = serve(&ctx, BOARD, &[]);
	let order = |first: &[&str]| -> Vec<String> {
		let (status, body) = call(port, "POST", "/api/board", None, Some(serde_json::json!({ "first": first })));
		assert_eq!(status, 200, "{body}");
		body.lines()
			.map(|l| match serde_json::from_str(l).unwrap() {
				Part::Head { .. } => "head".to_string(),
				Part::Ranks(_) => "ranks".to_string(),
				Part::Read { source, .. } => format!("{} {:?}", source.repo, source.holds),
			})
			.filter(|l| !l.ends_with("PullRequests"))
			.collect()
	};
	assert_eq!(
		order(&["is:issue is:closed repo:o/b"]),
		["head", "o/a OpenIssues", "o/b OpenIssues", "ranks", "o/b ClosedIssues", "o/a ClosedIssues"],
		"the open ones rank each other, so they come first whatever is shown"
	);
	assert_eq!(
		order(&["is:issue is:open"]),
		["head", "o/a OpenIssues", "o/b OpenIssues", "ranks", "o/a ClosedIssues", "o/b ClosedIssues"]
	);
}

fn team_file(tinted: &[&str]) -> String {
	let tints: String = tinted.iter().map(|g| format!("{g} = \"red\"\n")).collect();
	format!(
		"# the team's board\n\n[[board.views]]\nname = \"Triage\"\ngroup_by = \"state:kanban\"\nshown = []\n\n[board.views.tints]\n{tints}\n[[board.views]]\nname = \"Repos\"\ngroup_by = \"repo\"\nshown = []\n"
	)
}

/// The board as deployed from `team_file(tinted)`, its history at `CONFIG_REPO`.
fn sourced(tinted: &[&str]) -> String {
	let views = team_file(tinted).replace("# the team's board\n\n", "");
	format!("[board]\nworkflows = {{ kanban = \"preset:kanban\" }}\nsource = {{ repo = \"{CONFIG_REPO}\", path = \"board.toml\", branch = \"main\" }}\n\n{views}")
}

fn view(name: &str, tinted: &[&str]) -> serde_json::Value {
	let mut view = serde_json::json!({ "name": name, "group_by": "state:kanban", "shown": [] });
	for group in tinted {
		view["tints"][group] = "red".into();
	}
	view
}

fn keep_view(view: serde_json::Value) -> serde_json::Value {
	serde_json::json!({ "Keep": { "View": view } })
}

fn catalog(port: u16, user: &str) -> serde_json::Value {
	let (status, body) = call(port, "GET", "/api/catalog", Some(user), None);
	assert_eq!(status, 200, "{body}");
	serde_json::from_str(&body).unwrap()
}

fn entry(catalog: &serde_json::Value, owner: serde_json::Value, item: serde_json::Value) -> &serde_json::Value {
	catalog["entries"]
		.as_array()
		.unwrap()
		.iter()
		.find(|e| e["owner"] == owner && e["item"] == item)
		.unwrap_or_else(|| panic!("no {owner} {item} in {catalog}"))
}

#[test]
fn a_fork_counts_what_each_side_changed_since() {
	let ctx = TestContext::build();
	ctx.remote_file_commit(CONFIG_REPO, "board.toml", "bob", &team_file(&["done"]));
	ctx.remote_file_commit(CONFIG_REPO, "board.toml", "carol", &team_file(&["done", "wont_do"]));
	let gate = ["--viewer-header", "X-Auth-User"];
	let running = sourced(&["done", "wont_do"]);
	let (server, port) = serve(&ctx, &running, &gate);
	let me = Some("alice");
	let triage = serde_json::json!({ "View": "Triage" });
	let mine = serde_json::json!({ "View": "Triage (mine)" });

	let (status, body) = edit(port, me, serde_json::json!({ "Fork": { "from": { "Team": triage }, "name": "Triage (mine)" } }));
	assert_eq!(status, 200, "{body}");
	assert_eq!(
		library(port, me)["forks"],
		serde_json::json!([{ "item": mine, "upstream": { "owner": "Team", "name": "Triage", "version": 2, "ahead": 0 } }])
	);
	let team = catalog(port, "alice");
	let team = entry(&team, serde_json::json!("Team"), triage.clone());
	assert_eq!(team["version"], 2);
	assert_eq!(team["history"].as_array().unwrap().iter().map(|v| v["author"].clone()).collect::<Vec<_>>(), ["bob", "carol"]);
	assert_eq!(team["history"][1]["changes"], serde_json::json!([{ "sign": "Added", "text": "wont_do red" }]));
	assert_eq!(team["forks"], serde_json::json!([{ "viewer": "alice", "name": "Triage (mine)", "ahead": 0, "behind": 0 }]));

	let narrowed = view("Triage (mine)", &["done"]);
	assert_eq!(edit(port, me, keep_view(narrowed.clone())).0, 200);
	assert_eq!(edit(port, me, keep_view(narrowed)).0, 200, "saved unchanged");
	assert_eq!(library(port, me)["forks"][0]["upstream"]["ahead"], 1, "only a save that changed it counts");

	drop(server);
	ctx.remote_file_commit(CONFIG_REPO, "board.toml", "bob", &team_file(&["backlog"]));
	let (_server, port) = serve(&ctx, &running, &gate);
	let catalog = catalog(port, "alice");
	assert_eq!(entry(&catalog, serde_json::json!({ "Viewer": "alice" }), mine.clone())["behind"], 1);
	assert_eq!(entry(&catalog, serde_json::json!("Team"), triage)["history"].as_array().unwrap().len(), 3);
	assert_ne!(edit(port, me, serde_json::json!({ "Pull": mine })).0, 200, "pulling would drop the save it is ahead by");
}

#[test]
fn a_past_commit_with_what_a_view_no_longer_holds_still_reads_as_a_version() {
	let ctx = TestContext::build();
	let past = |query: &str| {
		format!(
			"[[board.views]]\nname = \"Triage\"\nquery = \"{query}\"\nlayout = \"board\"\ngroup_by = \"state:kanban\"\nsort = \"importance\"\nshown = []\n\n[board.columns.notion]\nby = \"state:kanban\"\nlayout = {{ Xl = \"tabbed\" }}\ntints = {{ triage = \"orange\" }}\n"
		)
	};
	ctx.remote_file_commit(CONFIG_REPO, "board.toml", "bob", &past("is:open"));
	ctx.remote_file_commit(CONFIG_REPO, "board.toml", "carol", &past("is:open t:bug"));
	ctx.remote_file_commit(CONFIG_REPO, "board.toml", "bob", &team_file(&["done"]));
	let (_server, port) = serve(&ctx, &sourced(&["done"]), &["--viewer-header", "X-Auth-User"]);
	let catalog = catalog(port, "alice");
	let triage = entry(&catalog, serde_json::json!("Team"), serde_json::json!({ "View": "Triage" }));
	assert_eq!(
		triage["history"]
			.as_array()
			.unwrap()
			.iter()
			.map(|v| (v["author"].clone(), v["changes"].clone()))
			.collect::<Vec<_>>(),
		[
			("bob".into(), serde_json::json!([])),
			("bob".into(), serde_json::json!([{ "sign": "Added", "text": "done red" }]))
		],
		"carol's changed nothing a view holds"
	);
	assert_eq!(triage["version"], 2);
}

fn joined(port: u16, user: Option<&str>) -> serde_json::Value {
	let (status, body) = call(port, "GET", "/api/joined", user, None);
	assert_eq!(status, 200, "{body}");
	serde_json::from_str(&body).unwrap()
}

#[test]
fn a_shared_workspace_is_one_its_writers_edit_and_its_readers_watch() {
	let ctx = TestContext::build();
	let (_server, port) = serve(&ctx, BOARD, &["--viewer-header", "X-Auth-User"]);
	let (alice, bob, carol) = (Some("alice"), Some("bob"), Some("carol"));
	let desk = r#"{"version":2,"grid":{"cells":[{"group":{"id":0,"tabs":["view:Mine"],"active":0},"x":0,"y":0,"w":48,"h":24,"desired_w":null,"desired_x":null,"desired_h":null,"rank":0}],"state":"Settled","next_group_id":1}}"#;
	let mine = view("Mine", &["done"]);
	assert_eq!(edit(port, alice, keep_view(mine.clone())).0, 200);
	assert_eq!(edit(port, alice, keep_workspace("desk", "Xl", desk)).0, 200);
	let at = format!("alice/{}", id(&library(port, alice), serde_json::json!({ "Workspace": "desk" })));
	let join = serde_json::json!({ "Join": at });
	let search = |to: &str| serde_json::json!({ "Joined": { "id": at, "part": { "Search": to } } });
	let access = |link: &str| serde_json::json!({ "Access": { "workspace": "desk", "link": link } });

	assert_ne!(edit(port, bob, join.clone()).0, 200, "its address lets nobody in until its owner says so");
	assert_eq!(edit(port, alice, access("Writer")).0, 200);
	assert_eq!(edit(port, bob, join.clone()).0, 200);
	assert_eq!(edit(port, alice, access("Reader")).0, 200);
	assert_eq!(edit(port, carol, join.clone()).0, 200);
	assert_eq!(edit(port, bob, join.clone()).0, 200, "joining again changes nothing");
	assert_ne!(edit(port, alice, join.clone()).0, 200, "its owner is no member of their own");
	assert_ne!(edit(port, bob, serde_json::json!({ "Join": "../alice/x" })).0, 200, "an owner that isn't a plain name");
	assert_eq!(
		library(port, alice)["access"]["desk"],
		serde_json::json!({ "link": "Reader", "members": { "bob": "Writer", "carol": "Reader" } }),
		"each as its address made them when they joined"
	);

	let held = joined(port, bob);
	assert_eq!(held[&at]["owner"], "alice");
	assert_eq!(held[&at]["name"], "desk");
	assert_eq!(held[&at]["role"], "Writer");
	assert_eq!(held[&at]["workspace"], library(port, alice)["workspaces"]["desk"]);
	assert_eq!(held[&at]["views"], serde_json::json!({ "Mine": mine }), "the owner's own views its tiles name");
	assert_eq!(held[&at]["members"], serde_json::json!({ "bob": "Writer", "carol": "Reader" }));
	assert_eq!(joined(port, carol)[&at]["role"], "Reader");
	assert_eq!(joined(port, alice), serde_json::json!({}));

	assert_eq!(edit(port, bob, search("is:open")).0, 200);
	assert_eq!(library(port, alice)["workspaces"]["desk"]["lens"]["search"], "is:open", "a writer edits the owner's own");
	assert_ne!(edit(port, carol, search("is:closed")).0, 200, "a reader edits nothing of it");
	assert_eq!(library(port, alice)["workspaces"]["desk"]["lens"]["search"], "is:open");

	let rename = serde_json::json!({ "Rename": { "shelf": "Workspaces", "from": "desk", "to": "studio" } });
	assert_eq!(edit(port, alice, rename).0, 200);
	assert_eq!(joined(port, bob)[&at]["name"], "studio", "members follow a rename");
	assert_eq!(edit(port, bob, search("is:closed")).0, 200);
	assert_eq!(library(port, alice)["workspaces"]["studio"]["lens"]["search"], "is:closed");

	let remove = serde_json::json!({ "Member": { "workspace": "studio", "viewer": "carol", "role": null } });
	assert_eq!(edit(port, alice, remove).0, 200);
	assert_eq!(joined(port, carol), serde_json::json!({}));
	assert_eq!(edit(port, bob, serde_json::json!({ "Leave": at })).0, 200);
	assert_eq!(joined(port, bob), serde_json::json!({}));
	assert_ne!(edit(port, bob, search("is:open")).0, 200, "one who left edits nothing of it");
	assert_eq!(library(port, alice)["access"]["studio"]["members"], serde_json::json!({}));

	assert_eq!(edit(port, bob, join).0, 200, "its address still lets one in");
	assert_eq!(edit(port, alice, serde_json::json!({ "Drop": { "shelf": "Workspaces", "name": "studio" } })).0, 200);
	assert_eq!(joined(port, bob), serde_json::json!({}), "a dropped workspace leaves its members with nothing");
}

#[test]
fn a_share_link_pins_what_was_shared() {
	let ctx = TestContext::build();
	let (_server, port) = serve(&ctx, BOARD, &["--viewer-header", "X-Auth-User"]);
	let (alice, bob) = (Some("alice"), Some("bob"));
	let desk = r#"{"version":2,"grid":{"cells":[{"group":{"id":0,"tabs":["view:Mine"],"active":0},"x":0,"y":0,"w":48,"h":24,"desired_w":null,"desired_x":null,"desired_h":null,"rank":0}],"state":"Settled","next_group_id":1}}"#;
	let mut mine = view("Mine", &["done"]);
	mine["tints"] = serde_json::json!({ "triage": "red" });
	mine["arrangement"] = serde_json::json!({ "Xl": "tabbed" });
	assert_eq!(edit(port, alice, keep_view(mine.clone())).0, 200);
	assert_eq!(edit(port, alice, keep_workspace("desk", "Xl", desk)).0, 200);
	assert_eq!(edit(port, alice, lensed("desk", "Scope", "repo:o/*")).0, 200);
	assert_eq!(edit(port, alice, lensed("desk", "Search", "is:open")).0, 200);
	let held = serde_json::json!({ "tiles": { "Xl": desk }, "lens": lens("repo:o/*", "is:open", "rank") });

	let share = |user| {
		let (status, body) = call(port, "POST", "/api/share", user, Some(serde_json::json!({ "item": { "Workspace": "desk" }, "bands": ["Xl"] })));
		assert_eq!(status, 200, "{body}");
		serde_json::from_str::<String>(&body).unwrap()
	};
	let link = share(alice);
	assert_eq!(link, "/l/ws/alice/desk@1?bands=xl");
	assert_eq!(edit(port, alice, keep_view(view("Mine", &[]))).0, 200);
	assert_eq!(edit(port, alice, lensed("desk", "Search", "is:closed")).0, 200);

	let (status, body) = call(port, "POST", "/api/shared", bob, Some(serde_json::json!({ "link": link })));
	assert_eq!(status, 200, "{body}");
	let shared: serde_json::Value = serde_json::from_str(&body).unwrap();
	assert_eq!(shared["construction"], serde_json::json!({ "Workspace": held }), "its lens with its tiles");
	assert_eq!(
		shared["carried"],
		serde_json::json!({ "Mine": [1, mine] }),
		"the view as it stood when the link was copied, its boxes with it"
	);
	assert_eq!(library(port, bob)["received"], serde_json::json!([link]));

	let (status, body) = edit(port, bob, serde_json::json!({ "Fork": { "from": { "Link": link }, "name": "desk" } }));
	assert_eq!(status, 200, "{body}");
	let forked = library(port, bob);
	assert_eq!(forked["workspaces"]["desk"], held);
	assert_eq!(forked["views"]["Mine"], mine);
	assert_eq!(
		forked["forks"],
		serde_json::json!([
			{ "item": { "View": "Mine" }, "upstream": { "owner": { "Viewer": "alice" }, "name": "Mine", "version": 1, "ahead": 0 } },
			{ "item": { "Workspace": "desk" }, "upstream": { "owner": { "Viewer": "alice" }, "name": "desk", "version": 1, "ahead": 0 } },
		])
	);

	assert_eq!(share(alice), "/l/ws/alice/desk@2?bands=xl", "its lens and the view it carries changed since");
	assert_eq!(
		entry(&catalog(port, "bob"), serde_json::json!({ "Viewer": "bob" }), serde_json::json!({ "View": "Mine" }))["behind"],
		1
	);
}

#[test]
fn a_proposal_is_a_pull_request_replacing_only_that_object() {
	let ctx = TestContext::build();
	ctx.remote_file_commit(CONFIG_REPO, "board.toml", "bob", &team_file(&["done"]));
	// listed among what her connection reaches as a repo holding an issue: the mock lists no other
	ctx.remote_in(
		("o", "config").into(),
		&crate::common::parse_virtual("- [ ] Settle the board <!-- @mock_user https://github.com/o/config/issues/1 -->\n  body\n"),
		Some(crate::common::Seed::new(0)),
	);
	crate::web::connect(&ctx, &[("alice", "alice", "ka")]);
	ctx.remote_tokens(&[("ka", "alice", &[CONFIG_REPO])]);
	let (_server, port) = serve(&ctx, &sourced(&["done"]), &["--viewer-header", "X-Auth-User"]);
	let me = Some("alice");
	assert_eq!(call(port, "POST", "/api/refresh", me, Some(serde_json::json!({}))).0, 200);
	let since = Instant::now();
	while !call(port, "GET", "/api/account", me, None).1.contains("\"repos\":1") {
		assert!(since.elapsed() < Duration::from_secs(30), "alice's connection is never pulled: {}", call(port, "GET", "/api/account", me, None).1);
		std::thread::sleep(Duration::from_millis(50));
	}
	assert_eq!(
		edit(port, me, serde_json::json!({ "Fork": { "from": { "Team": { "View": "Triage" } }, "name": "Triage (mine)" } })).0,
		200
	);
	assert_eq!(edit(port, me, keep_view(view("Triage (mine)", &["done", "wont_do"]))).0, 200);

	let (status, body) = call(
		port,
		"POST",
		"/api/propose",
		me,
		Some(serde_json::json!({ "item": { "View": "Triage (mine)" }, "onto": { "Update": "Triage" }, "message": "red is read" })),
	);
	assert_eq!(status, 200, "{body}");
	assert_eq!(serde_json::from_str::<String>(&body).unwrap(), format!("https://github.com/{CONFIG_REPO}/pull/1"));
	let [proposal] = ctx.remote_proposals().try_into().unwrap();
	assert_eq!((proposal.base.as_str(), proposal.path.as_str()), ("main", "board.toml"));
	assert_eq!(proposal.content, team_file(&["done", "wont_do"]));
	assert!(proposal.body.starts_with("red is read\n\n```diff\n+ wont_do red\n```"), "{}", proposal.body);
}

#[test]
fn a_viewers_scope_nests_in_any_scope_by_its_path() {
	let ctx = TestContext::build();
	let (_server, port) = serve(&ctx, BOARD, &["--viewer-header", "X-Auth-User"]);
	let me = Some("alice");
	let keep = |name: &str| edit(port, me, serde_json::json!({ "Keep": { "Scope": { "name": name, "scope": { "repos": ["o/core"] } } } })).0;
	assert_eq!(keep("Main / core"), 200, "inside the team's Main");
	assert_ne!(keep("Nowhere / core"), 200, "inside nothing");
	assert_ne!(keep("Main"), 200, "the team's own path");
	assert_eq!(keep("Main / core / deep"), 200, "inside the viewer's own");

	let (status, body) = edit(port, me, serde_json::json!({ "Rename": { "shelf": "Scopes", "from": "Main / core", "to": "core" } }));
	assert_eq!(status, 200, "{body}");
	let held = self::library(port, me);
	assert_eq!(
		held["scopes"].as_object().unwrap().keys().collect::<Vec<_>>(),
		["core", "core / deep"],
		"what it held moves with it"
	);

	assert_eq!(edit(port, me, serde_json::json!({ "Drop": { "shelf": "Scopes", "name": "core" } })).0, 200);
	let library = self::library(port, me);
	assert_eq!(library["scopes"], serde_json::json!({}));
}

/// A lens sits in a point of the chain or in terms, told apart by the text alone.
#[test]
fn a_point_of_the_chain_is_a_scope() {
	let ctx = TestContext::build();
	let (_server, port) = serve(&ctx, &format!("orgs.Main = [\"o\"]\n{BOARD}"), &["--viewer-header", "X-Auth-User"]);
	let me = Some("alice");
	let (status, setup) = call(port, "GET", "/api/setup", me, None);
	assert_eq!(status, 200, "{setup}");
	assert_eq!(serde_json::from_str::<serde_json::Value>(&setup).unwrap()["orgs"], serde_json::json!({ "main": ["o"] }));

	library(port, me);
	let sit = |scope: &str| edit(port, me, lensed("ws 1", "Scope", scope)).0;
	let held = || library(port, me)["workspaces"]["ws 1"]["lens"]["scope"].as_str().unwrap().to_string();
	for point in [
		"https://github.com/o",
		"https://github.com/o/r",
		"https://github.com/o/r/milestone/1",
		"https://github.com/O/r/issues/1",
	] {
		assert_eq!(sit(point), 200, "{point}");
		assert_eq!(held(), point.to_lowercase());
	}
	let long = format!("https://github.com/{}", "o".repeat(40));
	for bad in [
		"https://github.com/",
		"https://github.com/o/r/pull/1",
		"https://github.com/o/r/issues/x",
		"https://github.com/o is:open",
		&long,
	] {
		assert_ne!(sit(bad), 200, "{bad}");
	}
	assert_eq!(held(), "https://github.com/o/r/issues/1");
	assert_eq!(sit("repo:o/*"), 200, "terms still read as they are");
}

#[test]
fn a_config_whose_orgs_nest_deeper_is_refused() {
	let ctx = TestContext::build();
	std::fs::write(ctx.xdg.inner.root.join("config/tedi.toml"), format!("orgs.a = [\"b\"]\norgs.b = [\"c\"]\n{BOARD}")).unwrap();
	let out = ctx.run(&["--mock", "web", "--addr", "127.0.0.1:0"]);
	assert!(!out.status.success(), "{}", out.stdout);
	let why = "orgs nest one level";
	assert!(out.stderr.contains(why) || out.stdout.contains(why), "stdout: {}, stderr: {}", out.stdout, out.stderr);
}

/// A dock of one tile showing `tab`.
fn dock(tab: &str) -> String {
	format!(
		r#"{{"version":5,"grid":{{"cells":[{{"group":{{"id":0,"tabs":["{tab}"],"active":0}},"x":0,"y":0,"w":64,"h":24,"desired_w":null,"desired_x":null,"desired_h":null,"rank":0}}],"floats":[],"state":"Settled","next_group_id":1}}}}"#
	)
}

#[test]
fn what_was_kept_before_lenses_is_brought_over_as_the_server_starts() {
	let ctx = TestContext::build();
	let past = |query: &str| format!("[[board.views]]\nname = \"Triage\"\nquery = \"{query}\"\ngroup_by = \"state:kanban\"\nsort = \"importance\"\nshown = []\n");
	ctx.remote_file_commit(CONFIG_REPO, "board.toml", "bob", &past("is:open"));
	ctx.remote_file_commit(CONFIG_REPO, "board.toml", "bob", &past("is:open t:bug"));
	ctx.remote_file_commit(CONFIG_REPO, "board.toml", "bob", &team_file(&["done"]));
	let was = |name: &str, query: &str| serde_json::json!({ "name": name, "query": query, "group_by": "repo", "sort": "hours", "shown": ["number"], "layout": "list" });
	let old = serde_json::json!({
		"scope": "Main",
		"workspace": null,
		"on_screen": {
			"tiles": { "Xl": dock("view:Triage") },
			"views": { "Bugs": { "name": "Bugs", "query": "t:bug", "group_by": "repo", "sort": "rank", "shown": [] } },
			"columns": { "Triage": { "state:kanban": { "Xl": "wide" } }, "Bugs": { "repo": { "Md": "narrow" } } },
			"tints": { "Bugs": { "repo": { "o/r": "red" }, "state:kanban": { "triage": "blue" } } },
			"laid": { "Triage": { "state:kanban": "notion" } },
			"locked": ["Triage"],
		},
		"filters": { "Bugs": was("Bugs", "t:bug repo:o/r"), "Main": was("Main", "is:pr"), "Words": was("Words", "crash is:open"), "All": was("All", "") },
		"workspaces": { "ws 1": { "Xl": dock("view:Bugs") } },
		"columns": { "notion": { "by": "state:kanban", "layout": { "Xl": "wide" }, "tints": { "triage": "orange" } } },
		"scopes": { "core": { "repos": ["o/core"] } },
		"favorites": [{ "View": "Bugs" }],
		"ids": { "BugsView": { "View": "Bugs" } },
		"forks": [{ "item": { "View": "All" }, "upstream": { "owner": "Team", "name": "Triage", "version": 2, "ahead": 0 } }],
		"recent": ["ws 1"],
		"received": ["/l/ws/bob/desk@1?bands=xl&scope=Main", "/l/view/team/Triage@2"],
	});
	let pins = serde_json::json!([
		{ "item": { "View": "Mine" }, "versions": [{ "construction": { "View": was("Mine", "is:pr") }, "carried": {} }] },
		{ "item": { "Workspace": "desk" }, "versions": [{ "construction": { "Workspace": { "Xl": dock("view:Mine") } }, "carried": { "Mine": 1 } }] },
	]);
	let web = ctx.xdg.inner.root.join("data/tedi/web");
	std::fs::create_dir_all(web.join("shared")).unwrap();
	std::fs::create_dir_all(web.join("accounts")).unwrap();
	std::fs::write(web.join("alice.json"), old.to_string()).unwrap();
	std::fs::write(web.join("shared/bob.json"), pins.to_string()).unwrap();

	let gate = ["--viewer-header", "X-Auth-User"];
	let running = format!("{}\n[board.scopes.Main]\nrepos = [\"o/*\"]\n", sourced(&["done"]));
	let (server, port) = serve(&ctx, &running, &gate);
	let me = Some("alice");
	let mut held = library(port, me);
	assert_eq!(held["workspace"], "ws 2", "the screen as left was no kept workspace's");
	assert_eq!(
		held["workspaces"],
		serde_json::json!({
			"ws 1": { "tiles": { "Xl": dock("view:Bugs") }, "lens": lens("repo:o/*", "t:bug", "rank") },
			"ws 2": { "tiles": { "Xl": dock("view:kanban") }, "lens": lens("repo:o/*", "is:open t:bug", "importance") },
			"Words": { "tiles": {}, "lens": lens("repo:o/*", "is:open crash", "hours") },
		})
	);
	let boxed = |name: &str| serde_json::json!({ "name": name, "group_by": "repo", "shown": ["number"] });
	let mut bugs = boxed("Bugs");
	bugs["arrangement"] = serde_json::json!({ "Md": "narrow" });
	bugs["tints"] = serde_json::json!({ "o/r": "red" });
	assert_eq!(
		held["views"],
		serde_json::json!({
			"Bugs": bugs, "Main": boxed("Main"), "Words": boxed("Words"), "All": boxed("All"),
			"notion": { "name": "notion", "group_by": "state:kanban", "shown": [], "arrangement": { "Xl": "wide" }, "tints": { "triage": "orange" } },
		})
	);
	assert_eq!(
		held["scopes"],
		serde_json::json!({ "core": { "repos": ["o/core"] }, "Bugs": { "repos": ["o/r"], "terms": "t:bug" }, "Main (2)": { "terms": "is:pr" } }),
		"no filter is lost, and none takes the team's name"
	);
	bugs["shown"] = serde_json::json!([]);
	assert_eq!(
		held["drafts"],
		serde_json::json!({
			"views": { "Bugs": bugs, "kanban": { "name": "kanban", "group_by": "state:kanban", "shown": [], "arrangement": { "Xl": "wide" } } },
			"workspaces": {},
		})
	);
	assert_eq!(held["locked"], serde_json::json!(["kanban"]));
	assert_eq!(held["ids"]["BugsView"], serde_json::json!({ "View": "Bugs" }));
	assert_eq!(held["received"], serde_json::json!(["/l/ws/bob/desk@1?bands=xl", "/l/view/team/Triage@1"]));
	assert_eq!(
		held["forks"][0]["upstream"],
		serde_json::json!({ "owner": "Team", "name": "Triage", "version": null, "ahead": 0 })
	);

	let (status, body) = call(port, "POST", "/api/shared", me, Some(serde_json::json!({ "link": "/l/ws/bob/desk@1?bands=xl" })));
	assert_eq!(status, 200, "{body}");
	let shared: serde_json::Value = serde_json::from_str(&body).unwrap();
	assert_eq!(
		shared["construction"],
		serde_json::json!({ "Workspace": { "tiles": { "Xl": dock("view:Mine") }, "lens": lens("", "is:pr", "hours") } })
	);

	let read = |file: &str| serde_json::from_str::<serde_json::Value>(&std::fs::read_to_string(web.join("before-1").join(file)).unwrap()).unwrap();
	assert_eq!((read("alice.json"), read("shared/bob.json")), (old, pins), "as they were");
	assert_eq!(edit(port, me, lensed("ws 1", "Search", "is:closed")).0, 200);
	held = library(port, me);
	drop(server);
	let (_server, port) = serve(&ctx, &running, &gate);
	assert_eq!(library(port, me), held, "brought over once");
}

#[test]
fn what_was_kept_before_views_were_layouts_is_brought_over_as_the_server_starts() {
	let ctx = TestContext::build();
	let triage = "[board.workflows]\nkanban = \"preset:kanban\"\n\n[[board.views]]\nname = \"Triage\"\ngroup_by = \"state:kanban\"\nshown = []\nhidden = [\"done\"]\n";
	ctx.remote_file_commit(CONFIG_REPO, "board.toml", "bob", triage);
	let docked = |tabs: &[&str]| dock(&tabs.join("\",\""));
	let tabs = ["view:Triage", "view:repo", "builder:Triage", "view:Board", "view:Bugs"];
	let old = serde_json::json!({
		"workspace": "ws 1",
		"views": {
			"Bugs": { "name": "Bugs", "group_by": "state:kanban", "shown": [], "hidden": ["done"] },
			"repo": { "name": "repo", "group_by": "repo", "shown": ["number"] },
		},
		"workspaces": { "ws 1": { "tiles": { "Xl": docked(&tabs), "Md": docked(&["library:columns:mine"]), "Sm": "unreadable" }, "lens": lens("", "", "rank") } },
		"columns": { "mine": { "by": "state:kanban", "arrangement": { "Xl": "tabbed" }, "tints": { "triage": "orange" }, "hidden": ["done"] } },
		"scopes": {},
		"drafts": {
			"views": { "Triage": { "name": "Triage", "group_by": "state:kanban", "shown": ["hours"], "tints": { "triage": "red" }, "hidden": ["done", "wont_do"] } },
			"workspaces": {},
		},
		"laid": { "Triage": "mine" },
		"locked": ["Triage", "repo"],
		"favorites": [{ "View": "Triage" }, { "Columns": "mine" }, { "Columns": "notion" }],
		"ids": { "RepoView": { "View": "repo" }, "MineCols": { "Columns": "mine" } },
		"forks": [
			{ "item": { "View": "Bugs" }, "upstream": { "owner": "Team", "name": "Triage", "version": 1, "ahead": 2 } },
			{ "item": { "Columns": "mine" }, "upstream": { "owner": "Team", "name": "notion", "version": 1, "ahead": 0 } },
		],
		"recent": ["ws 1"],
		"autosaved": {},
		"received": ["/l/columns/bob/theirs@1", "/l/ws/bob/desk@1?bands=xl"],
	});
	let pins = serde_json::json!([
		{ "item": { "Columns": "theirs" }, "versions": [{ "construction": { "Columns": { "by": "repo" } }, "carried": {} }] },
		{ "item": { "Workspace": "desk" }, "versions": [{ "construction": { "Workspace": { "tiles": { "Xl": docked(&["view:Triage"]) }, "lens": lens("", "", "rank") } }, "carried": {} }] },
	]);
	let web = ctx.xdg.inner.root.join("data/tedi/web");
	std::fs::create_dir_all(web.join("shared")).unwrap();
	std::fs::write(web.join("alice.json"), old.to_string()).unwrap();
	std::fs::write(web.join("shared/bob.json"), pins.to_string()).unwrap();
	std::fs::write(web.join("version"), "2").unwrap();

	let gate = ["--viewer-header", "X-Auth-User"];
	let running = format!(
		"[board]\nsource = {{ repo = \"{CONFIG_REPO}\", path = \"board.toml\", branch = \"main\" }}\n\n{}",
		triage.replace("Triage", "kanban").replace("shown = []\nhidden = [\"done\"]", "shown = [\"repo\"]")
	);
	let (server, port) = serve(&ctx, &running, &gate);
	let me = Some("alice");
	let held = library(port, me);
	assert_eq!(
		held["views"],
		serde_json::json!({
			"Bugs": { "name": "Bugs", "group_by": "state:kanban", "shown": [] },
			"repo (2)": { "name": "repo (2)", "group_by": "repo", "shown": ["number"] },
			"mine": { "name": "mine", "group_by": "state:kanban", "shown": ["repo"], "arrangement": { "Xl": "tabbed" }, "tints": { "triage": "orange" } },
		}),
		"none takes the team's name, and a column layout is a view of its grouping"
	);
	assert_eq!(
		held["drafts"]["views"],
		serde_json::json!({ "kanban": { "name": "kanban", "group_by": "state:kanban", "shown": ["hours"], "tints": { "triage": "red" } } }),
		"the one the team's is now"
	);
	let tiles = &held["workspaces"]["ws 1"]["tiles"];
	let tabs = |band: &str| {
		serde_json::from_str::<serde_json::Value>(tiles[band].as_str().unwrap()).unwrap()["grid"]["cells"]
			.as_array()
			.unwrap()
			.iter()
			.map(|c| c["group"]["tabs"].clone())
			.collect::<Vec<_>>()
	};
	assert_eq!(tabs("Xl"), [serde_json::json!(["view:kanban", "view:repo (2)", "view:Board", "view:Bugs"])]);
	assert!(tabs("Md").is_empty());
	assert_eq!(tiles["Sm"], "unreadable");
	assert_eq!(held["locked"], serde_json::json!(["kanban", "repo (2)"]));
	assert_eq!(held["favorites"], serde_json::json!([{ "View": "kanban" }]));
	assert_eq!(held["ids"]["RepoView"], serde_json::json!({ "View": "repo (2)" }));
	assert!(held["ids"].get("MineCols").is_none());
	assert_eq!(
		held["forks"],
		serde_json::json!([{ "item": { "View": "Bugs" }, "upstream": { "owner": "Team", "name": "kanban", "version": null, "ahead": 2 } }])
	);
	assert_eq!(held["received"], serde_json::json!(["/l/ws/bob/desk@1?bands=xl"]));

	let (status, body) = call(port, "POST", "/api/shared", me, Some(serde_json::json!({ "link": "/l/ws/bob/desk@1?bands=xl" })));
	assert_eq!(status, 200, "{body}");
	assert!(body.contains("view:kanban"), "{body}");

	let read = |file: &str| serde_json::from_str::<serde_json::Value>(&std::fs::read_to_string(web.join("before-3").join(file)).unwrap()).unwrap();
	assert_eq!((read("alice.json"), read("shared/bob.json")), (old, pins), "as they were");
	drop(server);
	let (_server, port) = serve(&ctx, &running, &gate);
	assert_eq!(library(port, me), held, "brought over once");
}

#[test]
fn a_viewers_scope_outlives_the_teams_one_it_was_in() {
	let ctx = TestContext::build();
	let gate = ["--viewer-header", "X-Auth-User"];
	let scoped = format!("{BOARD}\n[board.scopes.EV.Main]\nrepos = [\"o/*\"]\n");
	let (server, port) = serve(&ctx, &scoped, &gate);
	let me = Some("alice");
	let keep = |name: &str| edit(port, me, serde_json::json!({ "Keep": { "Scope": { "name": name, "scope": { "repos": ["o/core"] } } } })).0;
	for name in ["core", "EV / Main / core", "EV / Main / core / deep"] {
		assert_eq!(keep(name), 200, "{name}");
	}
	for path in ["EV / Main", "EV / Main / core"] {
		assert_eq!(edit(port, me, serde_json::json!({ "Favorite": { "what": { "Scope": path }, "on": true } })).0, 200, "{path}");
	}
	assert_eq!(edit(port, me, lensed("ws 1", "Scope", "repo:o/*")).0, 200);
	let before = library(port, me);
	drop(server);

	std::fs::write(ctx.xdg.inner.root.join("data/tedi/web/version"), "1").unwrap();
	let gone = BOARD.replace("[board.scopes.Main]\nrepos = [\"o/*\"]\n", "");
	let (_server, port) = serve(&ctx, &gone, &gate);
	let held = library(port, me);
	assert_eq!(held["scopes"].as_object().unwrap().keys().collect::<Vec<_>>(), ["core", "core (2)", "core (2) / deep"]);
	assert_eq!(held["favorites"], serde_json::json!([{ "Scope": "core (2)" }]));
	assert_eq!(held["workspaces"], before["workspaces"]);
}

#[test]
fn bringing_data_over_cut_short_is_run_again_whole() {
	let ctx = TestContext::build();
	let web = ctx.xdg.inner.root.join("data/tedi/web");
	std::fs::create_dir_all(&web).unwrap();
	let old = |scope: &str| serde_json::json!({ "scope": scope, "on_screen": { "tiles": {}, "columns": {} }, "filters": {}, "workspaces": {}, "columns": {}, "favorites": [] }).to_string();
	for viewer in ["alice", "bob"] {
		std::fs::write(web.join(format!("{viewer}.json")), old("Main")).unwrap();
	}
	let gate = ["--viewer-header", "X-Auth-User"];
	let (server, port) = serve(&ctx, BOARD, &gate);
	let over = library(port, Some("bob"));
	assert_eq!(over["workspaces"]["ws 1"]["lens"], lens("repo:o/*", "", "rank"));
	drop(server);

	std::fs::remove_file(web.join("version")).unwrap();
	std::fs::write(web.join("bob.json"), old("Main")).unwrap(); // alice's was written, bob's wasn't
	let (server, port) = serve(&ctx, BOARD, &gate);
	assert_eq!(library(port, Some("alice"))["workspaces"], over["workspaces"]);
	assert_eq!(library(port, Some("bob"))["workspaces"], over["workspaces"]);
	drop(server);

	std::fs::remove_file(web.join("version")).unwrap();
	std::fs::remove_dir_all(web.join("before-1")).unwrap();
	std::fs::write(web.join("alice.json"), old("Main")).unwrap();
	std::fs::write(web.join("bob.json"), "not a library").unwrap();
	let out = ctx.run(&["--mock", "web", "--addr", "127.0.0.1:0"]);
	assert!(!out.status.success());
	assert!(out.stderr.contains("bob"), "{}", out.stderr);
	assert_eq!(std::fs::read_to_string(web.join("alice.json")).unwrap(), old("Main"), "all or nothing");
}

#[test]
fn data_a_later_server_kept_is_not_served() {
	let ctx = TestContext::build();
	let (server, port) = serve(&ctx, BOARD, &[]);
	assert_eq!(edit(port, None, keep_workspace("focus", "Xl", "{}")).0, 200);
	drop(server);
	let web = ctx.xdg.inner.root.join("data/tedi/web");
	std::fs::write(web.join("version"), "99").unwrap();
	let out = ctx.run(&["--mock", "web", "--addr", "127.0.0.1:0"]);
	assert!(!out.status.success());
	assert!(out.stderr.contains("99"), "{}", out.stderr);
}
