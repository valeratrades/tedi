//! Accounts: each viewer behind a gate acts through the GitHub connection their account holds. What its token reaches is
//! all they see, and an edit is made as them; whoever the gate lets in signed out sees and keeps nothing.

use std::{
	collections::BTreeSet,
	time::{Duration, Instant},
};

use serde_json::{Value, json};

use crate::{
	common::{Seed, TestContext, parse_virtual},
	web::{BOARD, SECRET, call, connect, deliver, serve},
};

const TEAM: &str = "https://github.com/o/r/issues/1";
const PRIVATE: &str = "https://github.com/alice/priv/issues/1";
const GATED: [&str; 2] = ["--viewer-header", "X-Auth-User"];

/// Those that name an issue, a repo or a milestone: refused outright, not answered emptily.
const REFUSED: [&str; 8] = [
	"/api/edit", "/api/move", "/api/milestone", "/api/thread", "/api/comment", "/api/review", "/api/conflict", "/api/resolve",
];

/// Sends ticks that say nothing, for as long as it is listened to.
const UNTRIED: &str = "/api/changes";

fn config() -> String {
	format!("github_webhook_secret = \"{SECRET}\"\n\n{BOARD}")
}

/// The team's `o/r#1` and alice's `alice/priv#1` on GitHub; `ka` is alice's token, reaching both, `kb` bob's, reaching neither,
/// `kc` carol's, whom alice lets into her repo.
fn seed(ctx: &TestContext) {
	ctx.remote(&parse_virtual(&format!("- [ ] Team task <!-- @mock_user {TEAM} -->\n  body\n")), Some(Seed::new(0)));
	let secret = parse_virtual(&format!("- [ ] Secret plan <!-- @alice {PRIVATE} -->\n  Secret body\n"));
	ctx.remote_in(("alice", "priv").into(), &secret, Some(Seed::new(0)));
	ctx.remote_milestone("alice/priv", 1, "1d", "Secret day\n\n- #1", &[]);
	// stored with the team's own: GitHub shows the App both ends of the link
	ctx.remote_blocked_by(
		&tedi_task_operations::IssueLink::parse(TEAM).unwrap(),
		&tedi_task_operations::IssueLink::parse(PRIVATE).unwrap(),
		Some(Seed::new(0)),
	);
	ctx.remote_tokens(&[("ka", "alice", &["alice/priv", "o/r"]), ("kb", "bob", &[]), ("kc", "carol", &["alice/priv"])]);
}

fn post(port: u16, user: &str, path: &str, body: Value) -> Value {
	let (status, body) = call(port, "POST", path, Some(user), Some(body));
	assert_eq!(status, 200, "{path}: {body}");
	serde_json::from_str(&body).unwrap()
}

/// The board as `user` is served it, its lines.
fn board(port: u16, user: &str) -> String {
	let (status, body) = call(port, "POST", "/api/board", Some(user), Some(json!({ "first": [] })));
	assert_eq!(status, 200, "{body}");
	body
}

fn until(what: &str, mut holds: impl FnMut() -> bool) {
	let since = Instant::now();
	while !holds() {
		assert!(since.elapsed() < Duration::from_secs(30), "never: {what}");
		std::thread::sleep(Duration::from_millis(50));
	}
}

/// `user` empty: signed out.
fn account(port: u16, user: &str) -> Value {
	let (status, body) = call(port, "GET", "/api/account", Some(user).filter(|u| !u.is_empty()), None);
	assert_eq!(status, 200, "{body}");
	serde_json::from_str(&body).unwrap()
}

/// alice and bob connected, what alice's connection reaches stored and hers, served on the port.
fn with_alice(ctx: &TestContext) -> (crate::web::Server, u16) {
	connect(ctx, &[("alice", "alice", "ka"), ("bob", "bob", "kb")]);
	let (server, port) = serve(ctx, &config(), &GATED);
	until("what alice reaches is pulled", || {
		let board = board(port, "alice");
		board.contains("Secret plan") && board.contains("Team task")
	});
	(server, port)
}

/// Every server fn, as bob would use it to see alice's: `(path, body)`, `None` where it names nothing.
fn attempts() -> Vec<(&'static str, &'static str, Option<Value>)> {
	let link = json!(PRIVATE);
	let item = json!({ "View": "Triage" });
	vec![
		("GET", "/api/setup", None),
		("POST", "/api/board", Some(json!({ "first": ["repo:alice/priv"] }))),
		("POST", "/api/off", Some(json!({ "what": "view Triage", "percent": 0, "late": 0 }))),
		("POST", "/api/query", Some(json!({ "asked": "" }))),
		("POST", "/api/view", Some(json!({ "query": "", "group": "repo" }))),
		("POST", "/api/refresh", Some(json!({}))),
		(
			"POST",
			"/api/edit",
			Some(json!({ "link": link, "edits": [{ "field": "title", "seen": "Secret plan", "new": "x" }] })),
		),
		("POST", "/api/move", Some(json!({ "link": link, "workflow": "kanban", "to": "selected", "seen": null }))),
		("POST", "/api/milestone", Some(json!({ "link": link, "repo": "alice/priv", "seen": null, "new": null }))),
		(
			"POST",
			"/api/milestone",
			Some(json!({ "link": TEAM, "repo": "alice/priv", "seen": null, "new": "https://github.com/alice/priv/milestone/1" })),
		),
		("POST", "/api/thread", Some(json!({ "link": link }))),
		("POST", "/api/comment", Some(json!({ "link": link, "edit": { "Add": { "body": "x" } } }))),
		("POST", "/api/review", Some(json!({ "link": link, "reviewer": "bob", "on": true }))),
		("POST", "/api/conflict", Some(json!({ "link": link }))),
		("POST", "/api/resolve", Some(json!({ "link": link, "resolution": "x" }))),
		("GET", "/api/account", None),
		("GET", "/api/library", None),
		("POST", "/api/library/edit", Some(json!({ "edit": { "Open": "ws 1" } }))),
		("POST", "/api/library/left", Some(json!({ "edits": [{ "Open": "ws 1" }] }))),
		("GET", "/api/catalog", None),
		("GET", "/api/joined", None),
		("POST", "/api/share", Some(json!({ "item": item, "bands": [] }))),
		("POST", "/api/shared", Some(json!({ "link": "/l/view/alice/hers@1" }))),
		("POST", "/api/propose", Some(json!({ "item": item, "onto": { "New": "x" }, "message": "" }))),
	]
}

#[test]
fn what_one_account_brings_is_out_of_anothers_reach() {
	let api = include_str!("../../../tedi_web/src/api.rs");
	let declared: BTreeSet<&str> = ["#[get(\"", "#[post(\"", "#[put(\"", "#[delete(\"", "#[patch(\""]
		.iter()
		.flat_map(|open| api.split(open).skip(1).map(|rest| rest.split('"').next().unwrap()))
		.collect();
	assert!(!api.contains("#[server]"), "a server fn needs a stable path to be tried here");
	let tried: BTreeSet<&str> = attempts().into_iter().map(|(_, path, _)| path).chain([UNTRIED]).collect();
	assert_eq!(declared, tried, "each server fn is tried against another account's scope");

	let ctx = TestContext::build();
	seed(&ctx);
	let (_server, port) = with_alice(&ctx);
	assert!(board(port, "alice").contains("Secret day"), "a milestone of what it reaches is a target");
	assert!(!board(port, "bob").contains("Team task"), "nothing is everyone's: bob reaches what his connection lists");

	for (method, path, body) in attempts() {
		let (status, answer) = call(port, method, path, Some("bob"), body.clone());
		assert!(!answer.contains("Secret"), "{path}: {answer}");
		if REFUSED.contains(&path) {
			assert_ne!(status, 200, "{path} {body:?}: {answer}");
		}
	}
	let (_, refused) = call(port, "POST", "/api/thread", Some("bob"), Some(json!({ "link": PRIVATE })));
	let (_, unheard_of) = call(port, "POST", "/api/thread", Some("bob"), Some(json!({ "link": "https://github.com/alice/nowhere/issues/1" })));
	assert_eq!(refused.replace("priv", "nowhere"), unheard_of, "nor does a refusal tell whether it is here");

	until("bob's connection is pulled", || {
		account(port, "bob")["login"] == "bob" && call(port, "GET", "/api/setup", Some("bob"), None).1.contains("\"bob\":\"bob\"")
	});
	assert!(!board(port, "bob").contains("Secret"), "a connection reaches what its own token lists");

	assert_eq!(
		post(port, "alice", "/api/thread", json!({ "link": PRIVATE }))["comments"],
		json!([]),
		"alice reaches it all along"
	);
}

#[test]
fn what_a_connection_no_longer_reaches_leaves_reach() {
	let ctx = TestContext::build();
	seed(&ctx);
	let (_server, port) = with_alice(&ctx);
	ctx.remote_tokens(&[("ka", "alice", &[])]);
	post(port, "alice", "/api/refresh", json!({}));
	until("it leaves", || !board(port, "alice").contains("Secret"));
	let (status, _) = call(port, "POST", "/api/thread", Some("alice"), Some(json!({ "link": PRIVATE })));
	assert_ne!(status, 200);

	ctx.remote_tokens(&[("ka", "alice", &["alice/priv"])]);
	post(port, "alice", "/api/refresh", json!({}));
	until("it is back", || board(port, "alice").contains("Secret plan"));
	connect(&ctx, &[("bob", "bob", "kb")]);
	assert!(!board(port, "alice").contains("Secret"), "a connection removed takes its reach at once, before any pull");
	let held = account(port, "alice");
	assert_eq!(held["login"], Value::Null);
	assert!(held["unusable"].as_str().unwrap().contains("no GitHub"), "it says why: {held}");

	connect(&ctx, &[("alice", "alice", "ka")]);
	until("it is back with the connection", || board(port, "alice").contains("Secret plan"));
	ctx.remote_tokens(&[]);
	post(port, "alice", "/api/refresh", json!({}));
	until("it leaves with the token GitHub no longer takes", || !board(port, "alice").contains("Secret"));
}

#[test]
fn a_viewers_github_is_their_connection_and_tedi_keeps_no_token() {
	let ctx = TestContext::build();
	seed(&ctx);
	let (_server, port) = with_alice(&ctx);
	let held = account(port, "alice");
	assert_eq!(held["login"], "alice", "the login is the connection's, never typed");
	assert_eq!(held["scopes"][0]["scope"], "alice", "what it reaches is the App's installations it sees, never typed either");
	for path in ["/api/account", "/api/setup", "/api/library"] {
		assert!(!call(port, "GET", path, Some("alice"), None).1.contains("\"ka\""), "{path}");
	}
	let kept = std::fs::read_to_string(ctx.xdg.data_dir().join("web/accounts/alice.json")).unwrap();
	assert!(!kept.contains("ka"), "{kept}");
	assert_eq!(account(port, "carol")["unusable"], "no GitHub is connected to your account");
}

#[test]
fn keys_kept_before_connections_are_dropped_as_the_server_starts() {
	let ctx = TestContext::build();
	seed(&ctx);
	let web = ctx.xdg.data_dir().join("web");
	std::fs::create_dir_all(web.join("accounts")).unwrap();
	std::fs::write(web.join("version"), "3").unwrap();
	std::fs::write(
		web.join("accounts/alice.json"),
		json!({ "login": "alice", "keys": { "alice": "ka" }, "scopes": { "alice": { "listed": ["alice/priv"], "outcome": null } } }).to_string(),
	)
	.unwrap();
	let (_server, port) = serve(&ctx, &config(), &GATED);
	assert!(!web.join("accounts/alice.json").exists());
	assert!(!board(port, "alice").contains("Secret"), "what a key listed is no reach without a connection");
}

#[test]
fn a_move_is_its_viewers() {
	let ctx = TestContext::build();
	seed(&ctx);
	let (_server, port) = with_alice(&ctx);
	let select = |user: &str, link: &str| {
		call(
			port,
			"POST",
			"/api/move",
			Some(user),
			Some(json!({ "link": link, "workflow": "kanban", "to": "selected", "seen": null })),
		)
	};
	let (status, body) = select("carol", TEAM);
	assert_ne!(status, 200, "carol connected nothing: who moves it is unknown: {body}");

	// created since the last pull
	ctx.remote_in(
		("alice", "priv").into(),
		&parse_virtual("- [ ] Fresh <!-- @alice https://github.com/alice/priv/issues/2 -->\n  body\n"),
		Some(Seed::new(100)),
	);
	ctx.remote_tokens(&[("ka", "alice", &["alice/priv"])]);
	for (link, title) in [(TEAM, "Team task"), (PRIVATE, "Secret plan"), ("https://github.com/alice/priv/issues/2", "Fresh")] {
		assert_eq!(select("alice", link), (200, "\"Landed\"".into()));
		let cards = board(port, "alice");
		let card = cards
			.lines()
			.flat_map(|l| serde_json::from_str::<Value>(l).unwrap()["Read"]["cards"].as_array().cloned().unwrap_or_default())
			.find(|c| c["title"] == title);
		let card = card.unwrap_or_else(|| panic!("{title} is stored"));
		assert_eq!((&card["states"]["kanban"], &card["assignees"]), (&json!("selected"), &json!(["alice"])));
	}
}

#[test]
fn a_comment_is_edited_by_its_authors_account_alone() {
	let ctx = TestContext::build();
	seed(&ctx);
	let (_server, port) = with_alice(&ctx);
	connect(&ctx, &[("alice", "alice", "ka"), ("carol", "carol", "kc")]);
	until("carol reaches it", || board(port, "carol").contains("Secret plan"));

	assert_eq!(
		post(port, "alice", "/api/comment", json!({ "link": PRIVATE, "edit": { "Add": { "body": "from alice" } } })),
		"Landed"
	);
	let said = post(port, "carol", "/api/thread", json!({ "link": PRIVATE }))["comments"][0].clone();
	assert_eq!((&said["by"], &said["body"]), (&json!("alice"), &json!("from alice")));

	let change = |new: &str, seen: &str| json!({ "link": PRIVATE, "edit": { "Change": { "id": said["id"], "seen": seen, "new": new } } });
	let refused = post(port, "carol", "/api/comment", change("from carol", "from alice"));
	assert!(refused["Rejected"].is_string(), "{refused}");
	assert_eq!(post(port, "alice", "/api/comment", change("from alice again", "from alice")), "Landed");
	let state: Value = serde_json::from_str(&std::fs::read_to_string(&ctx.mock_state_path).unwrap()).unwrap();
	assert_eq!(state["comments"][0]["body"], "from alice again");
	assert_eq!(state["comments"][0]["owner_login"], "alice");

	// whoever acted, the bytes stored are the store's own
	let stored = |ctx: &TestContext| std::fs::read_to_string(ctx.xdg.data_dir().join("issues/alice/priv/1_-_Secret_plan.md")).unwrap();
	let mut other = TestContext::build();
	other.mock_state_path = ctx.mock_state_path.clone();
	let out = other.run(&["--mock", "pull", "alice/priv"]);
	assert!(out.status.success(), "{}", out.stderr);
	assert_eq!(stored(&ctx), stored(&other));
}

#[test]
fn a_delivery_is_taken_for_what_a_connection_reaches() {
	let ctx = TestContext::build();
	seed(&ctx);
	let (_server, port) = with_alice(&ctx);
	assert_eq!(deliver(port, "stranger/r"), 204);
	ctx.remote_in(
		("alice", "priv").into(),
		&parse_virtual("- [ ] Fresh <!-- @alice https://github.com/alice/priv/issues/2 -->\n  body\n"),
		Some(Seed::new(100)),
	);
	ctx.remote_tokens(&[("ka", "alice", &["alice/priv"])]);
	assert_eq!(deliver(port, "alice/priv"), 202);
	until("it is pulled", || board(port, "alice").contains("Fresh"));
}

#[test]
fn whoever_the_gate_lets_in_signed_out_sees_and_keeps_nothing() {
	let ctx = TestContext::build();
	seed(&ctx);
	let (_server, port) = with_alice(&ctx);

	let (status, setup) = call(port, "GET", "/api/setup", None, None);
	assert_eq!(status, 200, "{setup}");
	let setup: Value = serde_json::from_str(&setup).unwrap();
	assert_eq!((&setup["viewer"], &setup["people"]), (&Value::Null, &json!({})), "nor who has an account here");
	let (status, cards) = call(port, "POST", "/api/board", None, Some(json!({ "first": [] })));
	assert_eq!(status, 200, "{cards}");
	assert!(!cards.contains("Team task") && !cards.contains("Secret"), "{cards}");
	for path in ["/api/library", "/api/joined", "/api/catalog"] {
		assert_eq!(call(port, "GET", path, None, None).0, 200, "{path}");
	}
	assert!(account(port, "")["unusable"].as_str().is_some(), "it says why nothing is reached");

	for (method, path, body) in attempts() {
		let (status, answer) = call(port, method, path, None, body.clone());
		assert!(!answer.contains("Secret") && !answer.contains("Team task"), "{path}: {answer}");
		if REFUSED.contains(&path) || ["/api/library/edit", "/api/share", "/api/propose"].contains(&path) {
			assert_ne!(status, 200, "{path} {body:?}: {answer}");
		}
	}
}
