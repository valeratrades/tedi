//! Integration tests for milestone embedded issue operations.
//!
//! Tests the full `milestones edit` cycle: expand shorthand refs from local issue files,
//! present to editor, sync changes back. Uses `--mock` to skip GitHub API.

use std::{
	io::Write,
	path::{Path, PathBuf},
	process::Command,
	sync::{Arc, Mutex},
};

use crate::common::{ENV_MOCK_CALL_LOG, RunOutput, Seed, TestContext, drain_pipe, get_binary_path, issue_tree, parse_virtual, set_nonblocking};

const ENV_MOCK_PIPE: &str = concat!("tedi", "_MOCK_PIPE");
const ENV_MOCK_STATE: &str = concat!("tedi", "_MOCK_STATE");
const ENV_MOCK_FAIL_GET_MILESTONE: &str = concat!("tedi", "_MOCK_FAIL_GET_MILESTONE");
const ENV_MOCK_REMOTE_EDIT: &str = concat!("tedi", "_MOCK_REMOTE_EDIT");

const ISSUE_10: &str = "- [ ] Titre application <!-- @mock_user https://github.com/o/r/issues/10 -->\n  issue body\n\n  # Blockers\n  - first step\n";

const PARENT_WITH_CHILD: &str =
	"- [ ] Parent <!-- @mock_user https://github.com/o/r/issues/10 -->\n  parent body\n\n  - [ ] Child <!--sub @mock_user https://github.com/o/r/issues/11 -->\n\n    child body\n";

// ─── The ownership chain ──────────────────────────────────────────────────────

const SITE: &str = "https://github.com/ev-service-arb/site/milestone/1";

const TILERS: &str = "https://github.com/ev-main/tilers/milestone/1";
const DATA: &str = "https://github.com/ev-quant/trading_data/milestone/1";
pub(crate) type EditFn = Box<dyn FnOnce(&Path)>;

impl TestContext {
	/// Run `sprints edit 1d --offline` over a stored sprint holding `body`. Returns the output and the sprint as stored after.
	fn milestone_edit_no_changes(&self, body: &str) -> (RunOutput, String) {
		self.milestone_edit_impl(body, None)
	}

	/// The same, modifying the temp file before signaling the pipe.
	fn milestone_edit_with_changes(&self, body: &str, edit_fn: impl FnOnce(&Path) + 'static) -> (RunOutput, String) {
		self.milestone_edit_impl(body, Some(Box::new(edit_fn) as EditFn))
	}

	fn milestone_edit_impl(&self, body: &str, edit_fn: Option<EditFn>) -> (RunOutput, String) {
		self.focus_sprint(body, &[]);
		self.xdg.write_config("config.toml", "github_token = \"test_token\"\n\n[milestones]\nurl = \"o/sprints\"\n");
		let mut cmd = Command::new(get_binary_path());
		cmd.args(["--mock", "--offline", "sprints", "edit", "1d"]);
		let out = self.drive_editor_session(cmd, edit_fn);
		(out, self.stored_milestone("o/sprints", 1).trim_end().to_string())
	}

	/// A stored milestone's body.
	pub(crate) fn stored_milestone(&self, repo: &str, number: u64) -> String {
		use tedi_task_operations::local::{FsReader, Local};
		self.set_issues_dir_override();
		let (owner, repo) = repo.split_once('/').unwrap();
		std::fs::read_to_string(Local::find_milestone_path(tedi_task_operations::RepoInfo::new(owner, repo), number, &FsReader).expect("stored")).unwrap()
	}

	/// Run `sprints edit urgent --offline`, modifying the temp file before signaling the pipe.
	/// `--mock` pins `current_user` to `mock_user` so materialized virtual issues land deterministically.
	fn urgent_edit(&self, edit_fn: impl FnOnce(&Path) + 'static) -> RunOutput {
		self.set_issues_dir_override();
		let mut cmd = Command::new(get_binary_path());
		cmd.args(["--mock", "--offline", "sprints", "edit", "urgent", "--offline"]);
		self.drive_editor_session(cmd, Some(Box::new(edit_fn) as EditFn))
	}

	/// Drive `sprints edit` against the mock GitHub: sets
	/// `MOCK_STATE` so `list`/`get_milestone` are served from the seeded milestones, optionally injects
	/// a GitHub outage via the fail toggle, and applies `edit_fn` once the editor is parked.
	fn milestone_client_edit(&self, args: &[&str], fail_status: Option<&str>, edit_fn: Option<EditFn>) -> RunOutput {
		self.set_issues_dir_override();
		let mut cmd = Command::new(get_binary_path());
		cmd.args(args);
		cmd.env(ENV_MOCK_STATE, &self.mock_state_path);
		if let Some(status) = fail_status {
			cmd.env(ENV_MOCK_FAIL_GET_MILESTONE, status);
		}
		self.drive_editor_session(cmd, edit_fn)
	}

	/// Mock-state entries written here land on the mock remote at its next call (see `remote_issue_edit`).
	fn remote_edit_path(&self) -> PathBuf {
		self.xdg.inner.root.join("mock_remote_edit.json")
	}

	/// Someone else editing issue `number` on GitHub: `f` rewrites its seeded mock entry. Calling the
	/// returned edit makes it, and the running binary sees it from its next GitHub call on.
	fn remote_issue_edit(&self, number: u64, f: impl FnOnce(&mut serde_json::Value)) -> impl FnOnce() + 'static {
		let state: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&self.mock_state_path).unwrap()).unwrap();
		let mut issue = state["issues"]
			.as_array()
			.unwrap()
			.iter()
			.find(|i| i["number"] == number)
			.expect("seed the issue with remote() first")
			.clone();
		f(&mut issue);
		let (path, edit) = (self.remote_edit_path(), serde_json::json!({ "issues": [issue] }).to_string());
		move || std::fs::write(path, edit).unwrap()
	}

	/// Spawn the binary with the mock-editor pipe attached, apply `edit_fn` to the tmp file
	/// once the binary is parked in the editor, then signal the pipe and collect output.
	pub(crate) fn drive_editor_session(&self, mut cmd: Command, edit_fn: Option<EditFn>) -> RunOutput {
		cmd.envs(crate::common::BINARY_ENV);
		cmd.env(concat!("tedi", "_GITHUB_TOKEN"), "test_token");
		cmd.env(ENV_MOCK_PIPE, &self.pipe_path);
		cmd.env(ENV_MOCK_REMOTE_EDIT, self.remote_edit_path());
		cmd.env(ENV_MOCK_CALL_LOG, self.call_log_path());
		for (key, value) in self.xdg.env_vars() {
			cmd.env(key, value);
		}
		cmd.stdout(std::process::Stdio::piped());
		cmd.stderr(std::process::Stdio::piped());

		let mut child = cmd.spawn().unwrap();
		let mut stdout = child.stdout.take().unwrap();
		let mut stderr = child.stderr.take().unwrap();
		set_nonblocking(&stdout);
		set_nonblocking(&stderr);

		let pipe_path = self.pipe_path.clone();
		let mut stdout_buf = Vec::new();
		let mut stderr_buf = Vec::new();
		let mut edit_fn = edit_fn;
		let mut signaled = false;

		while child.try_wait().unwrap().is_none() {
			drain_pipe(&mut stdout, &mut stdout_buf);
			drain_pipe(&mut stderr, &mut stderr_buf);

			if !signaled {
				std::thread::sleep(std::time::Duration::from_millis(100));
				let stderr_so_far = String::from_utf8_lossy(&stderr_buf);

				// Apply edit once the binary is waiting on pipe; a file edited in place is the edit's own to find
				if edit_fn.is_some() && stderr_so_far.contains("Waiting for signal on pipe") {
					(edit_fn.take().unwrap())(&parse_tmp_path(&stderr_so_far).unwrap_or_default());
				}

				// Signal the pipe (no-edit case signals immediately; edit case signals after editing)
				if edit_fn.is_none() {
					#[cfg(unix)]
					{
						use std::os::unix::fs::OpenOptionsExt;
						if let Ok(mut pipe) = std::fs::OpenOptions::new().write(true).custom_flags(libc::O_NONBLOCK).open(&pipe_path)
							&& pipe.write_all(b"x").is_ok()
						{
							signaled = true;
						}
					}
				}
			}
			std::thread::sleep(std::time::Duration::from_millis(10));
		}

		drain_pipe(&mut stdout, &mut stdout_buf);
		drain_pipe(&mut stderr, &mut stderr_buf);
		child.wait().unwrap();

		RunOutput {
			status: child.try_wait().unwrap().unwrap(),
			stdout: String::from_utf8_lossy(&stdout_buf).into_owned(),
			stderr: String::from_utf8_lossy(&stderr_buf).into_owned(),
		}
	}
}

/// Extract the edited buffer's tmp_path from stderr output.
/// Looks for `[milestone] tmp_path: <path>` (or `[view] …`).
fn parse_tmp_path(stderr: &str) -> Option<PathBuf> {
	for line in stderr.lines() {
		if let Some(rest) = line.split_once("] tmp_path: ").filter(|(tag, _)| tag.starts_with('[')).map(|(_, rest)| rest) {
			return Some(PathBuf::from(rest.trim()));
		}
	}
	None
}

/// Shorthand ref at root level gets expanded to full embedded issue view.
#[tokio::test]
async fn test_expand_shorthand_ref() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi = parse_virtual(
		"- [ ] My Issue <!-- @mock_user https://github.com/o/r/issues/10 -->\n\
		 \tbody\n\
		 \n\
		 \t# Blockers\n\
		 \t- task alpha\n\
		 \t- task beta\n",
	);
	ctx.local(&vi, Some(Seed::new(0))).await;

	let (out, result) = ctx.milestone_edit_no_changes("# Sprint\n\n- o/r#10\n\nFooter");

	assert!(out.status.success(), "stderr: {}", out.stderr);
	insta::assert_snapshot!(result, @"
	# Sprint

	- o/r#10

	Footer
	");
}

/// Child issue (nested under a parent dir) can be found and expanded.
#[tokio::test]
async fn test_expand_child_issue() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	// Create parent issue (dir-format, has children)
	let parent_vi = parse_virtual(
		"- [ ] Parent Issue <!-- @mock_user https://github.com/o/r/issues/1 -->\n\
		 \tparent body\n\
		 \n\
		 \t## Sub-issues\n\
		 \t- [ ] Child Issue <!-- @mock_user https://github.com/o/r/issues/2 -->\n",
	);
	ctx.local(&parent_vi, Some(Seed::new(0))).await;

	// The milestone references the child issue
	let (out, result) = ctx.milestone_edit_no_changes("- o/r#2");

	assert!(out.status.success(), "stderr: {}", out.stderr);
	insta::assert_snapshot!(result, @"- o/r#2");
}

/// Adding blockers to an issue that has none should sync them to the issue file.
#[tokio::test]
async fn test_milestone_edit_adds_blockers() {
	use crate::common::are_you_sure::read_issue_file;

	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	// Issue starts with NO blockers
	let vi = parse_virtual("- [ ] Empty Issue <!-- @mock_user https://github.com/o/r/issues/50 -->\n\tjust a body\n");
	ctx.local(&vi, Some(Seed::new(0))).await;

	let (out, result_milestone) = ctx.milestone_edit_with_changes("- o/r#50", |tmp_path| {
		let content = std::fs::read_to_string(tmp_path).unwrap();
		let new_content = content.trim_end().to_string() + "\n\t# Blockers\n\t- todo\n";
		std::fs::write(tmp_path, new_content).unwrap();
	});

	assert!(out.status.success(), "milestones edit should succeed. stderr: {}", out.stderr);

	// The milestone description should be collapsed to a bare link in a list
	assert_eq!(result_milestone, "- https://github.com/o/r/issues/50");

	// The issue file should now have the blockers
	ctx.set_issues_dir_override();
	let issue_path =
		tedi_task_operations::local::Local::find_by_number(tedi_task_operations::RepoInfo::new("o", "r"), 50, tedi_task_operations::local::FsReader).expect("issue #50 should still exist");
	let issue_content = read_issue_file(&issue_path);
	insta::assert_snapshot!(issue_content, @"
	- [ ] Empty Issue <!-- @mock_user https://github.com/o/r/issues/50 -->
		just a body

		# Blockers
		- todo
	");
}

/// `[.]` is a first-class state, not a checkbox tedi merely tolerates: it must survive the
/// expand → edit → collapse → re-expand cycle of a sprint.
#[tokio::test]
async fn test_partial_state_survives_sprint_edit() {
	use crate::common::are_you_sure::read_issue_file;

	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi = parse_virtual("- [.] Half Done <!-- @mock_user https://github.com/o/r/issues/10 -->\n\tbody\n");
	ctx.local(&vi, Some(Seed::new(0))).await;

	let buffer = ctx.xdg.inner.root.join("expanded_buffer.md");
	let capture = buffer.clone();
	let (out, milestone) = ctx.milestone_edit_with_changes("- o/r#10", move |tmp_path| {
		std::fs::copy(tmp_path, &capture).unwrap();
		let content = std::fs::read_to_string(tmp_path).unwrap();
		std::fs::write(tmp_path, content.trim_end().to_string() + "\n\t# Blockers\n\t- keep going\n").unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);

	let snap_before = std::fs::read_to_string(&buffer).unwrap();
	ctx.set_issues_dir_override();
	let path =
		tedi_task_operations::local::Local::find_by_number(tedi_task_operations::RepoInfo::new("o", "r"), 10, tedi_task_operations::local::FsReader).expect("issue #10 should still exist");
	insta::assert_snapshot!(format!("{snap_before}\n---\n{milestone}\n---\n{}", read_issue_file(&path)), @r"
	- \[.] Half Done <!-- @mock_user https://github.com/o/r/issues/10 --> <!--{{{3-->
		body
		<!--}}}1-->
	---
	- https://github.com/o/r/issues/10
	---
	- \[.] Half Done <!-- @mock_user https://github.com/o/r/issues/10 -->
		body

		# Blockers
		- keep going
	");
}

/// `sprints edit urgent`: adding issues and plain-text items persists to
/// `$XDG_DATA_HOME/tedi/issues/urgent.md`, and the file survives selection polling.
#[tokio::test]
async fn test_urgent_edit_persists() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi = parse_virtual("- [ ] My Issue <!-- @mock_user https://github.com/o/r/issues/10 -->\n\tbody\n");
	ctx.local(&vi, Some(Seed::new(0))).await;

	let out = ctx.urgent_edit(|tmp_path| {
		std::fs::write(tmp_path, "- equilibre people research\n  - linkedin token\n- o/r#10\n- pay for Tokyo server\n").unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Updated urgent sprint"), "stdout: {}", out.stdout);

	insta::assert_snapshot!(ctx.xdg.read_data("issues/urgent.md"), @"
	- equilibre people research
		- linkedin token
	- https://github.com/o/r/issues/10
	- pay for Tokyo server
	");

	// eww polls `sprints selected current` every 0.5s — it must never eat the urgent file
	let poll = ctx.run(&["--offline", "sprints", "selected", "current"]);
	assert!(ctx.xdg.data_exists("issues/urgent.md"), "urgent.md was deleted by selection polling");
	assert!(poll.status.success(), "stderr: {}", poll.stderr);
}

/// Urgent is section-less: a header typed into it is inert, so it is saved as written and warned
/// about rather than being silently honoured as a section.
#[tokio::test]
async fn test_urgent_headers_warn() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let out = ctx.urgent_edit(|tmp_path| {
		std::fs::write(tmp_path, "# Must\n\n- pay for Tokyo server\n").unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stderr.contains("urgent is a flat list"), "expected a header warning, stderr: {}", out.stderr);
	insta::assert_snapshot!(ctx.xdg.read_data("issues/urgent.md"), @"
	# Must

	- pay for Tokyo server
	");
}

/// A text-only urgent file (no issue links at all) must survive selection polling —
/// regression test for the auto-clear wiping freshly saved urgent content.
#[tokio::test]
async fn test_urgent_text_only_survives_selection_polling() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let out = ctx.urgent_edit(|tmp_path| {
		std::fs::write(tmp_path, "- pay for Tokyo server\n- extend tba -u\n").unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);

	let _ = ctx.run(&["--offline", "sprints", "selected", "current"]);
	insta::assert_snapshot!(ctx.xdg.read_data("issues/urgent.md"), @"
	- pay for Tokyo server
	- extend tba -u
	");
}

/// Once every issue in urgent is closed, selection polling prunes the closed links
/// but keeps plain-text items.
#[tokio::test]
async fn test_urgent_prunes_closed_issues() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi = parse_virtual("- [x] Done Issue <!-- @mock_user https://github.com/o/r/issues/60 -->\n\tbody\n");
	ctx.local(&vi, Some(Seed::new(0))).await;
	ctx.xdg.write_data("issues/urgent.md", "- https://github.com/o/r/issues/60\n- pay for Tokyo server\n");

	let _ = ctx.run(&["--offline", "sprints", "selected", "current"]);
	insta::assert_snapshot!(ctx.xdg.read_data("issues/urgent.md"), @"- pay for Tokyo server");
}

/// Urgent drops a closed (or rejected) issue the moment it is processed, even while open
/// issues keep the sprint alive — unlike a normal sprint, which keeps them until hand-removed.
#[tokio::test]
async fn test_urgent_prunes_closed_beside_open() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let done = parse_virtual("- [x] Done Issue <!-- @mock_user https://github.com/o/r/issues/60 -->\n\tbody\n");
	ctx.local(&done, Some(Seed::new(0))).await;
	let rejected = parse_virtual("- \\[-] Rejected Issue <!-- @mock_user https://github.com/o/r/issues/61 -->\n\tbody\n");
	ctx.local(&rejected, Some(Seed::new(1))).await;
	let open = parse_virtual("- [ ] Open Issue <!-- @mock_user https://github.com/o/r/issues/62 -->\n\tbody\n");
	ctx.local(&open, Some(Seed::new(2))).await;
	ctx.xdg.write_data(
		"issues/urgent.md",
		"- https://github.com/o/r/issues/60\n- https://github.com/o/r/issues/61\n- https://github.com/o/r/issues/62\n- pay for Tokyo server\n",
	);

	let _ = ctx.run(&["--offline", "sprints", "selected", "current"]);
	insta::assert_snapshot!(ctx.xdg.read_data("issues/urgent.md"), @"
	- https://github.com/o/r/issues/62
	- pay for Tokyo server
	");
}

/// An urgent file holding nothing but closed issues gets deleted by selection polling.
#[tokio::test]
async fn test_urgent_deleted_when_all_issues_closed() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi = parse_virtual("- [x] Done Issue <!-- @mock_user https://github.com/o/r/issues/60 -->\n\tbody\n");
	ctx.local(&vi, Some(Seed::new(0))).await;
	ctx.xdg.write_data("issues/urgent.md", "- https://github.com/o/r/issues/60\n");

	let _ = ctx.run(&["--offline", "sprints", "selected", "current"]);
	assert!(!ctx.xdg.data_exists("issues/urgent.md"), "fully-closed urgent file should be deleted");
}

/// While an edit session holds the urgent lock, selection polling must not clean up the file.
#[tokio::test]
async fn test_urgent_cleanup_deferred_during_edit() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi = parse_virtual("- [x] Done Issue <!-- @mock_user https://github.com/o/r/issues/60 -->\n\tbody\n");
	ctx.local(&vi, Some(Seed::new(0))).await;
	ctx.xdg.write_data("issues/urgent.md", "- https://github.com/o/r/issues/60\n");

	let envs: Vec<(&'static str, PathBuf)> = ctx.xdg.env_vars();
	let urgent_host = ctx.xdg.data_dir().join("issues/urgent.md");
	let out = ctx.urgent_edit(move |tmp_path| {
		// the binary is parked in the editor holding the lock — polling now would have
		// deleted the fully-closed urgent file if cleanup didn't defer to the lock
		let mut cmd = Command::new(get_binary_path());
		cmd.args(["--offline", "sprints", "selected", "current"]);
		cmd.envs(crate::common::BINARY_ENV);
		for (key, value) in &envs {
			cmd.env(key, value);
		}
		cmd.output().unwrap();
		assert!(urgent_host.exists(), "urgent.md was cleaned up mid-edit");

		std::fs::write(tmp_path, "- kept through the edit\n").unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);
	insta::assert_snapshot!(ctx.xdg.read_data("issues/urgent.md"), @"- kept through the edit");
}

/// A new `- [ ] task` in the urgent list becomes a numbered local virtual issue,
/// and the urgent list stores its link.
#[tokio::test]
async fn test_urgent_new_task_materializes_virtual_issue() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let out = ctx.urgent_edit(|tmp_path| {
		std::fs::write(tmp_path, "- [ ] some new task\n  # Blockers\n  - first step\n").unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Created virtual issue virtual#1"), "stdout: {}", out.stdout);

	// a virtual issue's link is its own (absolute) file path; redact the tmp prefix for a stable snapshot
	let issues_str = ctx.xdg.data_dir().join("issues").display().to_string();
	assert_eq!(ctx.xdg.read_data("issues/urgent.md").replace(&issues_str, "<ISSUES>"), "- <ISSUES>/virtual/1_-_some_new_task.md");

	ctx.set_issues_dir_override();
	let path = tedi_task_operations::local::Local::find_by_number(tedi_task_operations::RepoInfo::Virtual, 1, tedi_task_operations::local::FsReader)
		.expect("materialized issue must be findable by number");
	insta::assert_snapshot!(std::fs::read_to_string(&path).unwrap().replace(&issues_str, "<ISSUES>"), @"
	- [ ] some new task <!-- virtual <ISSUES>/virtual/1_-_some_new_task.md -->
		# Blockers
		- first step
	");

	let meta: serde_json::Value = serde_json::from_str(&ctx.xdg.read_data("issues/virtual/.meta.json")).unwrap();
	assert_eq!(meta["next_virtual_issue_number"], serde_json::json!(2));

	// selection plumbing: the materialized issue's blocker is the current selection
	let poll = ctx.run(&["--offline", "sprints", "selected", "current"]);
	assert!(poll.status.success(), "stderr: {}", poll.stderr);
	assert!(poll.stdout.contains("first step"), "stdout: {}", poll.stdout);
}

/// A materialized virtual issue re-expands on the next urgent edit, and blocker
/// edits sync back to its file.
#[tokio::test]
async fn test_urgent_virtual_issue_reexpands_and_syncs_blockers() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let out = ctx.urgent_edit(|tmp_path| {
		std::fs::write(tmp_path, "- [ ] some new task\n  # Blockers\n  - first step\n").unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);

	let out = ctx.urgent_edit(|tmp_path| {
		let content = std::fs::read_to_string(tmp_path).unwrap();
		assert!(content.contains("<!-- virtual "), "second edit must open on the expanded virtual issue, got:\n{content}");
		assert!(
			content.contains("virtual/1_-_some_new_task.md -->"),
			"second edit must open on the expanded virtual issue, got:\n{content}"
		);
		std::fs::write(tmp_path, content.trim_end().to_string() + "\n\t- second step\n").unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);

	let issues_str = ctx.xdg.data_dir().join("issues").display().to_string();
	assert_eq!(ctx.xdg.read_data("issues/urgent.md").replace(&issues_str, "<ISSUES>"), "- <ISSUES>/virtual/1_-_some_new_task.md");

	ctx.set_issues_dir_override();
	let path = tedi_task_operations::local::Local::find_by_number(tedi_task_operations::RepoInfo::Virtual, 1, tedi_task_operations::local::FsReader).expect("issue #1 should still exist");
	insta::assert_snapshot!(std::fs::read_to_string(&path).unwrap().replace(&issues_str, "<ISSUES>"), @"
	- [ ] some new task <!-- virtual <ISSUES>/virtual/1_-_some_new_task.md -->
		# Blockers
		- first step
		- second step
	");
}

/// A body edit typed into an issue expanded inside a sprint must reach the issue's file.
/// The sprint stores only links, so anything the collapse drops and no sync carries is lost
/// silently — the edit reads as saved ("Updated urgent sprint") and is gone on the next open.
#[tokio::test]
async fn test_urgent_edit_body_change_reaches_issue_file() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let out = ctx.urgent_edit(|tmp_path| {
		std::fs::write(tmp_path, "- [ ] blast everybody in the group\n  do like 50/day to not get flagged.\n").unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);

	let out = ctx.urgent_edit(|tmp_path| {
		let content = std::fs::read_to_string(tmp_path).unwrap();
		std::fs::write(
			tmp_path,
			content.replacen("\tdo like 50/day to not get flagged.\n", "\tdo like 50/day to not get flagged.\n\ttest\n", 1),
		)
		.unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);

	ctx.set_issues_dir_override();
	let issues_str = ctx.xdg.data_dir().join("issues").display().to_string();
	let path = tedi_task_operations::local::Local::find_by_number(tedi_task_operations::RepoInfo::Virtual, 1, tedi_task_operations::local::FsReader).expect("issue #1 should still exist");
	insta::assert_snapshot!(std::fs::read_to_string(&path).unwrap().replace(&issues_str, "<ISSUES>"), @"
	- [ ] blast everybody in the group <!-- virtual <ISSUES>/virtual/1_-_blast_everybody_in_the_group.md -->
		do like 50/day to not get flagged.
		test
	");
}

/// Same loss on the milestone-sprint path: a body line typed under an expanded issue must land
/// in the issue's own file, not stop at the sprint that only stores links.
#[tokio::test]
async fn test_milestone_edit_body_change_reaches_issue_file() {
	use crate::common::are_you_sure::read_issue_file;

	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi = parse_virtual("- [ ] Bodied Issue <!-- @mock_user https://github.com/o/r/issues/50 -->\n\tjust a body\n");
	ctx.local(&vi, Some(Seed::new(0))).await;

	let (out, _) = ctx.milestone_edit_with_changes("- o/r#50", |tmp_path| {
		let content = std::fs::read_to_string(tmp_path).unwrap();
		std::fs::write(tmp_path, content.replacen("\tjust a body\n", "\tjust a body\n\tand a second line\n", 1)).unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);

	ctx.set_issues_dir_override();
	let path =
		tedi_task_operations::local::Local::find_by_number(tedi_task_operations::RepoInfo::new("o", "r"), 50, tedi_task_operations::local::FsReader).expect("issue #50 should still exist");
	insta::assert_snapshot!(read_issue_file(&path), @"
	- [ ] Bodied Issue <!-- @mock_user https://github.com/o/r/issues/50 -->
		just a body
		and a second line
	");
}

/// Ticking an issue's checkbox in a sprint must close the issue. Same loss as the body edit:
/// nothing but blockers is carried back, so the state reverts on the next open.
#[tokio::test]
async fn test_milestone_edit_state_change_reaches_issue_file() {
	use crate::common::are_you_sure::read_issue_file;

	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi = parse_virtual("- [ ] Tickable Issue <!-- @mock_user https://github.com/o/r/issues/51 -->\n\tjust a body\n");
	ctx.local(&vi, Some(Seed::new(0))).await;

	let (out, _) = ctx.milestone_edit_with_changes("- o/r#51", |tmp_path| {
		let content = std::fs::read_to_string(tmp_path).unwrap();
		std::fs::write(tmp_path, content.replacen("- [ ] Tickable Issue", "- [x] Tickable Issue", 1)).unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);

	ctx.set_issues_dir_override();
	let path =
		tedi_task_operations::local::Local::find_by_number(tedi_task_operations::RepoInfo::new("o", "r"), 51, tedi_task_operations::local::FsReader).expect("issue #51 should still exist");
	insta::assert_snapshot!(read_issue_file(&path), @"
	- [x] Tickable Issue <!-- @mock_user https://github.com/o/r/issues/51 -->
		just a body
	");
}

/// A folded GitHub comment must survive the sprint round-trip untouched: the sync now writes the
/// whole issue back, so a comment the render/parse cycle mangled would be rewritten on every
/// unrelated sprint edit. The edit here touches a *different* issue — this one must not move.
#[tokio::test]
async fn test_sprint_edit_leaves_commented_issue_byte_identical() {
	use crate::common::are_you_sure::read_issue_file;

	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let commented = parse_virtual(
		"- [ ] Commented Issue <!-- @mock_user https://github.com/o/r/issues/60 -->\n\n  body text\n\n  <!-- @mock_user https://github.com/o/r/issues/60#issuecomment-12345 -->\n  someone else's comment\n",
	);
	ctx.local(&commented, Some(Seed::new(0))).await;
	let other = parse_virtual("- [ ] Other Issue <!-- @mock_user https://github.com/o/r/issues/61 -->\n\tuntouched\n");
	ctx.local(&other, Some(Seed::new(0))).await;

	ctx.set_issues_dir_override();
	let path = tedi_task_operations::local::Local::find_by_number(tedi_task_operations::RepoInfo::new("o", "r"), 60, tedi_task_operations::local::FsReader).expect("issue #60 should exist");
	let before = read_issue_file(&path);

	let (out, _) = ctx.milestone_edit_with_changes("- o/r#60\n- o/r#61", |tmp_path| {
		let content = std::fs::read_to_string(tmp_path).unwrap();
		std::fs::write(tmp_path, content.replacen("\tuntouched\n", "\tuntouched\n\tedited\n", 1)).unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);

	ctx.set_issues_dir_override();
	let path =
		tedi_task_operations::local::Local::find_by_number(tedi_task_operations::RepoInfo::new("o", "r"), 60, tedi_task_operations::local::FsReader).expect("issue #60 should still exist");
	assert_eq!(read_issue_file(&path), before, "an unrelated sprint edit rewrote a commented issue");
}

/// A task list living in an issue's own body is that issue's content, expanded into the sprint
/// under its block. Materialization must not read those lines as fresh sprint tasks and spawn
/// issues out of them.
#[tokio::test]
async fn test_sprint_edit_leaves_body_task_list_alone() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi = parse_virtual("- [ ] Listed Issue <!-- @mock_user https://github.com/o/r/issues/62 -->\n\tintro\n\n\t- [ ] first step\n\t- [ ] second step\n");
	ctx.local(&vi, Some(Seed::new(0))).await;

	let (out, _) = ctx.milestone_edit_with_changes("- o/r#62", |tmp_path| {
		let content = std::fs::read_to_string(tmp_path).unwrap();
		std::fs::write(tmp_path, content.replacen("\tintro\n", "\tintro, edited\n", 1)).unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(!out.stdout.contains("Creating issue"), "body task list must not materialize. stdout: {}", out.stdout);
	assert!(!ctx.xdg.data_exists("issues/virtual"), "body task list must not spawn a virtual project");
}

/// Stray text under `# Blockers` belongs to no blocker item, so the edit can't be committed
/// faithfully — it is refused loudly with the buffer preserved, never silently dropped.
#[tokio::test]
async fn test_sprint_edit_orphan_blocker_line_is_refused_loudly() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi = parse_virtual("- [ ] Blocked Issue <!-- @mock_user https://github.com/o/r/issues/62 -->\n\t# Blockers\n\t- real blocker\n");
	ctx.local(&vi, Some(Seed::new(0))).await;

	let (out, _) = ctx.milestone_edit_with_changes("- o/r#62", |tmp_path| {
		let content = std::fs::read_to_string(tmp_path).unwrap();
		std::fs::write(tmp_path, content.replacen("\t# Blockers\n", "\t# Blockers\n\torphan line\n", 1)).unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stderr.contains("issues/62 was not saved"), "stderr: {}", out.stderr);
	assert!(out.stderr.contains("rejected-changes.md"), "stderr: {}", out.stderr);
	assert!(!local_issue(62).contains("orphan line"), "{}", local_issue(62));
}

/// Category headers (with an issue ref among children) and single-word childless
/// items stay plain text — no virtual project gets created for them.
#[tokio::test]
async fn test_urgent_edit_skips_category_headers_and_half_typed() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi = parse_virtual("- [ ] My Issue <!-- @mock_user https://github.com/o/r/issues/10 -->\n\tbody\n");
	ctx.local(&vi, Some(Seed::new(0))).await;

	let out = ctx.urgent_edit(|tmp_path| {
		std::fs::write(tmp_path, "- [ ] discretionary_engine\n  - [ ] o/r#10\n- [ ] halftyped\n").unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);

	assert!(!ctx.xdg.data_exists("issues/virtual"), "no virtual project should be created for skipped items");
	insta::assert_snapshot!(ctx.xdg.read_data("issues/urgent.md"), @"
	- [ ] discretionary_engine
		- https://github.com/o/r/issues/10

	- [ ] halftyped
	");
}

/// The `1d` sprint focused at `path`, with milestones (`(url, title, closed, body)`) stored beside it.
fn seed_selection(ctx: &TestContext, sprint: &str, milestones: &[(&str, &str, bool, &str)], path: &[&str]) {
	for (url, title, closed, body) in milestones {
		ctx.store_milestone(url, title, *closed, body);
	}
	ctx.focus_sprint(sprint, path);
}

/// Milestone as a select target: `--down` lands on it (output shows the cached title and
/// the auto-resolved top open issue), `selected *` ops act on the resolved issue, and
/// `--in`/`--down`/`--out` navigate inside the milestone and back out.
#[tokio::test]
async fn test_select_tree_navigation_through_milestone() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi10 = parse_virtual("- [ ] Sprint Issue <!-- @mock_user https://github.com/o/r/issues/10 -->\n\n  # Blockers\n  - sprint task\n");
	let vi20 = parse_virtual("- [ ] Ms Twenty <!-- @mock_user https://github.com/o/r/issues/20 -->\n\n  # Blockers\n  - milestone task one\n");
	let vi21 = parse_virtual("- [ ] Ms TwentyOne <!-- @mock_user https://github.com/o/r/issues/21 -->\n\n  # Blockers\n  - milestone task two\n");
	ctx.local(&vi10, Some(Seed::new(0))).await;
	ctx.local(&vi20, Some(Seed::new(0))).await;
	ctx.local(&vi21, Some(Seed::new(0))).await;

	seed_selection(
		&ctx,
		"- https://github.com/o/r/issues/10\n- https://github.com/o/r/milestone/3\n",
		&[(
			"https://github.com/o/r/milestone/3",
			"big_feature",
			false,
			"- https://github.com/o/r/issues/20\n- https://github.com/o/r/issues/21\n",
		)],
		&[],
	);

	// default selection is the top open root node (#10); --down lands on the milestone
	let out = ctx.run(&["--offline", "sprints", "select", "--down"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected milestone: big_feature → o/r#20"), "stdout: {}", out.stdout);

	// selected ops act on the auto-resolved issue
	let out = ctx.run(&["--offline", "sprints", "selected", "current"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("milestone task one"), "stdout: {}", out.stdout);

	// explicit descent pins the resolved issue in the path
	let out = ctx.run(&["--offline", "sprints", "select", "--in"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected: o/r#20"), "stdout: {}", out.stdout);

	// --down now moves among the milestone's issues, not the sprint's
	let out = ctx.run(&["--offline", "sprints", "select", "--down"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected: o/r#21"), "stdout: {}", out.stdout);
	let out = ctx.run(&["--offline", "sprints", "selected", "current"]);
	assert!(out.stdout.contains("milestone task two"), "stdout: {}", out.stdout);

	// --out pops back out to the milestone
	let out = ctx.run(&["--offline", "sprints", "select", "--out"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected milestone: big_feature → o/r#20"), "stdout: {}", out.stdout);

	// back at root level, --down wraps to the sprint issue
	let out = ctx.run(&["--offline", "sprints", "select", "--down"]);
	assert!(out.stdout.contains("Selected: o/r#10"), "stdout: {}", out.stdout);
}

/// A bare `#N` in a milestone body names an issue in the milestone's *own* repo — the terse
/// form needs no `- o/r` category line above it. Escaped `\#` is how the markdown writer stores
/// a line-leading `#`, so that is what the file holds.
#[tokio::test]
async fn test_milestone_bare_ref_resolves_to_own_repo() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi10 = parse_virtual("- [ ] Sprint Issue <!-- @mock_user https://github.com/o/r/issues/10 -->\n\n  # Blockers\n  - sprint task\n");
	let vi20 = parse_virtual("- [ ] Ms Twenty <!-- @mock_user https://github.com/o/r/issues/20 -->\n\n  # Blockers\n  - milestone task one\n");
	let vi21 = parse_virtual("- [ ] Ms TwentyOne <!-- @mock_user https://github.com/o/r/issues/21 -->\n\n  # Blockers\n  - milestone task two\n");
	ctx.local(&vi10, Some(Seed::new(0))).await;
	ctx.local(&vi20, Some(Seed::new(0))).await;
	ctx.local(&vi21, Some(Seed::new(0))).await;

	seed_selection(
		&ctx,
		"- https://github.com/o/r/issues/10\n- https://github.com/o/r/milestone/3\n",
		&[("https://github.com/o/r/milestone/3", "big_feature", false, "- \\#20\n- \\#21\n")],
		&[],
	);

	let out = ctx.run(&["--offline", "sprints", "select", "--down"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected milestone: big_feature → o/r#20"), "stdout: {}", out.stdout);

	let out = ctx.run(&["--offline", "sprints", "select", "--in"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected: o/r#20"), "stdout: {}", out.stdout);

	let out = ctx.run(&["--offline", "sprints", "select", "--down"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected: o/r#21"), "stdout: {}", out.stdout);
}

/// `repo#N` in a milestone body inherits the *milestone's* owner, not `current_user`
/// (here `mock_user`): a milestone in `o/r2` reaches `o/r#20` by naming only `r`.
#[tokio::test]
async fn test_milestone_repo_shorthand_inherits_owner() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi = parse_virtual("- [ ] Sibling Repo <!-- @mock_user https://github.com/o/r/issues/20 -->\n\n  # Blockers\n  - sibling task\n");
	ctx.local(&vi, Some(Seed::new(0))).await;

	seed_selection(
		&ctx,
		"- https://github.com/o/r2/milestone/3\n",
		&[("https://github.com/o/r2/milestone/3", "big_feature", false, "- r#20\n")],
		&["https://github.com/o/r2/milestone/3"],
	);

	let out = ctx.run(&["--offline", "sprints", "select", "--in"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected: o/r#20"), "stdout: {}", out.stdout);
}

/// A bare `#N` inside a milestone expands like any other issue ref when the sprint holding
/// that milestone is edited.
#[tokio::test]
async fn test_milestone_bare_ref_expands_in_sprint_edit() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi = parse_virtual("- [ ] Inner Issue <!-- @mock_user https://github.com/o/r/issues/20 -->\n\tinner body\n");
	ctx.local(&vi, Some(Seed::new(0))).await;

	seed_selection(&ctx, "", &[("https://github.com/o/r/milestone/3", "big_feature", false, "- #20")], &[]);

	let (out, _) = ctx.milestone_edit_with_changes("# Sprint\n\n- https://github.com/o/r/milestone/3\n", |tmp_path| {
		let content = std::fs::read_to_string(tmp_path).unwrap();
		assert!(
			content.contains("<!-- @mock_user https://github.com/o/r/issues/20 -->"),
			"bare `#20` must expand inside the milestone block:\n{content}"
		);
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);
}

/// A directory issue in a sprint: `--in` selects its top open child, then `--down`
/// moves among the children rather than the sprint items.
#[tokio::test]
async fn test_select_descends_into_directory_issue() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let parent = parse_virtual(
		"- [ ] Parent Issue <!-- @mock_user https://github.com/o/r/issues/1 -->\n\
		 \tparent body\n\
		 \n\
		 \t## Sub-issues\n\
		 \t- [ ] Child One <!-- @mock_user https://github.com/o/r/issues/2 -->\n\
		 \t- [ ] Child Two <!-- @mock_user https://github.com/o/r/issues/3 -->\n",
	);
	ctx.local(&parent, Some(Seed::new(0))).await;

	seed_selection(&ctx, "- https://github.com/o/r/issues/1\n", &[], &[]);

	let out = ctx.run(&["--offline", "sprints", "select", "--in"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected: o/r#2"), "stdout: {}", out.stdout);

	let out = ctx.run(&["--offline", "sprints", "select", "--down"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected: o/r#3"), "stdout: {}", out.stdout);

	let out = ctx.run(&["--offline", "sprints", "select", "--out"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected: o/r#1"), "stdout: {}", out.stdout);
}

/// `--prev`/`--next` walk the selection history, not the sibling list: after jumping
/// #10 → #12, `--prev` returns to #10 (skipping #11 between them), `--next` back to #12.
/// A history entry that has since closed is skipped.
#[tokio::test]
async fn test_select_prev_next_walk_history() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	for n in [10, 11, 12, 13] {
		let vi = parse_virtual(&format!("- [ ] Issue {n} <!-- @mock_user https://github.com/o/r/issues/{n} -->\n\n  # Blockers\n  - task {n}\n"));
		ctx.local(&vi, Some(Seed::new(0))).await;
	}
	seed_selection(
		&ctx,
		"- https://github.com/o/r/issues/10\n- https://github.com/o/r/issues/11\n- https://github.com/o/r/issues/12\n- https://github.com/o/r/issues/13\n",
		&[],
		&["https://github.com/o/r/issues/10"],
	);

	let out = ctx.run(&["--offline", "sprints", "select", "-e", "12"]);
	assert!(out.stdout.contains("Selected: o/r#12"), "stdout: {} stderr: {}", out.stdout, out.stderr);

	let out = ctx.run(&["--offline", "sprints", "select", "--prev"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected: o/r#10"), "stdout: {}", out.stdout);

	let out = ctx.run(&["--offline", "sprints", "select", "--next"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected: o/r#12"), "stdout: {}", out.stdout);

	let out = ctx.run(&["--offline", "sprints", "select", "--next"]);
	assert!(!out.status.success(), "history has no later entry, stdout: {}", out.stdout);

	// a fresh selection after going back drops the forward history
	ctx.run(&["--offline", "sprints", "select", "--prev"]);
	let out = ctx.run(&["--offline", "sprints", "select", "-e", "13"]);
	assert!(out.stdout.contains("Selected: o/r#13"), "stdout: {} stderr: {}", out.stdout, out.stderr);
	let out = ctx.run(&["--offline", "sprints", "select", "--next"]);
	assert!(!out.status.success(), "forward history should be dropped, stdout: {}", out.stdout);

	// back history is #10, #13 → #11 now; closing #13 makes --prev skip it
	let out = ctx.run(&["--offline", "sprints", "select", "-e", "11"]);
	assert!(out.stdout.contains("Selected: o/r#11"), "stdout: {} stderr: {}", out.stdout, out.stderr);
	let issue_13 = ctx.xdg.data_dir().join("issues/o/r/13_-_Issue_13.md");
	let content = std::fs::read_to_string(&issue_13).unwrap();
	std::fs::write(&issue_13, content.replacen("- [ ]", "- [x]", 1)).unwrap();
	let out = ctx.run(&["--offline", "sprints", "select", "--prev"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected: o/r#10"), "stdout: {}", out.stdout);
}

/// Offline movement past an uncached milestone skips it with a warning.
#[tokio::test]
async fn test_select_skips_uncached_milestone_with_warning() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi10 = parse_virtual("- [ ] Issue Ten <!-- @mock_user https://github.com/o/r/issues/10 -->\n\n  # Blockers\n  - task ten\n");
	let vi11 = parse_virtual("- [ ] Issue Eleven <!-- @mock_user https://github.com/o/r/issues/11 -->\n\n  # Blockers\n  - task eleven\n");
	ctx.local(&vi10, Some(Seed::new(0))).await;
	ctx.local(&vi11, Some(Seed::new(0))).await;

	seed_selection(
		&ctx,
		"- https://github.com/o/r/issues/10\n- https://github.com/o/r/milestone/9\n- https://github.com/o/r/issues/11\n",
		&[],
		&[],
	);

	let out = ctx.run(&["--offline", "sprints", "select", "--down"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected: o/r#11"), "stdout: {}", out.stdout);
	assert!(out.stderr.contains("skipping milestone"), "stderr: {}", out.stderr);
}

/// Explicit descent into an uncached milestone errors loudly, naming the fix.
#[tokio::test]
async fn test_select_in_onto_uncached_milestone_errors() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi10 = parse_virtual("- [ ] Issue Ten <!-- @mock_user https://github.com/o/r/issues/10 -->\n\n  # Blockers\n  - task ten\n");
	ctx.local(&vi10, Some(Seed::new(0))).await;

	seed_selection(
		&ctx,
		"- https://github.com/o/r/issues/10\n- https://github.com/o/r/milestone/9\n",
		&[],
		&["https://github.com/o/r/milestone/9"],
	);

	let out = ctx.run(&["--offline", "sprints", "select", "--in"]);
	assert!(!out.status.success(), "expected failure, stdout: {}", out.stdout);
	assert!(out.stderr.contains("not stored locally"), "stderr: {}", out.stderr);
}

/// A cached milestone ref expands inline in `sprints edit`; blocker edits on an issue
/// embedded *inside* the milestone block sync to that issue's file; collapse stores only
/// the bare milestone link — inner issues never leak into assignment sync.
#[tokio::test]
async fn test_milestone_edit_expands_milestone_ref_and_syncs_inner_blockers() {
	use crate::common::are_you_sure::read_issue_file;

	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi = parse_virtual("- [ ] Inner Issue <!-- @mock_user https://github.com/o/r/issues/20 -->\n\tinner body\n");
	ctx.local(&vi, Some(Seed::new(0))).await;

	// mock mode never fetches: the milestone cache is seeded directly
	seed_selection(
		&ctx,
		"",
		&[("https://github.com/o/r/milestone/3", "big_feature", false, "- https://github.com/o/r/issues/20")],
		&[],
	);

	let (out, result_milestone) = ctx.milestone_edit_with_changes("# Sprint\n\n- https://github.com/o/r/milestone/3\n", |tmp_path| {
		let content = std::fs::read_to_string(tmp_path).unwrap();
		assert!(content.contains("[big_feature]("), "expanded milestone block missing markdown-link title:\n{content}");
		assert!(
			content.contains("<!-- https://github.com/o/r/milestone/3 -->"),
			"expanded milestone block missing markdown-link title:\n{content}"
		);
		assert!(
			content.contains("<!-- @mock_user https://github.com/o/r/issues/20 -->"),
			"inner issue must be expanded inside the milestone block:\n{content}"
		);
		std::fs::write(tmp_path, content.trim_end().to_string() + "\n\t\t# Blockers\n\t\t- inner step\n").unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);

	// bare milestone link only — inner issues never leak into assignment sync
	assert_eq!(result_milestone, "# Sprint\n\n- https://github.com/o/r/milestone/3");

	ctx.set_issues_dir_override();
	let path =
		tedi_task_operations::local::Local::find_by_number(tedi_task_operations::RepoInfo::new("o", "r"), 20, tedi_task_operations::local::FsReader).expect("issue #20 should still exist");
	insta::assert_snapshot!(read_issue_file(&path), @"
	- [ ] Inner Issue <!-- @mock_user https://github.com/o/r/issues/20 -->
		inner body

		# Blockers
		- inner step
	");
}

/// A component's fold level is its kind's base plus the number of folded components around it.
#[tokio::test]
async fn test_sprint_fold_levels_follow_nesting() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	for (n, title) in [(10, "Grouped Issue"), (11, "Top Issue"), (20, "Inner Issue")] {
		let vi = parse_virtual(&format!("- [ ] {title} <!-- @mock_user https://github.com/o/r/issues/{n} -->\n\t{title} body\n"));
		ctx.local(&vi, Some(Seed::new(0))).await;
	}
	seed_selection(
		&ctx,
		"",
		&[("https://github.com/o/r/milestone/3", "big_feature", false, "- category\n  - https://github.com/o/r/issues/20")],
		&[],
	);

	let buffer = ctx.xdg.inner.root.join("expanded_buffer.md");
	let capture = buffer.clone();
	let sprint = "# Sprint\n\n- https://github.com/o/r/milestone/3\n- category\n  - https://github.com/o/r/issues/10\n- https://github.com/o/r/issues/11\n";
	let (out, _) = ctx.milestone_edit_with_changes(sprint, move |tmp_path| {
		std::fs::copy(tmp_path, &capture).unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);

	let rendered = std::fs::read_to_string(&buffer).unwrap();
	let milestone_path = rendered.split_once("](").unwrap().1.split_once(')').unwrap().0.to_string();
	insta::assert_snapshot!(rendered.replace(&milestone_path, "<milestone_path>"), @"
	# Sprint

	- [ ] [big_feature](<milestone_path>) <!-- https://github.com/o/r/milestone/3 --> <!--{{{1-->
		- category <!--{{{2-->
			- [ ] Inner Issue <!-- @mock_user https://github.com/o/r/issues/20 --> <!--{{{5-->
				Inner Issue body
				<!--}}}3-->
			<!--}}}2-->
		<!--}}}1-->

	- category <!--{{{1-->
		- [ ] Grouped Issue <!-- @mock_user https://github.com/o/r/issues/10 --> <!--{{{4-->
			Grouped Issue body
			<!--}}}2-->
		<!--}}}1-->

	- [ ] Top Issue <!-- @mock_user https://github.com/o/r/issues/11 --> <!--{{{3-->
		Top Issue body
		<!--}}}1-->
	");
}

/// One issue rendered twice in the same buffer (held by the sprint *and* by an inlined milestone):
/// editing either copy commits, and the next open pulls both copies to the new state.
#[tokio::test]
async fn test_issue_rendered_twice_syncs_from_either_copy() {
	use crate::common::are_you_sure::read_issue_file;

	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi = parse_virtual("- [ ] Shared Issue <!-- @mock_user https://github.com/o/r/issues/20 -->\n\tshared body\n");
	ctx.local(&vi, Some(Seed::new(0))).await;

	seed_selection(
		&ctx,
		"",
		&[("https://github.com/o/r/milestone/3", "big_feature", false, "- https://github.com/o/r/issues/20")],
		&[],
	);

	let sprint = "# Sprint\n\n- https://github.com/o/r/issues/20\n- https://github.com/o/r/milestone/3\n";

	// 1. both copies are expanded; a blocker typed under the sprint's own copy commits.
	let (out, sprint) = ctx.milestone_edit_with_changes(sprint, |tmp_path| {
		let content = std::fs::read_to_string(tmp_path).unwrap();
		assert_eq!(
			content.matches("<!-- @mock_user https://github.com/o/r/issues/20 -->").count(),
			2,
			"#20 is expanded both at the sprint's level and inside the milestone:\n{content}"
		);
		std::fs::write(tmp_path, content.replacen("\tshared body\n", "\tshared body\n\n\t# Blockers\n\t- top-level step\n", 1)).unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);

	// 2. reopening pulls both copies to the new state; a blocker typed under the milestone's copy commits too.
	let (out, sprint) = ctx.milestone_edit_with_changes(&sprint, |tmp_path| {
		let content = std::fs::read_to_string(tmp_path).unwrap();
		assert_eq!(content.matches("- top-level step").count(), 2, "both copies must show the committed blocker:\n{content}");
		std::fs::write(tmp_path, content.trim_end().to_string() + "\n\t\t- nested step\n").unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);

	// 3. the edit made in the milestone's copy is likewise visible in both.
	let (out, _) = ctx.milestone_edit_with_changes(&sprint, |tmp_path| {
		let content = std::fs::read_to_string(tmp_path).unwrap();
		assert_eq!(
			content.matches("- nested step").count(),
			2,
			"both copies must show the blocker typed in the milestone's copy:\n{content}"
		);
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);

	ctx.set_issues_dir_override();
	let path =
		tedi_task_operations::local::Local::find_by_number(tedi_task_operations::RepoInfo::new("o", "r"), 20, tedi_task_operations::local::FsReader).expect("issue #20 should still exist");
	insta::assert_snapshot!(read_issue_file(&path), @"
	- [ ] Shared Issue <!-- @mock_user https://github.com/o/r/issues/20 -->
		shared body

		# Blockers
		- top-level step
		- nested step
	");
}

/// Regression for #41…#46, updated for the milestone-hosts-only-real-issues rule: a task typed
/// *inside* an inlined milestone is created upstream as a real Github issue (never a virtual),
/// its link written back into that milestone's durable local file, so re-editing sees it linked
/// (not homeless) and never spawns a duplicate.
#[tokio::test]
async fn test_inlined_milestone_task_creates_real_issue_and_does_not_rematerialize() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	// milestone/3 starts empty; the sprint inlines it and holds a fresh task under it.
	ctx.remote_milestone("o/r", 3, "big_feature", "", &[]);
	seed_sprint_milestone(&ctx, "# Sprint\n\n- https://github.com/o/r/milestone/3", "2099-01-01T00:00:00Z", "2099-01-01T00:00:00Z");

	let edit = Box::new(|tmp_path: &Path| {
		std::fs::write(
			tmp_path,
			"# Sprint\n\n- [ ] big_feature <!-- https://github.com/o/r/milestone/3 -->\n  - [ ] hit 500 connections\n",
		)
		.unwrap();
	}) as EditFn;
	let out = ctx.milestone_client_edit(&["--mock", "sprints", "edit", "1d"], None, Some(edit));
	assert!(out.status.success(), "stderr: {}", out.stderr);

	ctx.set_issues_dir_override();

	// the task became a real issue in the milestone's repo (o/r#1) — not a local virtual
	assert!(
		tedi_task_operations::local::Local::find_by_number(tedi_task_operations::RepoInfo::new("o", "r"), 1, tedi_task_operations::local::FsReader).is_some(),
		"the milestone task should have been created upstream as o/r#1"
	);
	assert!(!ctx.xdg.data_exists("issues/virtual"), "a milestone task must never spawn a virtual project");
	// no duplicate: #2 does NOT exist — no re-materialization
	assert!(
		tedi_task_operations::local::Local::find_by_number(tedi_task_operations::RepoInfo::new("o", "r"), 2, tedi_task_operations::local::FsReader).is_none(),
		"no duplicate issue should be created"
	);

	// the crux: the milestone's durable local file now hosts the real link, so the task
	// is linked (not homeless) on the next expansion.
	let ms_file = tedi_task_operations::local::Local::milestone_file_path(tedi_task_operations::RepoInfo::new("o", "r"), 3, "big_feature");
	let ms_content = std::fs::read_to_string(&ms_file).expect("milestone file must exist");
	assert!(
		ms_content.contains("https://github.com/o/r/issues/1"),
		"milestone body must persist the created task's link, got:\n{ms_content}"
	);
}

/// A link typed into the sprint to an issue that exists only upstream is fetched on save, so selection can land on it.
#[tokio::test]
async fn test_saved_link_to_remote_only_issue_is_fetched() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");
	ctx.remote(
		&parse_virtual("- [ ] Remote only <!-- @mock_user https://github.com/o/r/issues/19 -->\n  body\n"),
		Some(Seed::new(100)),
	);
	seed_sprint(&ctx, ISSUE_10, ISSUE_10, -100, "2099-01-01T00:00:00Z").await;

	let out = ctx.milestone_client_edit(
		&["--mock", "--sync-on-exit", "sprints", "edit", "1d"],
		None,
		Some(Box::new(|tmp: &Path| {
			let c = std::fs::read_to_string(tmp).unwrap();
			std::fs::write(tmp, format!("{c}- [ ] https://github.com/o/r/issues/19\n")).unwrap();
		}) as EditFn),
	);
	assert!(out.status.success(), "stderr: {}", out.stderr);

	assert!(
		tedi_task_operations::local::Local::find_by_number(tedi_task_operations::RepoInfo::new("o", "r"), 19, tedi_task_operations::local::FsReader).is_some(),
		"linked issue must be stored locally after save"
	);
}

/// Urgent is local-only: milestone refs are rejected and nothing is saved.
#[tokio::test]
async fn test_urgent_edit_rejects_milestone_refs() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let out = ctx.urgent_edit(|tmp_path| {
		std::fs::write(tmp_path, "- https://github.com/o/r/milestone/3\n").unwrap();
	});
	assert!(!out.status.success(), "expected failure, stdout: {}", out.stdout);
	assert!(out.stderr.contains("cannot contain milestone refs"), "stderr: {}", out.stderr);
	assert!(!ctx.xdg.data_exists("issues/urgent.md"), "rejected edit must not be saved");
}

/// Dropping an issue link from a sprint body must stick. The hosted set is merged as a union,
/// so a link still held by consensus/remote was re-appended into the very body that just dropped
/// it — the deleted item silently came back on the next open.
#[tokio::test]
async fn test_milestone_edit_deletion_is_not_resurrected() {
	use tedi_task_operations::{RepoInfo, local::Local};

	let ctx = TestContext::build_with_preexisting_state_unsafe("");
	ctx.set_issues_dir_override();
	ctx.xdg.write_config("config.toml", "github_token = \"test_token\"\n\n[milestones]\nurl = \"o/r\"\n");

	let repo = RepoInfo::new("o", "r");
	let (title, number) = ("1d", 7u64);
	let original_body = "- https://github.com/o/r/issues/10\n- https://github.com/o/r/issues/11";

	std::fs::write(
		&ctx.mock_state_path,
		serde_json::json!({
			"milestones": [{
				"owner": "o", "repo": "r", "number": number, "title": title, "state": "open",
				"description": original_body,
				"due_on": "2099-01-01T00:00:00Z",
				"updated_at": "2001-09-11T12:00:00Z",
			}]
		})
		.to_string(),
	)
	.unwrap();

	let ms_file = Local::milestone_file_path(repo, number, title);
	std::fs::create_dir_all(ms_file.parent().unwrap()).unwrap();
	std::fs::write(&ms_file, format!("{original_body}\n")).unwrap();
	std::fs::write(
		Local::milestone_project_dir(repo).join(".meta.json"),
		serde_json::json!({
			"milestones": { number.to_string(): {
				"title": title, "state": "Open",
				"due_on": "2099-01-01T00:00:00Z",
				"timestamps": { "description": "2001-09-11T12:00:00Z" }
			}}
		})
		.to_string(),
	)
	.unwrap();
	let issues_dir = ctx.xdg.data_dir().join("issues");
	Command::new("git").arg("-C").arg(&issues_dir).args(["add", "-A"]).output().unwrap();
	Command::new("git")
		.arg("-C")
		.arg(&issues_dir)
		.args(["commit", "-m", "seed milestone consensus"])
		.output()
		.unwrap();

	let out = ctx.milestone_client_edit(
		&["--mock", "sprints", "edit", "1d"],
		None,
		Some(Box::new(|tmp: &Path| {
			let c = std::fs::read_to_string(tmp).unwrap();
			let kept: Vec<&str> = c.lines().filter(|l| !l.contains("issues/11")).collect();
			std::fs::write(tmp, kept.join("\n") + "\n").unwrap();
		}) as EditFn),
	);
	assert!(out.status.success(), "stderr: {}", out.stderr);

	let local_after = std::fs::read_to_string(&ms_file).unwrap();
	assert!(local_after.contains("issues/10"), "the untouched link must survive: {local_after}");
	assert!(!local_after.contains("issues/11"), "the deleted link came back: {local_after}");
}

/// A GitHub outage during a top-level milestone-body edit must NOT throw the edit away: it degrades
/// to a local save (LocalFs diverges from Consensus, no `rejected-changes.md`), and the next online
/// `tme <tf>` reflushes it via the pre-open sync (LocalFs == Consensus). Drives through the mock
/// client so the real deferral path runs; the 503 toggle fails
/// `get_milestone`, so the outage surfaces at the sync boundary inside `modify_and_sync_milestone`.
#[tokio::test]
async fn test_milestone_body_edit_defers_on_outage_then_reflushes() {
	use tedi_task_operations::{RepoInfo, local::Local};

	let ctx = TestContext::build_with_preexisting_state_unsafe("");
	ctx.set_issues_dir_override();

	ctx.xdg.write_config("config.toml", "github_token = \"test_token\"\n\n[milestones]\nurl = \"o/r\"\n");

	let repo = RepoInfo::new("o", "r");
	let (title, number) = ("2w", 3u64);
	let original_body = "# Sprint 2w\n\nship the thing";

	// Seed the mock *remote* milestone (served by list_milestones / get_milestone).
	std::fs::write(
		&ctx.mock_state_path,
		serde_json::json!({
			"milestones": [{
				"owner": "o", "repo": "r", "number": number, "title": title, "state": "open",
				"description": original_body,
				"due_on": "2099-01-01T00:00:00Z",
				"updated_at": "2001-09-11T12:00:00Z",
			}]
		})
		.to_string(),
	)
	.unwrap();

	// Seed the LOCAL milestone file + meta, then commit as consensus (git HEAD) — local == consensus.
	let ms_file = Local::milestone_file_path(repo, number, title);
	std::fs::create_dir_all(ms_file.parent().unwrap()).unwrap();
	std::fs::write(&ms_file, format!("{original_body}\n")).unwrap();
	let meta_path = Local::milestone_project_dir(repo).join(".meta.json");
	std::fs::write(
		&meta_path,
		serde_json::json!({
			"milestones": { "3": {
				"title": title, "state": "Open",
				"due_on": "2099-01-01T00:00:00Z",
				"timestamps": { "description": "2001-09-11T12:00:00Z" }
			}}
		})
		.to_string(),
	)
	.unwrap();
	let issues_dir = ctx.xdg.data_dir().join("issues");
	Command::new("git").arg("-C").arg(&issues_dir).args(["add", "-A"]).output().unwrap();
	Command::new("git")
		.arg("-C")
		.arg(&issues_dir)
		.args(["commit", "-m", "seed milestone consensus"])
		.output()
		.unwrap();

	let rel = ms_file.strip_prefix(&issues_dir).unwrap().to_string_lossy().into_owned();
	let head_body = || {
		let out = Command::new("git").arg("-C").arg(&issues_dir).args(["show", &format!("HEAD:{rel}")]).output().unwrap();
		String::from_utf8_lossy(&out.stdout).into_owned()
	};

	// ---- Run 1: GitHub down (503 on get_milestone) — edit the body prose. ----
	let out1 = ctx.milestone_client_edit(
		&["--mock", "sprints", "edit", "2w"],
		Some("503"),
		Some(Box::new(|tmp: &Path| {
			let c = std::fs::read_to_string(tmp).unwrap();
			std::fs::write(tmp, c.replace("ship the thing", "ship the thing NOW")).unwrap();
		}) as EditFn),
	);
	assert!(out1.status.success(), "run1 should exit Ok (deferred). stderr: {}", out1.stderr);
	assert!(!out1.stderr.contains("rejected-changes.md"), "run1 must NOT dump rejected changes. stderr: {}", out1.stderr);

	let local_after_1 = std::fs::read_to_string(&ms_file).unwrap();
	assert!(local_after_1.contains("ship the thing NOW"), "run1 local must hold the edit: {local_after_1}");
	assert!(!head_body().contains("NOW"), "run1 consensus must NOT hold the edit (diverged): {}", head_body());

	// ---- Run 2: GitHub back — no editor change; pre-open sync reflushes the deferral. ----
	let out2 = ctx.milestone_client_edit(&["--mock", "sprints", "edit", "2w"], None, None);
	assert!(out2.status.success(), "run2 should exit Ok. stderr: {}", out2.stderr);

	let local_after_2 = std::fs::read_to_string(&ms_file).unwrap();
	let head_after_2 = head_body();
	assert!(local_after_2.contains("ship the thing NOW"), "run2 local retains edit: {local_after_2}");
	assert!(head_after_2.contains("ship the thing NOW"), "run2 reflushed edit to consensus: {head_after_2}");
	assert_eq!(local_after_2.trim(), head_after_2.trim(), "run2: LocalFs == Consensus (converged)");
}

/// The edit buffer is what the user reasons against, so it has to be built from current GitHub
/// state. Rendered from the local cache alone, every edit rides on top of a stale body and folds
/// back as a deletion of everything the remote gained since — a guaranteed conflict.
#[tokio::test]
async fn test_sprint_edit_buffer_is_pulled_before_the_editor() {
	use tedi_task_operations::{RepoInfo, local::Local};

	let ctx = TestContext::build_with_preexisting_state_unsafe("");
	ctx.set_issues_dir_override();
	ctx.xdg.write_config("config.toml", "github_token = \"test_token\"\n\n[milestones]\nurl = \"o/r\"\n");

	let repo = RepoInfo::new("o", "r");

	// Issue 10 — local and consensus agree on a body GitHub has since moved past.
	let stale = parse_virtual("- [ ] Titre application <!-- @mock_user https://github.com/o/r/issues/10 -->\n  stale body\n");
	ctx.remote(&stale, Some(Seed::new(100)));
	ctx.set_remote_body(repo, 10, "body github gained since");
	ctx.consensus(&stale, Some(Seed::new(0))).await;

	// Issue 11 — held only by the remote milestone, so it exists nowhere locally yet.
	ctx.remote(
		&parse_virtual("- [ ] Late arrival <!-- @mock_user https://github.com/o/r/issues/11 -->\n  arrived after the cache\n"),
		Some(Seed::new(100)),
	);

	// Milestone 1d — same shape one level up: the local body predates the link to issue 11.
	let (title, number) = ("1d", 7u64);
	let local_body = "- https://github.com/o/r/issues/10";
	let remote_body = "- https://github.com/o/r/issues/10\n- https://github.com/o/r/issues/11";

	let mut mock_state: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&ctx.mock_state_path).unwrap()).unwrap();
	mock_state["milestones"] = serde_json::json!([{
		"owner": "o", "repo": "r", "number": number, "title": title, "state": "open",
		"description": remote_body,
		"due_on": "2099-01-01T00:00:00Z",
		"updated_at": "2020-01-01T00:00:00Z",
	}]);
	std::fs::write(&ctx.mock_state_path, mock_state.to_string()).unwrap();

	let ms_file = Local::milestone_file_path(repo, number, title);
	std::fs::create_dir_all(ms_file.parent().unwrap()).unwrap();
	std::fs::write(&ms_file, format!("{local_body}\n")).unwrap();
	std::fs::write(
		Local::milestone_project_dir(repo).join(".meta.json"),
		serde_json::json!({
			"milestones": { number.to_string(): {
				"title": title, "state": "Open",
				"due_on": "2099-01-01T00:00:00Z",
				"timestamps": { "description": "2001-09-11T12:00:00Z" }
			}}
		})
		.to_string(),
	)
	.unwrap();
	let issues_dir = ctx.xdg.data_dir().join("issues");
	Command::new("git").arg("-C").arg(&issues_dir).args(["add", "-A"]).output().unwrap();
	Command::new("git").arg("-C").arg(&issues_dir).args(["commit", "-m", "seed consensus"]).output().unwrap();

	let seen = ctx.xdg.inner.root.join("buffer_seen.md");
	let seen_by_editor = seen.clone();
	let out = ctx.milestone_client_edit(
		&["--mock", "sprints", "edit", "1d"],
		None,
		Some(Box::new(move |tmp: &Path| {
			std::fs::copy(tmp, &seen_by_editor).unwrap();
		}) as EditFn),
	);
	assert!(out.status.success(), "stderr: {}", out.stderr);

	let buffer = std::fs::read_to_string(&seen).unwrap();
	assert!(buffer.contains("body github gained since"), "buffer must hold the current issue body: {buffer}");
	assert!(!buffer.contains("stale body"), "buffer must not hold the superseded issue body: {buffer}");
	assert!(buffer.contains("Late arrival"), "buffer must hold the link the milestone gained: {buffer}");
}

/// A sprint listing a sub-issue alongside its parent pulls the pair as one tree: syncing the child
/// on its own leaves the parent's copy of it behind consensus, which then reads as a local revert.
#[tokio::test]
async fn test_sprint_listing_parent_and_child_pulls_both() {
	use tedi_task_operations::RepoInfo;

	let ctx = TestContext::build_with_preexisting_state_unsafe("");
	ctx.set_issues_dir_override();
	ctx.xdg.write_config("config.toml", "github_token = \"test_token\"\n\n[milestones]\nurl = \"o/r\"\n");
	let repo = RepoInfo::new("o", "r");

	let tree = parse_virtual(
		"- [ ] Parent Issue <!-- @mock_user https://github.com/o/r/issues/20 -->\n\
		 \tparent body\n\
		 \n\
		 \t- [ ] Child Issue <!-- @mock_user https://github.com/o/r/issues/21 -->\n\
		 \t\tstale child body\n",
	);
	ctx.remote(&tree, Some(Seed::new(100)));
	ctx.set_remote_body(repo, 21, "child body github gained since");
	ctx.consensus(&tree, Some(Seed::new(0))).await;

	let (title, number) = ("1d", 7u64);
	let mut mock_state: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&ctx.mock_state_path).unwrap()).unwrap();
	mock_state["milestones"] = serde_json::json!([{
		"owner": "o", "repo": "r", "number": number, "title": title, "state": "open",
		"description": "- https://github.com/o/r/issues/21\n- https://github.com/o/r/issues/20",
		"due_on": "2099-01-01T00:00:00Z",
		"updated_at": "2020-01-01T00:00:00Z",
	}]);
	std::fs::write(&ctx.mock_state_path, mock_state.to_string()).unwrap();

	let seen = ctx.xdg.inner.root.join("buffer_seen.md");
	let seen_by_editor = seen.clone();
	let out = ctx.milestone_client_edit(
		&["--mock", "sprints", "edit", "1d"],
		None,
		Some(Box::new(move |tmp: &Path| {
			std::fs::copy(tmp, &seen_by_editor).unwrap();
		}) as EditFn),
	);
	assert!(out.status.success(), "stderr: {}", out.stderr);

	let buffer = std::fs::read_to_string(&seen).unwrap();
	assert!(buffer.contains("child body github gained since"), "buffer must hold the child's current body: {buffer}");
	assert!(!buffer.contains("stale child body"), "buffer must not hold the superseded child body: {buffer}");
	assert!(buffer.contains("parent body"), "{buffer}");
}

/// The stored selection path of the "1d" sprint.
fn stored_path(ctx: &TestContext) -> serde_json::Value {
	let cache = std::fs::read_to_string(ctx.xdg.cache_dir().join("sprints_selection.json")).unwrap();
	serde_json::from_str::<serde_json::Value>(&cache).unwrap()["paths"]["1d"].clone()
}

/// An issue with no local file is unknown, not closed: selecting it fails, and the
/// selection stays where it was.
#[tokio::test]
async fn test_select_onto_unfetched_issue_errors() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi10 = parse_virtual("- [ ] Issue Ten <!-- @mock_user https://github.com/o/r/issues/10 -->\n\n  # Blockers\n  - task ten\n");
	ctx.local(&vi10, Some(Seed::new(0))).await;

	seed_selection(
		&ctx,
		"- https://github.com/o/r/issues/10\n- https://github.com/o/r/issues/7\n",
		&[],
		&["https://github.com/o/r/issues/10"],
	);

	let out = ctx.run(&["--offline", "sprints", "select", "r#7"]);
	assert!(!out.status.success(), "expected failure, stdout: {}", out.stdout);
	assert_eq!(stored_path(&ctx), serde_json::json!(["https://github.com/o/r/issues/10"]));
}

/// A stored selection pointing at an issue with no local file is not treated as closed:
/// reading it fails, naming the issue, and the stored selection survives.
#[tokio::test]
async fn test_selected_on_unfetched_issue_errors() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi10 = parse_virtual("- [ ] Issue Ten <!-- @mock_user https://github.com/o/r/issues/10 -->\n\n  # Blockers\n  - task ten\n");
	ctx.local(&vi10, Some(Seed::new(0))).await;

	seed_selection(
		&ctx,
		"- https://github.com/o/r/issues/10\n- https://github.com/o/r/issues/7\n",
		&[],
		&["https://github.com/o/r/issues/7"],
	);

	let out = ctx.run(&["--offline", "sprints", "selected", "current"]);
	assert!(!out.status.success(), "expected failure, stdout: {}", out.stdout);
	assert!(out.stderr.contains("o/r#7"), "stderr: {}", out.stderr);
	assert_eq!(stored_path(&ctx), serde_json::json!(["https://github.com/o/r/issues/7"]));
}

/// A milestone whose issues aren't stored locally doesn't resolve to "nothing selected":
/// it fails naming the issue that needs fetching.
#[tokio::test]
async fn test_selected_on_milestone_with_unfetched_issue_errors() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");

	let vi10 = parse_virtual("- [ ] Issue Ten <!-- @mock_user https://github.com/o/r/issues/10 -->\n\n  # Blockers\n  - task ten\n");
	ctx.local(&vi10, Some(Seed::new(0))).await;

	seed_selection(
		&ctx,
		"- https://github.com/o/r/milestone/2\n- https://github.com/o/r/issues/10\n",
		&[("https://github.com/o/r/milestone/2", "profitability", false, "- \\#4\n")],
		&[],
	);

	let out = ctx.run(&["--offline", "sprints", "selected", "current"]);
	assert!(!out.status.success(), "expected failure, stdout: {}", out.stdout);
	assert!(out.stderr.contains("o/r#4"), "stderr: {}", out.stderr);
}

/// Github lists every issue carrying the milestone field, closed-as-duplicate ones included. Those
/// aren't tracked, so folding them into the body re-lists a dead link on every sync.
#[tokio::test]
async fn test_milestone_does_not_fold_in_assigned_duplicates() {
	use tedi_task_operations::{RepoInfo, local::Local};

	let ctx = TestContext::build_with_preexisting_state_unsafe("");
	ctx.set_issues_dir_override();
	ctx.xdg.write_config("config.toml", "github_token = \"test_token\"\n\n[milestones]\nurl = \"o/r\"\n");

	let repo = RepoInfo::new("o", "r");
	let (title, number) = ("1d", 7u64);
	let body = "- https://github.com/o/r/issues/11";

	std::fs::write(
		&ctx.mock_state_path,
		serde_json::json!({
			"milestones": [{
				"owner": "o", "repo": "r", "number": number, "title": title, "state": "open",
				"description": body,
				"due_on": "2099-01-01T00:00:00Z",
				"updated_at": "2001-09-11T12:00:00Z",
			}],
			"issues": [
				{ "owner": "o", "repo": "r", "number": 10, "title": "dup", "state": "closed", "state_reason": "duplicate", "milestone": number },
				{ "owner": "o", "repo": "r", "number": 11, "title": "orig", "state": "open", "milestone": number },
			],
		})
		.to_string(),
	)
	.unwrap();

	let out = ctx.milestone_client_edit(&["--mock", "sprints", "edit", "1d"], None, None);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(!out.stderr.contains("duplicate"), "the duplicate was reached through the milestone: {}", out.stderr);

	let local_after = std::fs::read_to_string(Local::milestone_file_path(repo, number, title)).unwrap();
	assert!(local_after.contains("issues/11"), "{local_after}");
	assert!(!local_after.contains("issues/10"), "the duplicate was folded into the body: {local_after}");
}

// ─── Remote edits racing the editor session; `--sync-on-exit` ─────────────────

/// Sprint `1d` (milestone #7) holding issue #10. This machine's last view is committed as consensus:
/// #10 as `consensus_issue`, the milestone due `local_due_on`. GitHub holds `remote_issue` for #10 and
/// the milestone due in 2099.
async fn seed_sprint(ctx: &TestContext, consensus_issue: &str, remote_issue: &str, remote_seed: i8, local_due_on: &str) {
	ctx.remote(&parse_virtual(remote_issue), Some(Seed::new(remote_seed.into())));
	ctx.consensus(&parse_virtual(consensus_issue), Some(Seed::new(-100))).await;
	seed_sprint_milestone(ctx, "- https://github.com/o/r/issues/10", "2099-01-01T00:00:00Z", local_due_on);
}

/// Sprint `1d` (milestone #7) holding `body`, committed as consensus together with the issues seeded before it.
fn seed_sprint_milestone(ctx: &TestContext, body: &str, remote_due_on: &str, local_due_on: &str) {
	use tedi_task_operations::{RepoInfo, local::Local};

	ctx.set_issues_dir_override();
	ctx.xdg.write_config("config.toml", "github_token = \"test_token\"\n\n[milestones]\nurl = \"o/r\"\n");
	std::fs::create_dir_all(ctx.xdg.cache_dir()).unwrap();
	std::fs::write(ctx.xdg.cache_dir().join("authenticated_user.txt"), crate::common::USER).unwrap();

	let (repo, title, number) = (RepoInfo::new("o", "r"), "1d", 7u64);
	let mut mock_state: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&ctx.mock_state_path).unwrap()).unwrap();
	if !mock_state["milestones"].is_array() {
		mock_state["milestones"] = serde_json::json!([]);
	}
	mock_state["milestones"].as_array_mut().unwrap().push(serde_json::json!({
		"owner": "o", "repo": "r", "number": number, "title": title, "state": "open",
		"description": body,
		"due_on": remote_due_on,
		"updated_at": "2020-01-01T00:00:00Z",
	}));
	std::fs::write(&ctx.mock_state_path, mock_state.to_string()).unwrap();

	let ms_file = Local::milestone_file_path(repo, number, title);
	std::fs::create_dir_all(ms_file.parent().unwrap()).unwrap();
	std::fs::write(&ms_file, format!("{body}\n")).unwrap();
	std::fs::write(
		Local::milestone_project_dir(repo).join(".meta.json"),
		serde_json::json!({
			"milestones": { number.to_string(): {
				"title": title, "state": "Open",
				"due_on": local_due_on,
				"timestamps": { "description": "2001-09-11T12:00:00Z" }
			}}
		})
		.to_string(),
	)
	.unwrap();
	let issues_dir = ctx.xdg.data_dir().join("issues");
	Command::new("git").arg("-C").arg(&issues_dir).args(["add", "-A"]).output().unwrap();
	Command::new("git").arg("-C").arg(&issues_dir).args(["commit", "-m", "seed consensus"]).output().unwrap();
}

fn local_issue(number: u64) -> String {
	use tedi_task_operations::{
		RepoInfo,
		local::{FsReader, Local},
	};
	std::fs::read_to_string(Local::find_by_number(RepoInfo::new("o", "r"), number, FsReader).expect("stored locally")).unwrap()
}

/// An issue folded back from the buffer is folded back from what the user saw. GitHub gaining a body
/// on it while the editor was open must not be reverted by the user retitling it.
#[tokio::test]
async fn test_sprint_edit_keeps_remote_change_made_during_session() {
	let ctx = TestContext::build();
	seed_sprint(&ctx, ISSUE_10, ISSUE_10, -100, "2099-01-01T00:00:00Z").await;

	let remote_edit = ctx.remote_issue_edit(10, |issue| {
		issue["body"] = issue["body"].as_str().unwrap().replace("issue body", "body github gained mid-session").into();
		issue["description_timestamp"] = "2010-01-01T00:00:00Z".into();
	});
	let out = ctx.milestone_client_edit(
		&["--mock", "sprints", "edit", "1d"],
		None,
		Some(Box::new(move |tmp: &Path| {
			remote_edit();
			let c = std::fs::read_to_string(tmp).unwrap();
			std::fs::write(tmp, c.replace("Titre application", "Retitled locally")).unwrap();
		}) as EditFn),
	);
	assert!(out.status.success(), "stderr: {}", out.stderr);

	let local = local_issue(10);
	assert!(local.contains("Retitled locally"), "{local}");
	assert!(local.contains("body github gained mid-session"), "the remote's edit was reverted: {local}");
}

/// Edited blind, a field GitHub also changed since this machine last saw it is a conflict — never a
/// timestamp race the local edit wins by being later.
#[tokio::test]
async fn test_sync_on_exit_concurrent_description_edit_conflicts() {
	let ctx = TestContext::build();
	seed_sprint(&ctx, ISSUE_10, &ISSUE_10.replace("issue body", "body github gained"), 100, "2099-01-01T00:00:00Z").await;

	let out = ctx.milestone_client_edit(
		&["--mock", "--sync-on-exit", "sprints", "edit", "1d"],
		None,
		Some(Box::new(|tmp: &Path| {
			let c = std::fs::read_to_string(tmp).unwrap();
			std::fs::write(tmp, c.replace("first step", "first step, reworded")).unwrap();
		}) as EditFn),
	);
	assert!(
		out.stderr.contains("issues/10 was not saved"),
		"a concurrent edit must not resolve silently. stderr: {}",
		out.stderr
	);
	assert!(
		!ctx.github_calls().iter().any(|c| c.starts_with("update_issue_body(o, r, 10")),
		"the remote body was overwritten: {:?}",
		ctx.github_calls()
	);
	let conflict = std::fs::read_to_string(ctx.conflict_file(("o", "r").into(), 10)).unwrap();
	assert!(conflict.contains("<<<<<<<"), "{conflict}");
}

/// Edits to different fields of one issue — the remote's title, the user's body — both land.
#[tokio::test]
async fn test_sync_on_exit_disjoint_edits_both_kept() {
	let ctx = TestContext::build();
	seed_sprint(&ctx, ISSUE_10, &ISSUE_10.replace("Titre application", "Title github gave it"), 100, "2099-01-01T00:00:00Z").await;

	let out = ctx.milestone_client_edit(
		&["--mock", "--sync-on-exit", "sprints", "edit", "1d"],
		None,
		Some(Box::new(|tmp: &Path| {
			let c = std::fs::read_to_string(tmp).unwrap();
			std::fs::write(tmp, c.replace("issue body", "body typed locally")).unwrap();
		}) as EditFn),
	);
	assert!(out.status.success(), "stderr: {}", out.stderr);

	let local = local_issue(10);
	assert!(local.contains("Title github gave it"), "{local}");
	assert!(local.contains("body typed locally"), "{local}");
}

/// GitHub already closed the sub-issues, but the editor opened on local state, where they are open.
/// Closing only the parent there closes it over open children: refused, and the tree pulled, so the
/// next open shows them closed.
#[tokio::test]
async fn test_sync_on_exit_closing_parent_of_remotely_closed_children() {
	const PARENT_10: &str = "- [ ] Parent <!-- @mock_user https://github.com/o/r/issues/10 -->\n  parent body\n\n  - [ ] Child one <!--sub @mock_user https://github.com/o/r/issues/11 -->\n\n    one body\n\n  - [ ] Child two <!--sub @mock_user https://github.com/o/r/issues/12 -->\n\n    two body\n";
	let ctx = TestContext::build();
	seed_sprint(&ctx, PARENT_10, &PARENT_10.replace("- [ ] Child", "- [x] Child"), 100, "2099-01-01T00:00:00Z").await;

	let out = ctx.milestone_client_edit(
		&["--mock", "--sync-on-exit", "sprints", "edit", "1d"],
		None,
		Some(Box::new(|tmp: &Path| {
			let c = std::fs::read_to_string(tmp).unwrap();
			assert!(c.contains("- [ ] Parent"), "{c}");
			std::fs::write(tmp, c.replace("- [ ] Parent", "- [x] Parent")).unwrap();
		}) as EditFn),
	);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stderr.contains("issues/10 was not saved"), "stderr: {}", out.stderr);
	assert!(out.stderr.contains("rejected-changes.md"), "stderr: {}", out.stderr);
	assert!(local_issue(10).contains("- [ ] Parent"), "{}", local_issue(10));
	assert!(
		local_issue(10).contains("- [x] [Child one]"),
		"{}\nstdout: {}\nstderr: {}",
		local_issue(10),
		out.stdout,
		out.stderr
	);
	assert!(!ctx.github_calls().iter().any(|c| c.starts_with("update_issue_state(")), "{:?}", ctx.github_calls());
}

/// Parent and child expanded as blocks of their own: each closed on its own title line, while the
/// child's link line inside the parent block is left as rendered. Together they close the subtree.
#[tokio::test]
async fn test_sprint_closing_parent_and_child_across_blocks() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");
	ctx.local(&parse_virtual(PARENT_WITH_CHILD), Some(Seed::new(0))).await;

	let (out, _) = ctx.milestone_edit_with_changes("- o/r#10\n- o/r#11", |tmp| {
		let c = std::fs::read_to_string(tmp).unwrap();
		assert!(c.contains("- [ ] [Child]"), "{c}");
		std::fs::write(tmp, c.replace("- [ ] Parent <!--", "- [x] Parent <!--").replace("- [ ] Child <!--", "- [x] Child <!--")).unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(local_issue(10).contains("- [x] Parent"), "{}", local_issue(10));
	assert!(local_issue(11).contains("- [x] Child"), "{}", local_issue(11));
}

/// Closing the parent block alone leaves its child open: that edit is refused, while the unrelated
/// edit made to the child's block lands.
#[tokio::test]
async fn test_sprint_closing_parent_over_open_child_commits_the_rest() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");
	ctx.local(&parse_virtual(PARENT_WITH_CHILD), Some(Seed::new(0))).await;

	let (out, _) = ctx.milestone_edit_with_changes("- o/r#10\n- o/r#11", |tmp| {
		let c = std::fs::read_to_string(tmp).unwrap();
		std::fs::write(tmp, c.replace("- [ ] Parent <!--", "- [x] Parent <!--").replace("child body", "child body, edited")).unwrap();
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stderr.contains("issues/10 was not saved"), "stderr: {}", out.stderr);
	assert!(out.stderr.contains("rejected-changes.md"), "stderr: {}", out.stderr);
	assert!(local_issue(10).contains("- [ ] Parent"), "{}", local_issue(10));
	assert!(local_issue(11).contains("child body, edited"), "{}", local_issue(11));
}

/// `--sync-on-exit` reaches GitHub only after the editor: an issue left untouched there is pulled then too.
#[tokio::test]
async fn test_sync_on_exit_pulls_untouched_issues() {
	let ctx = TestContext::build();
	seed_sprint(&ctx, ISSUE_10, &ISSUE_10.replace("Titre application", "Title github gave it"), 100, "2099-01-01T00:00:00Z").await;

	let out = ctx.milestone_client_edit(&["--mock", "--sync-on-exit", "sprints", "edit", "1d"], None, None);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(local_issue(10).contains("Title github gave it"), "{}", local_issue(10));
}

/// GitHub can change a field without a newer timestamp (a label deleted from its repo leaves no
/// event): changed on that side alone, it is taken, not a conflict.
#[tokio::test]
async fn test_remote_change_tied_with_consensus_timestamp_is_taken() {
	let ctx = TestContext::build();
	seed_sprint(&ctx, ISSUE_10, &ISSUE_10.replace("Titre application", "Title github gave it"), -100, "2099-01-01T00:00:00Z").await;

	let out = ctx.milestone_client_edit(&["--mock", "--sync-on-exit", "sprints", "edit", "1d"], None, None);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(!out.stderr.contains("changed on both sides"), "stderr: {}", out.stderr);
	assert!(local_issue(10).contains("Title github gave it"), "{}", local_issue(10));
}

/// An issue closed by the time the sprint is opened has left it: not shown, and gone from what is stored.
#[tokio::test]
async fn test_closed_issue_leaves_sprint_on_open() {
	use tedi_task_operations::{RepoInfo, local::Local};

	let ctx = TestContext::build();
	for vi in [
		"- [x] Done <!-- @mock_user https://github.com/o/r/issues/10 -->\n  body 10\n",
		"- [ ] Still open <!-- @mock_user https://github.com/o/r/issues/11 -->\n  body 11\n",
	] {
		ctx.remote(&parse_virtual(vi), Some(Seed::new(-100)));
		ctx.consensus(&parse_virtual(vi), Some(Seed::new(-100))).await;
	}
	seed_sprint_milestone(
		&ctx,
		"- https://github.com/o/r/issues/10\n- https://github.com/o/r/issues/11",
		"2099-01-01T00:00:00Z",
		"2099-01-01T00:00:00Z",
	);

	let out = ctx.milestone_client_edit(
		&["--mock", "--sync-on-exit", "sprints", "edit", "1d"],
		None,
		Some(Box::new(|tmp: &Path| {
			let c = std::fs::read_to_string(tmp).unwrap();
			assert!(!c.contains("Done"), "{c}");
			assert!(c.contains("Still open"), "{c}");
		}) as EditFn),
	);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	let stored = std::fs::read_to_string(Local::milestone_file_path(RepoInfo::new("o", "r"), 7, "1d")).unwrap();
	assert!(!stored.contains("issues/10"), "{stored}");
	assert!(stored.contains("issues/11"), "{stored}");
}

/// Sub-issue bodies opening on an html line, as GitHub's image upload writes them, untouched on either
/// side since consensus: an edit to their parent syncs without seeing them as diverged.
#[tokio::test]
async fn test_sync_on_exit_html_led_child_bodies_are_not_divergence() {
	const PARENT_10: &str = "- [ ] Parent <!-- @mock_user https://github.com/o/r/issues/10 -->\n  parent body\n\n  - [ ] Child one <!--sub @mock_user https://github.com/o/r/issues/11 -->\n\n    <img width=\"816\" height=\"644\" alt=\"Image\" src=\"https://github.com/user-attachments/assets/1\" />\n\n  - [ ] Child two <!--sub @mock_user https://github.com/o/r/issues/12 -->\n\n    <img width=\"730\" height=\"923\" alt=\"Image\" src=\"https://github.com/user-attachments/assets/2\" />\n\n    second paragraph\n";
	let ctx = TestContext::build();
	seed_sprint(&ctx, PARENT_10, PARENT_10, -100, "2099-01-01T00:00:00Z").await;

	let out = ctx.milestone_client_edit(
		&["--mock", "--sync-on-exit", "sprints", "edit", "1d"],
		None,
		Some(Box::new(|tmp: &Path| {
			let c = std::fs::read_to_string(tmp).unwrap();
			std::fs::write(tmp, c.replace("parent body", "parent body, edited")).unwrap();
		}) as EditFn),
	);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(local_issue(10).contains("parent body, edited"), "{}", local_issue(10));
}

/// The due date this machine holds can be stale: another machine already bumped it. Bumping again
/// off the stale date would archive the sprint a second time.
#[tokio::test]
async fn test_sync_on_exit_outdated_check_reads_synced_due_date() {
	let ctx = TestContext::build();
	seed_sprint(&ctx, ISSUE_10, ISSUE_10, -100, "2001-01-01T00:00:00Z").await;

	let out = ctx.milestone_client_edit(&["--mock", "--sync-on-exit", "sprints", "edit", "1d"], None, None);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(
		!ctx.github_calls().iter().any(|c| c.starts_with("create_milestone(")),
		"archived an already-bumped sprint: {:?}",
		ctx.github_calls()
	);
}

/// An issue a killed run left ahead of consensus is carried to Github by the next exit, even with
/// nothing typed in the buffer.
#[tokio::test]
async fn test_sync_on_exit_untouched_reflushes_interrupted_issue_sync() {
	let ctx = TestContext::build();
	seed_sprint(&ctx, ISSUE_10, ISSUE_10, -100, "2099-01-01T00:00:00Z").await;
	ctx.local(&parse_virtual(&ISSUE_10.replace("issue body", "body that never reached github")), Some(Seed::new(100)))
		.await;

	let out = ctx.milestone_client_edit(&["--mock", "--sync-on-exit", "sprints", "edit", "1d"], None, None);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(
		ctx.github_calls().iter().any(|c| c.starts_with("update_issue_body(o, r, 10")),
		"the interrupted sync was never resumed: {:?}\nstdout: {}",
		ctx.github_calls(),
		out.stdout
	);
}

/// Rewrites this machine's view of sprint `1d` past consensus, as an offline edit would leave it.
fn diverge_local_sprint(body: &str, due_on: &str, description_ts: &str) {
	use tedi_task_operations::{RepoInfo, local::Local};

	let repo = RepoInfo::new("o", "r");
	std::fs::write(Local::milestone_file_path(repo, 7, "1d"), format!("{body}\n")).unwrap();
	std::fs::write(
		Local::milestone_project_dir(repo).join(".meta.json"),
		serde_json::json!({ "milestones": { "7": { "title": "1d", "state": "Open", "due_on": due_on, "timestamps": { "description": description_ts } } } }).to_string(),
	)
	.unwrap();
}

/// A body edit saved offline, then GitHub moves the due date: each side changed a different field
/// since consensus, so both land — however GitHub's coarse `updated_at` stamps the untouched body.
#[tokio::test]
async fn test_sprint_one_sided_edits_both_kept() {
	use tedi_task_operations::{RepoInfo, local::Local};

	let ctx = TestContext::build();
	seed_sprint(&ctx, ISSUE_10, ISSUE_10, -100, "2098-01-01T00:00:00Z").await;
	diverge_local_sprint("offline note\n\n- https://github.com/o/r/issues/10", "2098-01-01T00:00:00Z", "2010-01-01T00:00:00Z");

	let out = ctx.milestone_client_edit(&["--mock", "sprints", "edit", "1d"], None, None);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	let stored = std::fs::read_to_string(Local::milestone_file_path(RepoInfo::new("o", "r"), 7, "1d")).unwrap();
	assert!(stored.contains("offline note"), "the offline body edit was lost: {stored}");
	let meta = std::fs::read_to_string(Local::milestone_project_dir(RepoInfo::new("o", "r")).join(".meta.json")).unwrap();
	assert!(meta.contains("2099-01-01"), "GitHub's due date was lost: {meta}");
}

/// Both sides moved the due date, to different days: a conflict the body-only conflict file can't
/// hold, so the sync refuses rather than picking one.
#[tokio::test]
async fn test_sprint_due_date_clash_is_refused() {
	let ctx = TestContext::build();
	seed_sprint(&ctx, ISSUE_10, ISSUE_10, -100, "2098-01-01T00:00:00Z").await;
	diverge_local_sprint("- https://github.com/o/r/issues/10", "2097-01-01T00:00:00Z", "2001-09-11T12:00:00Z");

	let out = ctx.milestone_client_edit(&["--mock", "sprints", "edit", "1d"], None, None);
	assert!(!out.status.success(), "stdout: {}", out.stdout);
	assert!(out.stderr.contains("due date"), "stderr: {}", out.stderr);
	assert!(!out.stderr.contains("panicked"), "stderr: {}", out.stderr);
}

/// Sprint `1d` holding closed #10 and open #11, due in the past, rolled over by an edit applying
/// `edit_fn`; closed #12 exists outside it. Returns the stored body.
async fn rollover(edit_fn: Option<EditFn>) -> String {
	use tedi_task_operations::{RepoInfo, local::Local};

	const PAST: &str = "2001-01-01T00:00:00Z";
	let ctx = TestContext::build();
	let closed = |n: u64| format!("- [x] Done {n} <!-- @mock_user https://github.com/o/r/issues/{n} -->\n  body {n}\n");
	for vi in [
		closed(10),
		"- [ ] Still open <!-- @mock_user https://github.com/o/r/issues/11 -->\n  body 11\n".into(),
		closed(12),
	] {
		ctx.remote(&parse_virtual(&vi), Some(Seed::new(-100)));
		ctx.consensus(&parse_virtual(&vi), Some(Seed::new(-100))).await;
	}
	let mut mock_state: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&ctx.mock_state_path).unwrap()).unwrap();
	mock_state["issues"].as_array_mut().unwrap().iter_mut().find(|i| i["number"] == 10).unwrap()["milestone"] = 7.into();
	std::fs::write(&ctx.mock_state_path, mock_state.to_string()).unwrap();
	seed_sprint_milestone(&ctx, "- https://github.com/o/r/issues/10\n- https://github.com/o/r/issues/11", PAST, PAST);

	let out = ctx.milestone_client_edit(&["--mock", "sprints", "edit", "1d"], None, edit_fn);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	let calls = ctx.github_calls();
	assert!(calls.iter().any(|c| c.starts_with("create_milestone(")), "{calls:?}");
	assert!(calls.iter().any(|c| c == "set_issue_milestone(o, r, 10, None)"), "{calls:?}");
	std::fs::read_to_string(Local::milestone_file_path(RepoInfo::new("o", "r"), 7, "1d")).unwrap()
}

/// Rolling a sprint over archives it; a closed issue leaves the live sprint.
#[tokio::test]
async fn test_rollover_prunes_archived_closed_issues() {
	let stored = rollover(None).await;
	assert!(!stored.contains("issues/10"), "{stored}");
	assert!(stored.contains("issues/11"), "{stored}");
}

/// A closed issue added within the rolling-over edit is in no archive yet, so it stays for the next one.
#[tokio::test]
async fn test_rollover_keeps_closed_issue_added_in_same_edit() {
	let stored = rollover(Some(Box::new(|tmp: &Path| {
		let c = std::fs::read_to_string(tmp).unwrap();
		std::fs::write(tmp, format!("{c}\n- https://github.com/o/r/issues/12\n")).unwrap();
	}) as EditFn))
	.await;
	assert!(!stored.contains("issues/10"), "{stored}");
	assert!(stored.contains("issues/11"), "{stored}");
	assert!(stored.contains("issues/12"), "{stored}");
}

/// `--sync-on-exit` opens the editor on local state alone: nothing reaches GitHub before it closes.
#[tokio::test]
async fn test_sync_on_exit_makes_no_calls_before_the_editor() {
	let ctx = TestContext::build();
	seed_sprint(&ctx, ISSUE_10, ISSUE_10, -100, "2099-01-01T00:00:00Z").await;

	let call_log = ctx.call_log_path();
	let seen = Arc::new(Mutex::new(None));
	let seen_by_editor = seen.clone();
	let out = ctx.milestone_client_edit(
		&["--mock", "--sync-on-exit", "sprints", "edit", "1d"],
		None,
		Some(Box::new(move |_: &Path| {
			*seen_by_editor.lock().unwrap() = Some(std::fs::read_to_string(&call_log).unwrap_or_default());
		}) as EditFn),
	);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert_eq!(seen.lock().unwrap().as_deref(), Some(""));
}

/// Ticking a checkbox onto a category header that groups existing issues turns it into a real issue
/// owning them: created in their repo, each grouped issue becoming its sub-issue.
#[tokio::test]
async fn test_checkbox_on_category_header_adopts_grouped_issues() {
	use tedi_task_operations::RepoInfo;

	let ctx = TestContext::build_with_preexisting_state_unsafe("");
	ctx.set_issues_dir_override();
	ctx.xdg.write_config("config.toml", "github_token = \"test_token\"\n\n[milestones]\nurl = \"o/todos\"\n");

	for (n, title) in [(10, "first bug"), (11, "second bug")] {
		let vi = parse_virtual(&format!("- [ ] {title} <!-- @mock_user https://github.com/o/r/issues/{n} -->\n\tbody of {n}\n"));
		ctx.remote(&vi, Some(Seed::new(0)));
		ctx.consensus(&vi, Some(Seed::new(0))).await;
	}

	let mut mock_state: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&ctx.mock_state_path).unwrap()).unwrap();
	mock_state["milestones"] = serde_json::json!([{
		"owner": "o", "repo": "todos", "number": 7, "title": "1d", "state": "open",
		"description": "- fix reported bugs\n  - https://github.com/o/r/issues/10\n  - https://github.com/o/r/issues/11",
		"due_on": "2099-01-01T00:00:00Z",
		"updated_at": "2020-01-01T00:00:00Z",
	}]);
	std::fs::write(&ctx.mock_state_path, mock_state.to_string()).unwrap();

	let out = ctx.milestone_client_edit(
		&["--mock", "sprints", "edit", "1d"],
		None,
		Some(Box::new(|tmp: &Path| {
			let content = std::fs::read_to_string(tmp).unwrap();
			std::fs::write(tmp, content.replacen("- fix reported bugs", "- [ ] fix reported bugs", 1)).unwrap();
		}) as EditFn),
	);
	assert!(out.status.success(), "stderr: {}", out.stderr);

	assert!(
		ctx.github_calls().iter().filter(|c| c.starts_with("add_sub_issue(o, r, parent=12,")).count() == 2,
		"both grouped issues become sub-issues of the new o/r#12: {:?}",
		ctx.github_calls()
	);
	let issues = ctx.xdg.data_dir().join("issues");
	let mut tree: Vec<String> = walkdir::WalkDir::new(issues.join("o/r"))
		.into_iter()
		.map(|e| e.unwrap().path().strip_prefix(&issues).unwrap().display().to_string())
		.filter(|p| p.ends_with(".md"))
		.collect();
	tree.sort();
	let snap_before = tree.join("\n");
	let sprint = std::fs::read_to_string(tedi_task_operations::local::Local::milestone_file_path(RepoInfo::new("o", "todos"), 7, "1d")).unwrap();
	insta::assert_snapshot!(format!("{snap_before}\n---\n{}", sprint), @"
	o/r/12_-_fix_reported_bugs/10_-_first_bug.md
	o/r/12_-_fix_reported_bugs/11_-_second_bug.md
	o/r/12_-_fix_reported_bugs/__main__.md
	---
	- https://github.com/o/r/issues/12
	");
}

/// A task's checkbox naming a repo creates it there: `[repo]` under the sprint's owner, `[owner/repo]` as written.
#[tokio::test]
async fn test_checkbox_naming_repo_creates_issue_there() {
	use tedi_task_operations::RepoInfo;

	let ctx = TestContext::build_with_preexisting_state_unsafe("");
	ctx.set_issues_dir_override();
	ctx.xdg.write_config("config.toml", "github_token = \"test_token\"\n\n[milestones]\nurl = \"o/todos\"\n");

	let mock_state = serde_json::json!({ "milestones": [{
		"owner": "o", "repo": "todos", "number": 7, "title": "1d", "state": "open",
		"description": "- placeholder",
		"due_on": "2099-01-01T00:00:00Z",
		"updated_at": "2020-01-01T00:00:00Z",
	}]});
	std::fs::write(&ctx.mock_state_path, mock_state.to_string()).unwrap();

	let out = ctx.milestone_client_edit(
		&["--mock", "sprints", "edit", "1d"],
		None,
		Some(Box::new(|tmp: &Path| {
			std::fs::write(tmp, "- [r] fix the button\n  why it matters\n- [other/x] (bug) cross owner thing\n").unwrap();
		}) as EditFn),
	);
	assert!(out.status.success(), "stderr: {}", out.stderr);

	let created: Vec<String> = ctx.github_calls().into_iter().filter(|c| c.starts_with("create_issue(")).collect();
	let snap_before = created.join("\n");
	let sprint = std::fs::read_to_string(tedi_task_operations::local::Local::milestone_file_path(RepoInfo::new("o", "todos"), 7, "1d")).unwrap();
	insta::assert_snapshot!(format!("{snap_before}\n---\n{}", sprint), @r#"
	create_issue(o, r, fix the button, "why it matters")
	create_issue(other, x, cross owner thing, "")
	---
	- https://github.com/o/r/issues/1
	- https://github.com/other/x/issues/1
	"#);
}

/// Dropping a child's link line from its parent's block, as `tme` runs it, detaches it: unlinked upstream,
/// kept locally as a top-level issue, and gone from the parent when the sprint is reopened.
#[tokio::test]
async fn test_sprint_deleting_child_link_from_parent_block() {
	let ctx = TestContext::build();
	seed_sprint(&ctx, PARENT_WITH_CHILD, PARENT_WITH_CHILD, -100, "2099-01-01T00:00:00Z").await;

	let out = ctx.milestone_client_edit(
		&["--mock", "--sync-on-exit", "sprints", "edit", "1d"],
		None,
		Some(Box::new(|tmp: &Path| {
			let c = std::fs::read_to_string(tmp).unwrap();
			assert!(c.contains("[Child]"), "{c}");
			std::fs::write(tmp, c.lines().filter(|l| !l.contains("[Child]")).map(|l| format!("{l}\n")).collect::<String>()).unwrap();
		}) as EditFn),
	);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(ctx.github_calls().iter().any(|c| c.starts_with("remove_sub_issue(o, r, parent=10,")), "{:?}", ctx.github_calls());
	let child = tedi_task_operations::local::Local::find_by_number(tedi_task_operations::RepoInfo::new("o", "r"), 11, tedi_task_operations::local::FsReader).expect("stored locally");
	assert_eq!(
		child.parent().unwrap(),
		tedi_task_operations::local::Local::project_dir(tedi_task_operations::RepoInfo::new("o", "r"))
	);
	assert!(std::fs::read_to_string(&child).unwrap().contains("child body"));

	let out = ctx.milestone_client_edit(
		&["--mock", "--offline", "sprints", "edit", "1d"],
		None,
		Some(Box::new(|tmp: &Path| {
			let c = std::fs::read_to_string(tmp).unwrap();
			assert!(!c.contains("Child"), "{c}");
		}) as EditFn),
	);
	assert!(out.status.success(), "stderr: {}", out.stderr);
}

// ─── `!mv` ───────────────────────────────────────────────────────────────────

/// GitHub knows `repo` (it has these labels): a move target must exist.
fn seed_labels(ctx: &TestContext, repos: &[(&str, &str, &[&str])]) {
	let mut state: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&ctx.mock_state_path).unwrap()).unwrap();
	state["labels"] = repos
		.iter()
		.map(|(owner, repo, names)| serde_json::json!({ "owner": owner, "repo": repo, "names": names }))
		.collect();
	std::fs::write(&ctx.mock_state_path, state.to_string()).unwrap();
}

/// Append `suffix` to the buffer's list line holding `needle`.
fn on_line(content: &str, needle: &str, suffix: &str) -> String {
	let line = content
		.lines()
		.find(|l| l.trim_start().starts_with("- ") && l.contains(needle))
		.unwrap_or_else(|| panic!("no list line holds {needle}:\n{content}"));
	content.replacen(line, &format!("{line}{suffix}"), 1)
}

fn sprint_body() -> String {
	std::fs::read_to_string(tedi_task_operations::local::Local::milestone_file_path(tedi_task_operations::RepoInfo::new("o", "r"), 7, "1d")).unwrap()
}

fn mv_edit(ctx: &TestContext, needle: &'static str, suffix: &'static str) -> RunOutput {
	ctx.milestone_client_edit(
		&["--mock", "sprints", "edit", "1d"],
		None,
		Some(Box::new(move |tmp: &Path| {
			let c = std::fs::read_to_string(tmp).unwrap();
			std::fs::write(tmp, on_line(&c, needle, suffix)).unwrap();
		}) as EditFn),
	)
}

/// Same owner: GitHub's own transfer carries the issue, a label the target lacks is reported, and
/// the sprint, the local file and the selection all follow it.
#[tokio::test]
async fn test_mv_same_owner_transfers_and_relinks() {
	let ctx = TestContext::build();
	let issue = "- [ ] (bug, x) Fix button <!-- @mock_user https://github.com/o/r/issues/10 -->\n  body\n";
	seed_sprint(&ctx, issue, issue, -100, "2099-01-01T00:00:00Z").await;
	seed_labels(&ctx, &[("o", "repo_b", &["bug"])]);
	std::fs::write(
		ctx.xdg.cache_dir().join("sprints_selection.json"),
		serde_json::json!({
			"paths": { "1d": ["https://github.com/o/r/issues/10"] },
			"history": { "1d": { "back": [["https://github.com/o/r/issues/10"]], "forward": [] } },
		})
		.to_string(),
	)
	.unwrap();

	let out = ctx.milestone_client_edit(
		&["--mock", "sprints", "edit", "1d"],
		None,
		Some(Box::new(|tmp: &Path| {
			let c = std::fs::read_to_string(tmp).unwrap();
			let marker = " <!-- @mock_user https://github.com/o/r/issues/10 -->";
			assert!(c.contains(marker), "{c}");
			std::fs::write(tmp, c.replacen(marker, &format!(" !mv repo_b{marker}"), 1)).unwrap();
		}) as EditFn),
	);
	assert!(out.status.success(), "stderr: {}", out.stderr);

	assert!(ctx.github_calls().iter().any(|c| c == "transfer_issue(o, r, 10, o/repo_b)"), "{:?}", ctx.github_calls());
	let snap_before = issue_tree(&ctx);
	let moved = std::fs::read_to_string(ctx.xdg.data_dir().join("issues/o/repo_b/1_-_Fix_button.md")).unwrap();
	assert!(moved.starts_with("- [ ] (bug) Fix button <!-- @mock_user https://github.com/o/repo_b/issues/1 -->"), "{moved}");
	assert!(out.stderr.contains("`x`"), "the label repo_b lacks is reported: {}", out.stderr);
	insta::assert_snapshot!(format!("{snap_before}\n---\n{}", sprint_body()), @"
	o/repo_b/1_-_Fix_button.md
	---
	- https://github.com/o/repo_b/issues/1
	");

	let selection: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(ctx.xdg.cache_dir().join("sprints_selection.json")).unwrap()).unwrap();
	assert_eq!(selection["paths"]["1d"], serde_json::json!(["https://github.com/o/repo_b/issues/1"]));
	assert_eq!(selection["history"]["1d"]["back"], serde_json::json!([["https://github.com/o/repo_b/issues/1"]]));
}

/// Across owners GitHub can't transfer: the issue is recreated in the target, keeping who wrote it
/// and who it is assigned to, and the original is closed as a duplicate pointing at its new home.
#[tokio::test]
async fn test_mv_cross_owner_recreates_and_closes_original() {
	let ctx = TestContext::build();
	let issue = "- [ ] Fix button <!-- @other https://github.com/o/r/issues/10 -->\n  body\n\n  <!-- @other https://github.com/o/r/issues/10#issuecomment-555 -->\n  their comment\n";
	seed_sprint(&ctx, issue, issue, -100, "2099-01-01T00:00:00Z").await;
	seed_labels(&ctx, &[("ev", "repo_c", &[])]);
	let mut state: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&ctx.mock_state_path).unwrap()).unwrap();
	let original = state["issues"].as_array_mut().unwrap().iter_mut().find(|i| i["number"] == 10).unwrap();
	original["owner_login"] = serde_json::json!("other"); // fixtures author every issue as `mock_user`
	original["assignees"] = serde_json::json!(["a"]);
	original["assignees_timestamp"] = serde_json::json!("2026-01-01T00:00:00Z"); // its AssignedEvent
	std::fs::write(&ctx.mock_state_path, state.to_string()).unwrap();

	let out = mv_edit(&ctx, "issues/10 -->", " !mv ev/repo_c");
	assert!(out.status.success(), "stderr: {}", out.stderr);

	let calls = ctx.github_calls();
	assert!(calls.iter().any(|c| c.starts_with("create_issue(ev, repo_c, Fix button, ")), "{calls:?}");
	assert!(calls.iter().any(|c| c == r#"set_assignees(ev, repo_c, 1, ["a"])"#), "{calls:?}");
	assert!(calls.iter().any(|c| c == "update_issue_state(o, r, 10, closed/duplicate)"), "{calls:?}");
	assert!(
		calls
			.iter()
			.any(|c| c.starts_with("create_comment(o, r, 10, ") && c.contains("Moved to https://github.com/ev/repo_c/issues/1") && c.contains("cc @a")),
		"{calls:?}"
	);
	let snap_before = issue_tree(&ctx);
	let moved = std::fs::read_to_string(ctx.xdg.data_dir().join("issues/ev/repo_c/1_-_Fix_button.md")).unwrap();
	assert!(moved.contains("Opened by @other"), "{moved}");
	assert!(moved.contains("their comment"), "{moved}");
	assert!(moved.contains("— @other"), "{moved}");
	insta::assert_snapshot!(format!("{snap_before}\n---\n{}", sprint_body()), @"
	ev/repo_c/1_-_Fix_button.md
	---
	- https://github.com/ev/repo_c/issues/1
	");
}

/// Where it sits in each workflow is the issue's: it moves with it, under its new number.
#[tokio::test]
async fn test_mv_carries_workflow_states() {
	let ctx = TestContext::build();
	let issue = "- [ ] Fix button <!-- @mock_user https://github.com/o/r/issues/10 -->\n  body\n";
	seed_sprint(&ctx, issue, issue, -100, "2099-01-01T00:00:00Z").await;
	seed_labels(&ctx, &[("o", "repo_b", &[])]);
	let held = |repo: &str| ctx.xdg.data_dir().join("issues/o").join(repo).join(".states.json");
	std::fs::write(held("r"), r#"{"kanban":{"10":"selected","11":"done"}}"#).unwrap();

	let out = mv_edit(&ctx, "issues/10 -->", " !mv repo_b");

	assert!(out.status.success(), "stderr: {}", out.stderr);
	let read = |repo: &str| serde_json::from_str::<serde_json::Value>(&std::fs::read_to_string(held(repo)).unwrap()).unwrap().to_string();
	insta::assert_snapshot!(format!("o/r {}\no/repo_b {}", read("r"), read("repo_b")), @r#"
	o/r {"kanban":{"11":"done"}}
	o/repo_b {"kanban":{"1":"selected"}}
	"#);
}

/// `!mv repo_b` typed on the line holding `needle` of the sprint `PARENT_WITH_CHILD` sits in.
async fn mv_in_parent_with_child(needle: &'static str) -> TestContext {
	let ctx = TestContext::build();
	seed_sprint(&ctx, PARENT_WITH_CHILD, PARENT_WITH_CHILD, -100, "2099-01-01T00:00:00Z").await;
	seed_labels(&ctx, &[("o", "repo_b", &[])]);
	let out = mv_edit(&ctx, needle, " !mv repo_b");
	assert!(out.status.success(), "stderr: {}", out.stderr);
	ctx
}

/// A parent carries its subtree along, the sub-issue link holding in the target.
#[tokio::test]
async fn test_mv_parent_carries_subtree() {
	let ctx = mv_in_parent_with_child("- [ ] Parent <!--").await;

	assert!(ctx.github_calls().iter().any(|c| c.starts_with("add_sub_issue(o, repo_b, parent=2,")), "{:?}", ctx.github_calls());
	let snap_before = issue_tree(&ctx);
	insta::assert_snapshot!(format!("{snap_before}\n---\n{}", sprint_body()), @"
	o/repo_b/2_-_Parent/1_-_Child.md
	o/repo_b/2_-_Parent/__main__.md
	---
	- https://github.com/o/repo_b/issues/2
	");
}

/// A child moved on its own leaves its parent: it becomes a top-level issue of the target.
#[tokio::test]
async fn test_mv_child_detaches_from_parent() {
	let ctx = mv_in_parent_with_child("issues/11 -->").await;

	assert!(ctx.github_calls().iter().any(|c| c.starts_with("remove_sub_issue(o, r, parent=10,")), "{:?}", ctx.github_calls());
	let snap_before = issue_tree(&ctx);
	insta::assert_snapshot!(format!("{snap_before}\n---\n{}", sprint_body()), @"
	o/r/10_-_Parent.md
	o/repo_b/1_-_Child.md
	---
	- https://github.com/o/r/issues/10
	");
}

/// Offline, nothing can move: the edit is rejected whole.
#[tokio::test]
async fn test_mv_offline_rejects_edit() {
	let ctx = TestContext::build_with_preexisting_state_unsafe("");
	ctx.local(
		&parse_virtual("- [ ] My Issue <!-- @mock_user https://github.com/o/r/issues/10 -->\n\tbody\n"),
		Some(Seed::new(0)),
	)
	.await;
	let urgent = ctx.xdg.data_dir().join("issues/urgent.md");
	std::fs::write(&urgent, "- https://github.com/o/r/issues/10\n").unwrap();
	let before = issue_tree(&ctx);

	let out = ctx.urgent_edit(|tmp| {
		let c = std::fs::read_to_string(tmp).unwrap();
		std::fs::write(tmp, on_line(&c, "issues/10 -->", " !mv repo_b")).unwrap();
	});
	assert!(!out.status.success(), "stdout: {}", out.stdout);
	assert_eq!(std::fs::read_to_string(&urgent).unwrap(), "- https://github.com/o/r/issues/10\n");
	assert_eq!(issue_tree(&ctx), before);
}

/// Another issue's blocker pointing at the moved issue follows it.
#[tokio::test]
async fn test_mv_rewrites_blocker_refs_elsewhere() {
	let ctx = TestContext::build();
	let blocked = parse_virtual("- [ ] Blocked <!-- @mock_user https://github.com/o/r/issues/12 -->\n  body\n\n  # Blockers\n  - r#10\n");
	ctx.remote(&blocked, Some(Seed::new(-100)));
	ctx.consensus(&blocked, Some(Seed::new(-100))).await;
	seed_sprint(&ctx, ISSUE_10, ISSUE_10, -100, "2099-01-01T00:00:00Z").await;
	seed_labels(&ctx, &[("o", "repo_b", &[])]);

	let out = mv_edit(&ctx, "issues/10 -->", " !mv repo_b");
	assert!(out.status.success(), "stderr: {}", out.stderr);

	assert!(local_issue(12).contains("- repo_b#1"), "{}", local_issue(12));
	assert!(ctx.github_calls().iter().any(|c| c.starts_with("update_issue_body(o, r, 12,")), "{:?}", ctx.github_calls());
}

/// Github holds `milestones` (`(url, title, description)`), and the store as pulled.
fn chained(ctx: &TestContext, milestones: &[(&str, &str, &str)]) {
	ctx.set_issues_dir_override();
	let mut repos = Vec::new();
	for (url, title, description) in milestones {
		let (repo, number) = on_github(url);
		ctx.remote_milestone(&repo, number, title, description, &[]);
		if !repos.contains(&repo) {
			repos.push(repo);
		}
	}
	pull(ctx, &repos.iter().map(String::as_str).collect::<Vec<_>>());
}

fn pull(ctx: &TestContext, repos: &[&str]) -> RunOutput {
	let out = ctx.run(&[&["--mock", "pull"], repos].concat());
	assert!(out.status.success(), "stderr: {}", out.stderr);
	out
}

fn on_github(url: &str) -> (String, u64) {
	let link = tedi_task_operations::MilestoneLink::parse(url).unwrap();
	(link.repo_info().to_string(), link.number())
}

fn milestone_file(url: &str) -> PathBuf {
	use tedi_task_operations::local::{FsReader, Local};
	let link = tedi_task_operations::MilestoneLink::parse(url).unwrap();
	Local::find_milestone_path(link.repo_info(), link.number(), &FsReader).unwrap_or_else(|| panic!("{url} is not stored"))
}

fn held(url: &str) -> String {
	std::fs::read_to_string(milestone_file(url)).unwrap().trim_end().to_string()
}

#[test]
fn a_milestone_nests_by_tabs_locally_and_by_two_spaces_on_github() {
	let ctx = TestContext::build();
	chained(&ctx, &[(SITE, "v1", "- ship")]);
	let out = open_milestone(&ctx, &[], SITE, |body| body.replace("- ship", "- ship\n\t- the docs"));
	assert!(out.status.success(), "stderr: {}", out.stderr);
	insta::assert_snapshot!(format!("{}\n---\n{}", held(SITE), ctx.remote_milestones()), @"
	- ship
		- the docs
	---
	ev-service-arb/site#1 v1 []
	- ship
	  - the docs
	");
}

/// The stored milestone `url` opened in the editor, `edit` made of its file.
fn open_milestone(ctx: &TestContext, flags: &[&str], url: &str, edit: impl FnOnce(String) -> String + 'static) -> RunOutput {
	seed_selection(ctx, &format!("- {url}\n"), &[], &[url]);
	let edit_fn = Box::new(move |path: &Path| std::fs::write(path, edit(std::fs::read_to_string(path).unwrap())).unwrap());
	ctx.milestone_client_edit(&[&["--mock"], flags, &["sprints", "selected", "open"]].concat(), None, Some(edit_fn as EditFn))
}

/// `url` given `child` as one more list item.
fn own(ctx: &TestContext, flags: &[&str], url: &str, child: &str) -> RunOutput {
	let child = child.to_string();
	open_milestone(ctx, flags, url, move |body| format!("{}\n- {child}\n", body.trim_end()))
}

/// The chains `out` drew.
fn drawn(out: &RunOutput) -> String {
	let (mut kept, mut inside, mut helped) = (Vec::new(), false, false);
	for line in out.stderr.lines() {
		(inside, helped) = (inside || line.contains("tedi::chain::"), helped || line.trim_start().starts_with("help:"));
		if inside && helped && line.trim().is_empty() {
			(inside, helped) = (false, false);
		}
		if inside {
			kept.push(line.find("tedi::chain::").map_or(line, |at| &line[at..]).trim_end());
		}
	}
	kept.join("\n")
}

fn refused(ctx: &TestContext, url: &str, flags: &[&str], child: &str) -> String {
	let (remote, local) = (ctx.remote_milestones(), held(url));
	let out = own(ctx, flags, url, child);
	assert!(!out.status.success(), "stdout: {}", out.stdout);
	assert!(out.stderr.contains("rejected-changes.md"), "the buffer is kept: {}", out.stderr);
	assert_eq!(ctx.remote_milestones(), remote, "nothing reaches Github");
	assert_eq!(held(url), local, "nor the store");
	drawn(&out)
}

#[test]
fn a_milestone_owning_itself_through_another_org_is_refused() {
	let ctx = TestContext::build();
	chained(&ctx, &[(SITE, "v1", "ship"), (TILERS, "0.5", &format!("- {SITE}"))]);
	let drawn = [refused(&ctx, SITE, &[], TILERS), refused(&ctx, SITE, &["--offline"], SITE)];
	insta::assert_snapshot!(drawn.join("\n"), @r#"
	tedi::chain::loop

	  × ev-service-arb/site "v1" would own itself
	   ╭─[ownership:2:17]
	 1 │ ╭─► ev-service-arb/site · v1
	 2 │ │   └─► ev-main/tilers · 0.5
	   ·         ──────────┬─────────
	   ·                   ╰── added by this edit
	 3 │ ╰───────┘
	   · ────┬────
	   ·     ╰── already contains ev-service-arb/site · v1
	   ╰────
	  help: drop the new link, or ev-service-arb/site from https://github.com/ev-main/tilers/milestone/1
	tedi::chain::loop

	  × ev-service-arb/site "v1" would own itself
	   ╭─[ownership:2:1]
	 1 │ ╭─► ev-service-arb/site · v1
	 2 │ ╰───┘
	   · ──┬──
	   ·   ╰── added by this edit
	   ╰────
	  help: drop the new link
	"#);
}

#[test]
fn a_loop_over_three_orgs_is_drawn_whole() {
	let ctx = TestContext::build();
	chained(&ctx, &[(SITE, "v1", "ship"), (TILERS, "0.5", &format!("- {DATA}")), (DATA, "1.0", &format!("- {SITE}"))]);
	insta::assert_snapshot!(refused(&ctx, SITE, &["--offline"], TILERS), @r#"
	tedi::chain::loop

	  × ev-service-arb/site "v1" would own itself
	   ╭─[ownership:2:17]
	 1 │ ╭─► ev-service-arb/site · v1
	 2 │ │   └─► ev-main/tilers · 0.5
	   ·         ──────────┬─────────
	   ·                   ╰── added by this edit
	 3 │ │       └─► ev-quant/trading_data · 1.0
	 4 │ ╰───────────┘
	   · ──────┬──────
	   ·       ╰── already contains ev-service-arb/site · v1
	   ╰────
	  help: drop the new link, or ev-service-arb/site from https://github.com/ev-quant/trading_data/milestone/1
	"#);
}

#[test]
fn a_chain_names_no_repo_twice() {
	let ctx = TestContext::build();
	let next = "https://github.com/ev-service-arb/site/milestone/2";
	chained(&ctx, &[(SITE, "v1", &format!("- {TILERS}")), (next, "v1.1", ""), (TILERS, "0.5", "")]);
	let drawn = [refused(&ctx, TILERS, &[], next), refused(&ctx, SITE, &["--offline"], next)];
	insta::assert_snapshot!(drawn.join("\n"), @r#"
	tedi::chain::repo_twice

	  × ev-main/tilers "0.5" can't own ev-service-arb/site "v1.1": ev-service-arb/site would be on one chain twice
	   ╭─[ownership:1:1]
	 1 │ ev-service-arb/site · v1
	   · ────────────┬───────────
	   ·             ╰── ev-service-arb/site is here
	 2 │ └─► ev-main/tilers · 0.5
	 3 │     └─► ev-service-arb/site · v1.1
	   ·         ─────────────┬────────────
	   ·                      ╰── added by this edit, and here again
	   ╰────
	  help: drop the new link: within a repo, milestones relate through their shape (`v1.0` → `v1.1`)
	tedi::chain::repo_twice

	  × ev-service-arb/site "v1" can't own ev-service-arb/site "v1.1": ev-service-arb/site would be on one chain twice
	   ╭─[ownership:1:1]
	 1 │ ev-service-arb/site · v1
	   · ────────────┬───────────
	   ·             ╰── ev-service-arb/site is here
	 2 │ └─► ev-service-arb/site · v1.1
	   ·     ─────────────┬────────────
	   ·                  ╰── added by this edit, and here again
	   ╰────
	  help: drop the new link: within a repo, milestones relate through their shape (`v1.0` → `v1.1`)
	"#);
}

#[test]
fn a_root_is_owned_by_no_milestone() {
	let ctx = TestContext::build();
	let (bottlenecks, other) = ("https://github.com/ev-main/.github/milestone/1", "https://github.com/ev-quant/.github/milestone/1");
	chained(
		&ctx,
		&[
			(SITE, "v1", "ship"),
			(bottlenecks, "Bottlenecks", ""),
			(other, "Bottlenecks", &format!("- {bottlenecks}")),
			("https://github.com/o/r/milestone/7", "1d", ""),
		],
	);
	let drawn = [
		refused(&ctx, SITE, &[], "https://github.com/o/r/milestone/7"),
		refused(&ctx, SITE, &["--offline"], bottlenecks),
		refused(&ctx, bottlenecks, &["--offline"], other),
	];
	insta::assert_snapshot!(drawn.join("\n"), @r#"
	tedi::chain::root

	  × ev-service-arb/site "v1" can't own o/r "1d": nothing owns a planning sprint
	   ╭─[ownership:2:11]
	 1 │ ev-service-arb/site · v1
	 2 │ └─► o/r · 1d
	   ·     ────┬───
	   ·         ╰── added by this edit
	   ╰────
	  help: drop the new link
	tedi::chain::root

	  × ev-service-arb/site "v1" can't own ev-main/.github "Bottlenecks": only a sprint owns Bottlenecks
	   ╭─[ownership:2:11]
	 1 │ ev-service-arb/site · v1
	 2 │ └─► ev-main/.github · Bottlenecks
	   ·     ──────────────┬──────────────
	   ·                   ╰── added by this edit
	   ╰────
	  help: drop the new link
	tedi::chain::loop

	  × ev-main/.github "Bottlenecks" would own itself
	   ╭─[ownership:2:17]
	 1 │ ╭─► ev-main/.github · Bottlenecks
	 2 │ │   └─► ev-quant/.github · Bottlenecks
	   ·         ───────────────┬──────────────
	   ·                        ╰── added by this edit
	 3 │ ╰───────┘
	   · ────┬────
	   ·     ╰── already contains ev-main/.github · Bottlenecks
	   ╰────
	  help: drop the new link, or ev-main/.github from https://github.com/ev-quant/.github/milestone/1
	"#);
}

/// Each edge is legal where it was made; Github gained the other one since.
#[test]
fn a_loop_closed_only_by_the_merge_is_refused_there() {
	let ctx = TestContext::build();
	chained(&ctx, &[(SITE, "v1", "ship"), (TILERS, "0.5", "")]);
	let out = own(&ctx, &["--offline"], SITE, TILERS);
	assert!(out.status.success(), "legal as far as this machine knows: {}", out.stderr);
	ctx.remote_milestone("ev-main/tilers", 1, "0.5", &format!("- {SITE}"), &[]);

	let pulled = pull(&ctx, &["ev-service-arb/site", "ev-main/tilers"]);
	insta::assert_snapshot!(format!("{}\n---\n{}\n---\n{}", drawn(&pulled), held(SITE), ctx.remote_milestones()), @r#"
	tedi::chain::loop

	  × ev-service-arb/site "v1" would own itself
	   ╭─[ownership:2:17]
	 1 │ ╭─► ev-service-arb/site · v1
	 2 │ │   └─► ev-main/tilers · 0.5
	   ·         ──────────┬─────────
	   ·                   ╰── added by this edit
	 3 │ ╰───────┘
	   · ────┬────
	   ·     ╰── already contains ev-service-arb/site · v1
	   ╰────
	  help: drop the new link, or ev-service-arb/site from https://github.com/ev-main/tilers/milestone/1
	---
	ship

	- https://github.com/ev-main/tilers/milestone/1
	---
	ev-main/tilers#1 0.5 []
	- https://github.com/ev-service-arb/site/milestone/1
	ev-service-arb/site#1 v1 []
	ship
	"#);

	// the editor opens on it, to be fixed
	let out = open_milestone(&ctx, &[], SITE, |body| {
		assert!(body.contains(TILERS), "the edge is there to drop: {body}");
		"ship it".into()
	});
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert_eq!(ctx.remote_milestones(), format!("ev-main/tilers#1 0.5 []\n- {SITE}\nev-service-arb/site#1 v1 []\nship it"));
}

#[test]
fn an_unknown_child_is_refused_offline_and_fetched_online() {
	let ctx = TestContext::build();
	chained(&ctx, &[(SITE, "v1", "ship")]);
	ctx.remote_milestone("ev-main/tilers", 1, "0.5", &format!("- {DATA}"), &[]);
	ctx.remote_milestone("ev-quant/trading_data", 1, "1.0", "grid", &[]);
	insta::assert_snapshot!(refused(&ctx, SITE, &["--offline"], TILERS), @"
	tedi::chain::unknown

	  × https://github.com/ev-main/tilers/milestone/1 is not stored here, so what it owns is unknown
	  help: own it online: it is fetched with everything it contains
	");

	let out = own(&ctx, &[], SITE, TILERS);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert_eq!((held(TILERS), held(DATA)), (format!("- {DATA}"), "grid".to_string()), "with everything it contains");
}

#[test]
fn what_the_chain_allows_lands() {
	let ctx = TestContext::build();
	let (bottlenecks, own_repos) = ("https://github.com/ev-main/.github/milestone/1", "https://github.com/ev-main/.github/milestone/2");
	let other = "https://github.com/ev-quant/.github/milestone/1";
	chained(
		&ctx,
		&[
			(bottlenecks, "Bottlenecks", ""),
			(other, "Bottlenecks", ""),
			(own_repos, "ci", ""),
			(SITE, "v1", "ship"),
			(DATA, "1.0", ""),
			(TILERS, "0.5", ""),
		],
	);
	for (owner, child) in [
		(bottlenecks, own_repos),
		(bottlenecks, SITE),
		(bottlenecks, TILERS),
		(bottlenecks, other),
		(SITE, TILERS),
		(DATA, TILERS),
	] {
		let out = own(&ctx, &[], owner, child);
		assert!(out.status.success(), "{owner} owning {child}: {}", out.stderr);
	}
	insta::assert_snapshot!(ctx.remote_milestones(), @"
	ev-main/.github#1 Bottlenecks []
	- https://github.com/ev-main/.github/milestone/2
	- https://github.com/ev-service-arb/site/milestone/1
	- https://github.com/ev-main/tilers/milestone/1
	- https://github.com/ev-quant/.github/milestone/1
	ev-main/.github#2 ci []

	ev-main/tilers#1 0.5 []

	ev-quant/.github#1 Bottlenecks []

	ev-quant/trading_data#1 1.0 []
	- https://github.com/ev-main/tilers/milestone/1
	ev-service-arb/site#1 v1 []
	ship

	- https://github.com/ev-main/tilers/milestone/1
	");
}

#[test]
fn a_bottlenecks_of_no_org_is_an_ordinary_milestone_and_told() {
	let ctx = TestContext::build();
	let misplaced = "https://github.com/ev-main/tilers/milestone/2";
	ctx.set_issues_dir_override();
	ctx.remote_milestone("ev-main/tilers", 2, "Bottlenecks", "", &[]);
	ctx.remote_milestone("ev-service-arb/site", 1, "v1", "ship", &[]);
	let out = pull(&ctx, &["ev-main/tilers", "ev-service-arb/site"]);
	insta::assert_snapshot!(out.stderr.lines().filter(|l| l.contains("Bottlenecks")).collect::<Vec<_>>().join("\n"), @"https://github.com/ev-main/tilers/milestone/2 is taken for an ordinary milestone: only an org's `.github` may have a milestone titled `Bottlenecks`, and ev-main/tilers is none");
	let out = own(&ctx, &["--offline"], SITE, misplaced);
	assert!(out.status.success(), "{}", out.stderr);
}

#[tokio::test]
async fn a_sprint_owns_bottlenecks_and_no_sprint() {
	let ctx = TestContext::build();
	seed_sprint(&ctx, ISSUE_10, ISSUE_10, -100, "2099-01-01T00:00:00Z").await;
	let mut state: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&ctx.mock_state_path).unwrap()).unwrap();
	for (owner, repo, number, title) in [("ev-main", ".github", 1, "Bottlenecks"), ("o", "r", 8, "2w")] {
		state["milestones"]
			.as_array_mut()
			.unwrap()
			.push(serde_json::json!({ "owner": owner, "repo": repo, "number": number, "title": title, "state": "open", "description": "" }));
	}
	std::fs::write(&ctx.mock_state_path, state.to_string()).unwrap();
	let edit = |child: &'static str| {
		let add = move |tmp: &Path| std::fs::write(tmp, format!("{}\n\n- {child}\n", std::fs::read_to_string(tmp).unwrap().trim_end())).unwrap();
		ctx.milestone_client_edit(&["--mock", "sprints", "edit", "1d"], None, Some(Box::new(add) as EditFn))
	};

	let out = edit("https://github.com/ev-main/.github/milestone/1");
	assert!(out.status.success(), "stderr: {}", out.stderr);
	let before = ctx.remote_milestones();
	assert!(before.contains("ev-main/.github/milestone/1"), "{before}");

	let out = edit("https://github.com/o/r/milestone/8");
	assert!(!out.status.success(), "stdout: {}", out.stdout);
	assert!(out.stderr.contains("rejected-changes.md"), "the buffer is kept: {}", out.stderr);
	assert_eq!(ctx.remote_milestones(), before);
	insta::assert_snapshot!(drawn(&out), @r#"
	tedi::chain::root

	  × o/r "1d" can't own o/r "2w": nothing owns a planning sprint
	   ╭─[ownership:2:11]
	 1 │ o/r · 1d
	 2 │ └─► o/r · 2w
	   ·     ────┬───
	   ·         ╰── added by this edit
	   ╰────
	  help: drop the new link
	"#);
}

#[test]
fn a_renamed_owners_milestone_is_owned_under_its_current_name() {
	let ctx = TestContext::build();
	chained(&ctx, &[(SITE, "v1", "ship")]);
	ctx.remote_milestone("ev-main/tilers", 1, "0.5", &format!("- {SITE}"), &[]);
	ctx.remote_renamed("old-main", "ev-main");
	insta::assert_snapshot!(refused(&ctx, SITE, &[], "https://github.com/old-main/tilers/milestone/1"), @r#"
	tedi::chain::loop

	  × ev-service-arb/site "v1" would own itself
	   ╭─[ownership:2:17]
	 1 │ ╭─► ev-service-arb/site · v1
	 2 │ │   └─► ev-main/tilers · 0.5
	   ·         ──────────┬─────────
	   ·                   ╰── added by this edit
	 3 │ ╰───────┘
	   · ────┬────
	   ·     ╰── already contains ev-service-arb/site · v1
	   ╰────
	  help: drop the new link, or ev-service-arb/site from https://github.com/ev-main/tilers/milestone/1
	"#);

	ctx.remote_milestone("ev-main/tilers", 1, "0.5", "", &[]);
	let out = own(&ctx, &[], SITE, "https://github.com/old-main/tilers/milestone/1");
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert_eq!(held(SITE), format!("ship\n\n- {TILERS}"));
}

#[tokio::test]
async fn a_loop_on_github_is_pulled_and_told_and_every_walk_ends() {
	let ctx = TestContext::build();
	ctx.set_issues_dir_override();
	let task = "- [ ] Task <!-- @mock_user https://github.com/ev-quant/trading_data/issues/5 -->\n  body\n\n  # Blockers\n  - do it\n";
	ctx.remote_in(("ev-quant", "trading_data").into(), &parse_virtual(task), Some(Seed::new(0)));
	ctx.remote_milestone("ev-service-arb/site", 1, "v1", &format!("ship\n\n- {TILERS}"), &[]);
	ctx.remote_milestone("ev-main/tilers", 1, "0.5", &format!("- {DATA}"), &[]);
	ctx.remote_milestone("ev-quant/trading_data", 1, "1.0", &format!("- {SITE}\n- #5"), &[]);
	let remote = ctx.remote_milestones();

	let out = pull(&ctx, &["ev-service-arb/site"]);
	insta::assert_snapshot!(drawn(&out), @r#"
	tedi::chain::loop

	  × ev-main/tilers "0.5" owns itself
	   ╭─[ownership:4:1]
	 1 │ ╭─► ev-main/tilers · 0.5
	 2 │ │   └─► ev-quant/trading_data · 1.0
	 3 │ │       └─► ev-service-arb/site · v1
	 4 │ ╰───────────┘
	   · ──────┬──────
	   ·       ╰── contains ev-main/tilers · 0.5
	   ╰────
	  help: drop one of its links, in https://github.com/ev-main/tilers/milestone/1, https://github.com/ev-quant/trading_data/milestone/1, https://github.com/ev-service-arb/site/milestone/1
	"#);
	assert_eq!(held(DATA), format!("- {SITE}\n- ev-quant/trading_data#5"));
	assert_eq!(ctx.remote_milestones(), remote, "pulled as it is");

	let out = open_milestone(&ctx, &[], SITE, |body| body.replace("ship", "ship it"));
	assert!(out.status.success(), "an unrelated edit lands: {}", out.stderr);
	assert!(ctx.remote_milestones().contains("ship it"), "{}", ctx.remote_milestones());

	seed_selection(&ctx, &format!("- {SITE}\n"), &[], &[]);
	let select = |args: &[&str]| {
		let out = ctx.run(&[&["--offline", "sprints", "select"], args].concat());
		assert!(out.status.success(), "stderr: {}", out.stderr);
		out.stdout
	};
	assert!(select(&["--top"]).contains("v1 → ev-quant/trading_data#5"), "the first workable issue is two milestones down");
	assert!(select(&["--in"]).contains("Selected: ev-quant/trading_data#5"));
	assert!(select(&["--out"]).contains("Selected milestone: 1.0"));
	assert!(select(&["-e", "Task"]).contains("ev-quant/trading_data#5"));
	let out = ctx.run(&["--offline", "sprints", "selected", "current"]);
	assert!(out.stdout.contains("do it"), "stdout: {}, stderr: {}", out.stdout, out.stderr);
}

#[test]
fn contained_milestones_added_on_both_sides_both_survive() {
	let ctx = TestContext::build();
	chained(&ctx, &[(SITE, "v1", "ship"), (TILERS, "0.5", ""), (DATA, "1.0", "")]);
	assert!(own(&ctx, &["--offline"], SITE, TILERS).status.success());
	ctx.remote_milestone("ev-service-arb/site", 1, "v1", &format!("ship\n\n- {DATA}"), &[]);
	pull(&ctx, &["ev-service-arb/site"]);
	for at in [held(SITE), ctx.remote_milestones()] {
		assert!(at.contains(TILERS), "{at}");
		assert!(at.contains(DATA), "{at}");
	}

	ctx.remote_milestone("ev-service-arb/site", 1, "v1", &format!("ship\n\n- {TILERS}"), &[]);
	pull(&ctx, &["ev-service-arb/site"]);
	assert!(!held(SITE).contains(DATA), "removed on Github: {}", held(SITE));
	let out = open_milestone(&ctx, &[], SITE, |_| "ship".into());
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(!ctx.remote_milestones().contains(&format!("- {TILERS}")), "removed here: {}", ctx.remote_milestones());
}

#[rstest::rstest]
#[case::body("body", "body\n\n- https://github.com/ev-main/tilers/milestone/1")]
#[case::blocker("body", "body\n\n# Blockers\n- https://github.com/ev-main/tilers/milestone/1")]
#[tokio::test]
async fn a_field_edit_giving_an_issue_a_milestone_is_refused(#[case] field: &str, #[case] new: &str) {
	let ctx = TestContext::build();
	let vi = parse_virtual("- [ ] Task <!-- @mock_user https://github.com/o/r/issues/1 -->\n  body\n");
	ctx.consensus(&vi, Some(Seed::new(0))).await;
	ctx.remote(&vi, Some(Seed::new(0)));
	let out = ctx.run(&["--mock", "set", "https://github.com/o/r/issues/1", field, new, "--seen", "body"]);
	assert!(!out.status.success(), "stdout: {}", out.stdout);
	assert!(out.stderr.contains("an issue can't own a milestone"), "stderr: {}", out.stderr);
	assert!(!local_issue(1).contains("milestone"), "{}", local_issue(1));
	assert!(!ctx.github_calls().iter().any(|c| c.starts_with("update_issue")), "{:?}", ctx.github_calls());
}

#[rstest::rstest]
#[case::add("add")]
#[case::set("set")]
#[tokio::test]
async fn a_blocker_naming_a_milestone_is_refused(#[case] op: &str) {
	let ctx = TestContext::build();
	ctx.local(&parse_virtual(ISSUE_10), Some(Seed::new(0))).await;
	seed_selection(&ctx, "- https://github.com/o/r/issues/10\n", &[], &[]);
	ctx.set_issues_dir_override();
	let before = local_issue(10);
	let out = ctx.run(&["--offline", "sprints", "selected", op, TILERS]);
	assert!(!out.status.success(), "stdout: {}", out.stdout);
	assert!(out.stderr.contains("an issue can't own a milestone"), "stderr: {}", out.stderr);
	assert_eq!(local_issue(10), before);
}

#[tokio::test]
async fn an_issue_given_a_milestone_in_an_editor_is_refused() {
	let ctx = TestContext::build();
	let vi = parse_virtual(ISSUE_10);
	let issue = ctx.consensus(&vi, Some(Seed::new(0))).await;
	ctx.remote(&vi, Some(Seed::new(0)));
	let (path, paused) = ctx.open_issue(&issue).break_to_edit();
	let before = std::fs::read_to_string(&path).unwrap();
	std::fs::write(&path, before.replace("issue body", &format!("issue body\n\n\t- {TILERS}"))).unwrap();
	let out = paused.resume();
	assert!(!out.status.success(), "stdout: {}", out.stdout);
	assert!(out.stderr.contains("an issue can't own a milestone"), "stderr: {}", out.stderr);
	assert_eq!(std::fs::read_to_string(&path).unwrap(), before);

	let (out, _) = ctx.milestone_edit_with_changes("- o/r#10", |tmp| {
		let buffer = std::fs::read_to_string(tmp).unwrap();
		std::fs::write(tmp, buffer.replace("\tissue body", &format!("\tissue body\n\n\t- {TILERS}"))).unwrap();
	});
	assert!(out.stderr.contains("an issue can't own a milestone"), "stderr: {}", out.stderr);
	assert!(!local_issue(10).contains("milestone"), "{}", local_issue(10));
}

/// GitHub's `1d` (o/r#7) becomes `body` and is pulled into the store: what a server's puller does while the editor is open.
fn pull_midway(ctx: &TestContext, body: &'static str) -> impl FnOnce() + 'static {
	let milestone = serde_json::json!({
		"owner": "o", "repo": "r", "number": 7, "title": "1d", "state": "open",
		"description": body, "due_on": "2099-01-01T00:00:00Z", "updated_at": "2030-01-01T00:00:00Z",
	});
	let (edit_path, state_path) = (ctx.remote_edit_path(), ctx.mock_state_path.clone());
	let mut pull = Command::new(get_binary_path());
	pull.args(["--mock", "pull", "o/r"]).envs(crate::common::BINARY_ENV).envs(ctx.xdg.env_vars());
	pull.env(concat!("tedi", "_GITHUB_TOKEN"), "test_token").env(ENV_MOCK_STATE, &ctx.mock_state_path);
	move || {
		let mut state: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&state_path).unwrap()).unwrap();
		let held = state["milestones"].as_array_mut().unwrap();
		held.retain(|m| m["number"] != 7);
		held.push(milestone.clone());
		std::fs::write(&state_path, state.to_string()).unwrap();
		let out = pull.output().unwrap();
		assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
		std::fs::write(edit_path, serde_json::json!({ "milestones": [milestone] }).to_string()).unwrap(); // the binary in the editor sees it too
	}
}

/// A pull landing while a sprint is open in the editor: what it brought is no deletion of the user's, nor is the edit undone.
#[rstest::rstest]
#[case::gained("- https://github.com/o/r/issues/10\n- https://github.com/o/r/issues/11", "[10, 11, 12]")]
#[case::dropped("nothing left", "[12]")]
#[tokio::test]
async fn test_pull_while_a_sprint_is_open_loses_nothing(#[case] remote: &'static str, #[case] expected: &str) {
	let ctx = TestContext::build();
	for n in [11, 12] {
		ctx.remote(
			&parse_virtual(&format!("- [ ] Issue {n} <!-- @mock_user https://github.com/o/r/issues/{n} -->\n  body\n")),
			Some(Seed::new(-100)),
		);
	}
	seed_sprint(&ctx, ISSUE_10, ISSUE_10, -100, "2099-01-01T00:00:00Z").await;

	let land = pull_midway(&ctx, remote);
	let edit = Box::new(move |tmp: &Path| {
		land();
		let c = std::fs::read_to_string(tmp).unwrap();
		std::fs::write(tmp, format!("{c}\n- https://github.com/o/r/issues/12\n")).unwrap();
	}) as EditFn;
	let out = ctx.milestone_client_edit(&["--mock", "sprints", "edit", "1d"], None, Some(edit));
	assert!(out.status.success(), "stderr: {}", out.stderr);

	let numbers = |text: &str| {
		let mut all: Vec<u64> = text
			.match_indices("issues/")
			.map(|(i, m)| text[i + m.len()..].split(|c: char| !c.is_ascii_digit()).next().unwrap().parse().unwrap())
			.collect();
		all.sort_unstable();
		format!("{all:?}")
	};
	assert_eq!(numbers(&ctx.stored_milestone("o/r", 7)), expected);
	assert_eq!(numbers(&ctx.remote_milestones()), expected);
}

/// A milestone inlined in a sprint and left as it opened reverts nothing a pull brought it meanwhile.
#[tokio::test]
async fn test_pull_of_an_untouched_inlined_milestone_stands() {
	let ctx = TestContext::build();
	for n in [11, 12] {
		ctx.remote(
			&parse_virtual(&format!("- [ ] Issue {n} <!-- @mock_user https://github.com/o/r/issues/{n} -->\n  body\n")),
			Some(Seed::new(-100)),
		);
	}
	ctx.remote_milestone("o/r", 7, "big_feature", "- https://github.com/o/r/issues/11", &[]);
	ctx.remote_milestone("o/r", 8, "1d", "- https://github.com/o/r/milestone/7", &[]);
	ctx.xdg.write_config("config.toml", "github_token = \"test_token\"\n\n[milestones]\nurl = \"o/r\"\n");

	let land = pull_midway(&ctx, "- https://github.com/o/r/issues/11\n- https://github.com/o/r/issues/12");
	let edit = Box::new(move |tmp: &Path| {
		land();
		let c = std::fs::read_to_string(tmp).unwrap();
		std::fs::write(tmp, format!("typed meanwhile\n\n{c}\n")).unwrap();
	}) as EditFn;
	let out = ctx.milestone_client_edit(&["--mock", "sprints", "edit", "1d"], None, Some(edit));
	assert!(out.status.success(), "stderr: {}", out.stderr);
	insta::assert_snapshot!(format!("{}---\n{}", ctx.stored_milestone("o/r", 7), ctx.stored_milestone("o/r", 8)), @"
	- https://github.com/o/r/issues/11
	- https://github.com/o/r/issues/12
	---
	typed meanwhile

	- https://github.com/o/r/milestone/7
	");
}

/// Only a sprint holds a sprint, and only a Bottlenecks one, never round; what an edit didn't add stands.
#[tokio::test]
async fn test_what_may_hold_a_sprint() {
	let ctx = TestContext::build();
	let url = |n: u64| format!("- https://github.com/o/r/milestone/{n}");
	ctx.store_milestone("https://github.com/o/r/milestone/1", "1d", false, "");
	let (orgs, others) = ("https://github.com/o/.github/milestone/2", "https://github.com/p/.github/milestone/2");
	ctx.store_milestone(orgs, "Bottlenecks", false, "");
	ctx.store_milestone("https://github.com/o/r/milestone/3", "2w", false, &url(5)); // as pulled
	ctx.store_milestone("https://github.com/o/r/milestone/4", "v1", false, "");
	ctx.store_milestone("https://github.com/o/r/milestone/5", "1Q", false, "");
	ctx.store_milestone(others, "Bottlenecks", false, &format!("- {orgs}"));
	ctx.xdg.write_config("config.toml", "github_token = \"test_token\"\n\n[milestones]\nurl = \"o/r\"\n");
	let edit = |sprint: &str, line: String| {
		let mut cmd = Command::new(get_binary_path());
		cmd.args(["--mock", "--offline", "sprints", "edit", sprint]);
		let edit = Box::new(move |tmp: &Path| {
			let c = std::fs::read_to_string(tmp).unwrap();
			std::fs::write(tmp, format!("{c}\n{line}\n")).unwrap();
		}) as EditFn;
		ctx.drive_editor_session(cmd, Some(edit)).status.success()
	};
	assert!(edit("1d", format!("- {orgs}")), "a planning sprint holds Bottlenecks");
	assert!(edit("1d", url(4)), "and any other milestone");
	assert!(!edit("1d", url(5)), "but no planning one");
	assert!(edit("2w", url(4)), "held before this edit, the 1Q in it stands");
	assert!(!edit("bottlenecks", url(1)), "nothing holds a planning sprint");
	assert!(!edit("bottlenecks", format!("- {orgs}")), "itself");
	assert!(!edit("bottlenecks", format!("- {others}")), "it holds it already");
	assert!(edit("bottlenecks", url(4)));
	assert_eq!(ctx.stored_milestone("o/.github", 2).trim_end(), url(4));
}

/// Bottlenecks pulled holding each other: the search over all they reach ends.
#[tokio::test]
async fn test_selection_walks_no_cycle_round() {
	let ctx = TestContext::build();
	let vi = parse_virtual("- [ ] Deep <!-- @mock_user https://github.com/o/r/issues/20 -->\n\n  # Blockers\n  - dig\n");
	ctx.local(&vi, Some(Seed::new(0))).await;
	ctx.store_milestone("https://github.com/o/.github/milestone/2", "Bottlenecks", false, "- https://github.com/p/.github/milestone/2");
	ctx.store_milestone(
		"https://github.com/p/.github/milestone/2",
		"Bottlenecks",
		false,
		"- https://github.com/o/.github/milestone/2\n- https://github.com/o/r/issues/20",
	);
	ctx.focus_sprint("", &[]);
	let out = ctx.run(&["--offline", "sprints", "select", "-e", "Deep"]);
	assert!(out.status.success(), "stderr: {}", out.stderr);
	assert!(out.stdout.contains("Selected: o/r#20"), "stdout: {}", out.stdout);
}

/// `--up`/`--down` walk the sprint, then what `selected.md` holds at its bucket or further on; the rest of it and the
/// Bottlenecks are a pattern away.
#[tokio::test]
async fn test_select_walks_the_sprint_and_what_is_picked_up() {
	let ctx = TestContext::build();
	for n in [10, 11, 12, 13, 14] {
		let vi = parse_virtual(&format!("- [ ] Issue {n} <!-- @mock_user https://github.com/o/r/issues/{n} -->\n\n  # Blockers\n  - task {n}\n"));
		ctx.local(&vi, Some(Seed::new(0))).await;
	}
	let link = |n: u64| format!("https://github.com/o/r/issues/{n}");
	ctx.focus_sprint(&format!("- {}\n", link(10)), &[]);
	ctx.store_milestone("https://github.com/o/.github/milestone/2", "Bottlenecks", false, &format!("- {}", link(14)));
	let buckets = ["triage", "selected", "in_progress"].map(|name| serde_json::json!({ "name": name, "on_enter": [], "buckets": [] }));
	let answer = serde_json::json!({
		"workflow": "kanban",
		"tree": { "intake": "triage", "buckets": buckets, "rules": [] },
		"bucket": "selected",
		"placed": [[link(11), "selected"], [link(12), "in_progress"], [link(13), "triage"]],
	});
	let dir = ctx.xdg.data_dir().join("issues/__milestones__/o/sprints");
	std::fs::write(dir.join(".selected.json"), answer.to_string()).unwrap();
	std::fs::write(dir.join("selected.md"), format!("- {}\n\n# in_progress\n- {}\n\n# triage\n- {}\n", link(11), link(12), link(13))).unwrap();

	let step = |args: &[&str]| {
		let out = ctx.run(&[&["--offline", "sprints", "select"], args].concat());
		assert!(out.status.success(), "{args:?}: {}", out.stderr);
		out.stdout.lines().find_map(|l| l.strip_prefix("Selected: ")).expect("says where it landed").to_string()
	};
	let landed: Vec<String> = [&["--down"][..], &["--down"], &["--down"], &["--up"], &["-e", "Issue 13"], &["-e", "Issue 14"], &["--top"]]
		.into_iter()
		.map(step)
		.collect();
	assert_eq!(landed, ["o/r#11", "o/r#12", "o/r#10", "o/r#12", "o/r#13", "o/r#14", "o/r#10"]);
}
