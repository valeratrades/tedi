//! Shared test infrastructure for integration tests.
//!
//! Provides `TestContext` - a unified test context that handles:
//! - XDG directory setup with proper environment variables
//! - Running commands against the compiled binary
//! - Mock state management for Github API simulation
//! - Named pipe communication for editor simulation
//!
//! # Example
//!
//! ```ignore
//! let ctx = TestContext::build("");
//!
//! // Or with fixtures:
//! let ctx = TestContext::build(r#"
//!     //- /data/blockers/test.md
//!     - task 1
//! "#);
//!
//! let out = ctx.run(&["blocker", "list"]);
//! assert!(out.status.success());
//! ```

pub const ENV_MOCK_CALL_LOG: &str = concat!("tedi", "_MOCK_CALL_LOG");
pub const USER: &str = "mock_user";
/// Every spawned binary runs on these, whatever the developer's shell holds.
pub const BINARY_ENV: [(&str, &str); 3] = [("__IS_INTEGRATION_TEST", "1"), ("WAKETIME", "07:10"), ("DAY_SECTION_BORDERS", "0.2:8.5:16")];
/// Global CLI flags that must appear before the subcommand.
const GLOBAL_FLAGS: &[&str] = &["--offline", "--sync-on-exit", "--mock", "-v", "--verbose", "-q", "--quiet"];
/// Environment variable names derived from package name
const ENV_GITHUB_TOKEN: &str = concat!("tedi", "_GITHUB_TOKEN");
const ENV_MOCK_STATE: &str = concat!("tedi", "_MOCK_STATE");
const ENV_MOCK_PIPE: &str = concat!("tedi", "_MOCK_PIPE");

/// Base timestamp: 2001-09-11 12:00:00 UTC (midday).
const BASE_TIMESTAMP_SECS: i64 = 1000209600;
/// 12 hours in seconds - the range for randomization.
const HALF_DAY_SECS: i64 = 12 * 60 * 60;
/// Default owner for test issues without a link
const DEFAULT_OWNER: &str = "owner";
/// Default repo for test issues without a link
const DEFAULT_REPO: &str = "repo";
/// Default issue number for test issues without a link
const DEFAULT_NUMBER: u64 = 1;
const OWNER: &str = "o";
const REPO: &str = "r";

impl Seed {
	pub fn new(value: i64) -> Self {
		assert!((-100..=100).contains(&value), "seed must be in range -100..=100, got {value}");
		Self(value)
	}
}

impl From<i8> for Seed {
	fn from(value: i8) -> Self {
		Self(value as i64)
	}
}

impl TestContext {
	/// Create a new test context from a fixture string with git initialized.
	///
	/// Files in the fixture should use XDG category prefixes:
	/// - `/data/blockers/test.md` → `XDG_DATA_HOME/todo/blockers/test.md`
	/// - `/cache/current.txt` → `XDG_CACHE_HOME/todo/current.txt`
	/// - `/state/db.json` → `XDG_STATE_HOME/todo/db.json`
	///
	/// # Example
	///
	/// ```ignore
	/// let ctx = TestContext::build_with_preexisting_state_unsafe(r#"
	///     //- /data/blockers/test.md
	///     # Project
	///     - task 1
	/// "#);
	/// ```
	pub fn build() -> Self {
		Self::build_with_preexisting_state_unsafe("")
	}

	/// when using this, it's very easy to mismatch the input from what the latest version of actual Issue parsing/rendering would have had encoded. Prefer using Issue-based methods for setting state, like [local](Self::local), [remote](Self::remote), [context](Self::consensus)
	pub fn build_with_preexisting_state_unsafe(fixture_str: &str) -> Self {
		let fixture = Fixture::parse(fixture_str);
		let xdg = Xdg::new(fixture.write_to_tempdir(), "tedi");

		let mock_state_path = xdg.inner.root.join("mock_state.json");
		let pipe_path = xdg.inner.create_pipe("editor_pipe");

		// Set overrides so all library calls use our temp dir
		tedi_task_operations::mocks::set_issues_dir(xdg.data_dir().join("issues"));
		tedi_task_operations::current_user::set(USER.to_string());

		let ctx = Self {
			xdg,
			mock_state_path,
			pipe_path,
			is_virtual_repo: false,
		};
		ctx.init_git();
		ctx
	}

	pub fn virtual_repo(mut self) -> Self {
		self.is_virtual_repo = true;
		self
	}

	/// Every mock GitHub call of the run, one per line, as it happens.
	pub fn call_log_path(&self) -> PathBuf {
		self.xdg.inner.root.join("mock_calls.log")
	}

	pub fn github_calls(&self) -> Vec<String> {
		match std::fs::read_to_string(self.call_log_path()) {
			Ok(log) => log.lines().map(str::to_string).collect(),
			Err(e) if e.kind() == std::io::ErrorKind::NotFound => Vec::new(),
			Err(e) => panic!("{e}"),
		}
	}

	/// Run a command with proper XDG environment.
	///
	/// Used in cases where we don't have to simulate additional user input. If you're testing `open` command, you probably want to run it through [open builder](Self::open)
	pub fn run(&self, args: &[&str]) -> RunOutput {
		self.run_with_env(args, &[])
	}

	pub fn run_with_env(&self, args: &[&str], env: &[(&str, &str)]) -> RunOutput {
		let mut cmd = Command::new(get_binary_path());
		cmd.args(args);
		cmd.envs(env.iter().copied());
		cmd.envs(BINARY_ENV);
		cmd.env("EDITOR", "true"); // an unmocked editor exits untouched instead of hanging the suite
		cmd.env(ENV_GITHUB_TOKEN, "test_token");
		for (key, value) in self.xdg.env_vars() {
			cmd.env(key, value);
		}
		cmd.env(ENV_MOCK_STATE, &self.mock_state_path);
		cmd.env(ENV_MOCK_CALL_LOG, self.call_log_path());
		let output = cmd.output().unwrap();
		RunOutput {
			status: output.status,
			stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
			stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
		}
	}

	/// Run a command that ends up in the mock editor (e.g. `sprints selected open`),
	/// signaling the editor pipe with no edit made once the binary is parked in it.
	pub fn run_with_editor(&self, args: &[&str]) -> RunOutput {
		self.set_issues_dir_override();
		let mut cmd = Command::new(get_binary_path());
		cmd.args(args);
		cmd.envs(BINARY_ENV);
		cmd.env("EDITOR", "true"); // an unmocked editor exits untouched instead of hanging the suite
		cmd.env(ENV_GITHUB_TOKEN, "test_token");
		for (key, value) in self.xdg.env_vars() {
			cmd.env(key, value);
		}
		cmd.env(ENV_MOCK_STATE, &self.mock_state_path);
		cmd.env(ENV_MOCK_PIPE, &self.pipe_path);
		cmd.stdout(std::process::Stdio::piped());
		cmd.stderr(std::process::Stdio::piped());

		let mut child = cmd.spawn().unwrap();
		let mut stdout = child.stdout.take().unwrap();
		let mut stderr = child.stderr.take().unwrap();
		set_nonblocking(&stdout);
		set_nonblocking(&stderr);
		let mut stdout_buf = Vec::new();
		let mut stderr_buf = Vec::new();

		// A non-blocking write-open of the FIFO succeeds only once the binary is parked in
		// `read()` — signal then, so we never race the editor flow.
		let mut signaled = false;
		while child.try_wait().unwrap().is_none() {
			drain_pipe(&mut stdout, &mut stdout_buf);
			drain_pipe(&mut stderr, &mut stderr_buf);
			if !signaled {
				use std::os::unix::fs::OpenOptionsExt;
				if let Ok(mut pipe) = std::fs::OpenOptions::new().write(true).custom_flags(libc::O_NONBLOCK).open(&self.pipe_path)
					&& pipe.write_all(b"x").is_ok()
				{
					signaled = true;
				}
			}
			std::thread::sleep(std::time::Duration::from_millis(10));
		}

		let status = child.wait().unwrap();
		drain_pipe(&mut stdout, &mut stdout_buf);
		drain_pipe(&mut stderr, &mut stderr_buf);
		RunOutput {
			status,
			stdout: String::from_utf8_lossy(&stdout_buf).into_owned(),
			stderr: String::from_utf8_lossy(&stderr_buf).into_owned(),
		}
	}

	/// Create an OpenBuilder for running the `open` command with an Issue reference.
	///
	/// Takes an `&Issue` and uses `IssueIndex::from(issue).to_string()` as the selector
	/// pattern passed to the CLI. This is the correct way to identify issues without
	/// relying on absolute paths.
	pub fn open_issue<'a>(&'a self, issue: &'a Issue) -> OpenBuilder<'a> {
		OpenBuilder {
			ctx: self,
			target: BuilderTarget::Issue(issue),
			extra_args: Vec::new(),
			edit_op: None,
			ghost_edit: false,
		}
	}

	/// Create an OpenBuilder for running the `open` command with a Github URL.
	pub fn open_url(&self, repo_info: tedi_task_operations::RepoInfo, number: u64) -> OpenBuilder<'_> {
		let url = format!("https://github.com/{}/{}/issues/{number}", repo_info.owner().expect("github project"), repo_info.repo());
		OpenBuilder {
			ctx: self,
			target: BuilderTarget::Url(url),
			extra_args: Vec::new(),
			edit_op: None,
			ghost_edit: false,
		}
	}

	/// Create an OpenBuilder for running the `open --touch` command.
	pub fn open_touch(&self, pattern: &str) -> OpenBuilder<'_> {
		OpenBuilder {
			ctx: self,
			target: BuilderTarget::Touch(pattern.to_string()),
			extra_args: Vec::new(),
			edit_op: None,
			ghost_edit: false,
		}
	}

	/// Set up mock Github to return an issue.
	///
	/// The issue parameter should be a serde_json::Value representing the mock state.
	fn setup_mock_state(&self, state: &serde_json::Value) {
		std::fs::write(&self.mock_state_path, serde_json::to_string_pretty(state).unwrap()).unwrap();
	}

	/// Initialize git in the issues directory.
	pub fn init_git(&self) -> Git {
		let git = Git::init(self.xdg.data_dir().join("issues"));
		// Use diff3 conflict style for consistent snapshots across environments
		git.run(&["config", "merge.conflictStyle", "diff3"]).expect("git config merge.conflictStyle failed");
		git
	}

	/// Set up mock Github API from VirtualIssue. Uses defaults: owner="o", repo="r", user="mock_user".
	/// Handles sub-issues automatically.
	/// Panics if same (owner, repo, number) is submitted twice.
	///
	/// If `seed` is provided, timestamps are generated from it for the mock response.
	pub fn remote(&self, issue: &tedi_task_operations::VirtualIssue, seed: Option<Seed>) -> Issue {
		self.remote_in((OWNER, REPO).into(), issue, seed)
	}

	/// [`remote`](Self::remote), seeded in `repo` instead of the default one.
	pub fn remote_in(&self, repo: tedi_task_operations::RepoInfo, issue: &tedi_task_operations::VirtualIssue, seed: Option<Seed>) -> Issue {
		let issue = with_timestamps_in(repo, issue, seed, self.is_virtual_repo);
		let (owner, repo, number) = extract_issue_coords(&issue);

		with_state(self, |state| {
			// add_issue_recursive handles its own dedup tracking in remote_issue_ids
			assert!(
				!state.remote_issue_ids.contains(&(owner.clone(), repo.clone(), number)),
				"remote() called twice for same issue: {owner}/{repo}#{number}"
			);
			add_issue_recursive(
				state,
				tedi_task_operations::RepoInfo::new(&owner, &repo),
				number,
				None,
				&issue,
				issue.identity.as_linked().map(|m| &m.timestamps),
			);
		});

		self.rebuild_mock_state();
		issue
	}

	/// Github holds `blocked` as blocked by `blocker`, linked at the time `at` seeds.
	pub fn remote_blocked_by(&self, blocked: &tedi_task_operations::IssueLink, blocker: &tedi_task_operations::IssueLink, at: Option<Seed>) {
		with_state(self, |state| {
			state
				.remote_dependencies
				.push((blocked.clone(), blocker.clone(), at.map(|seed| timestamp_for_field(seed, DESCRIPTION_FIELD_INDEX))))
		});
		self.rebuild_mock_state();
	}

	/// Github drops the `blocked` ← `blocker` link seeded by [`remote_blocked_by`](Self::remote_blocked_by), at the time `at` seeds.
	pub fn remote_unblock(&self, blocked: &tedi_task_operations::IssueLink, blocker: &tedi_task_operations::IssueLink, at: Seed) {
		with_state(self, |state| {
			let before = state.remote_dependencies.len();
			state.remote_dependencies.retain(|(b, r, _)| !(b == blocked && r == blocker));
			assert_eq!(state.remote_dependencies.len() + 1, before, "seed the link with remote_blocked_by() first");
			state.remote_unlinked.push((blocked.clone(), blocker.clone(), timestamp_for_field(at, DESCRIPTION_FIELD_INDEX)));
		});
		self.rebuild_mock_state();
	}

	/// The labels Github has defined in `owner/repo`.
	pub fn remote_labels(&self, owner: &str, repo: &str, names: &[&str]) {
		with_state(self, |s| {
			s.remote_labels.push((owner.to_string(), repo.to_string(), names.iter().map(|n| n.to_string()).collect()))
		});
		self.rebuild_mock_state();
	}

	/// Github holds an open milestone in `repo`, its issues `assigned`, replacing one of its number.
	pub fn remote_milestone(&self, repo: &str, number: u64, title: &str, description: &str, assigned: &[u64]) {
		with_state(self, |s| {
			s.remote_milestones.retain(|(r, n, ..)| !(r == repo && *n == number));
			s.remote_milestones
				.push((repo.to_string(), number, title.to_string(), description.to_string(), assigned.to_vec()));
		});
		self.rebuild_mock_state();
	}

	/// Github redirects `old`'s repos to `new`, as it does a renamed owner's.
	pub fn remote_renamed(&self, old: &str, new: &str) {
		with_state(self, |s| s.remote_renames.push((old.to_string(), new.to_string())));
		self.rebuild_mock_state();
	}

	/// A milestone stored here, open unless `closed`.
	pub fn store_milestone(&self, url: &str, title: &str, closed: bool, body: &str) {
		use tedi_task_operations::local::{FsReader, Local};

		self.set_issues_dir_override();
		let link = tedi_task_operations::MilestoneLink::parse(url).unwrap();
		let repo = link.repo_info();
		let file = Local::milestone_file_path(repo, link.number(), title);
		std::fs::create_dir_all(file.parent().unwrap()).unwrap();
		std::fs::write(&file, format!("{}\n", body.trim_end())).unwrap();
		let mut meta = serde_json::to_value(Local::load_milestone_project_meta(repo, &FsReader)).unwrap();
		meta["milestones"][link.number().to_string()] = serde_json::json!({ "title": title, "state": if closed { "Closed" } else { "Open" } });
		std::fs::write(Local::milestone_project_dir(repo).join(".meta.json"), meta.to_string()).unwrap();
	}

	/// `1d` of `o/sprints` stored and focused, its selection at `path`.
	pub fn focus_sprint(&self, body: &str, path: &[&str]) {
		let url = "https://github.com/o/sprints/milestone/1";
		self.store_milestone(url, "1d", false, body);
		let paths = if path.is_empty() { serde_json::json!({}) } else { serde_json::json!({ "1d": path }) };
		self.xdg.write_cache("sprints_selection.json", &serde_json::json!({ "paths": paths, "sprint": url }).to_string());
	}

	/// GitHub knows `tokens`: each `(token, login, repos it sees)`, in the place of those it knew. Seed issues first.
	pub fn remote_tokens(&self, tokens: &[(&str, &str, &[&str])]) {
		let mut state: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&self.mock_state_path).unwrap()).unwrap();
		state["tokens"] = tokens
			.iter()
			.map(|(token, login, repos)| (token.to_string(), serde_json::json!({ "login": login, "repos": repos })))
			.collect::<serde_json::Map<_, _>>()
			.into();
		std::fs::write(&self.mock_state_path, state.to_string()).unwrap();
	}

	/// What the mock Github holds by now, its milestones alone: `owner/repo#number title [assigned issues]`, then the description.
	pub fn remote_milestones(&self) -> String {
		let state: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&self.mock_state_path).unwrap()).unwrap();
		let mut lines: Vec<String> = state["milestones"]
			.as_array()
			.unwrap()
			.iter()
			.map(|m| {
				let mut assigned: Vec<u64> = state["issues"]
					.as_array()
					.unwrap()
					.iter()
					.filter(|i| i["owner"] == m["owner"] && i["repo"] == m["repo"] && i["milestone"] == m["number"])
					.map(|i| i["number"].as_u64().unwrap())
					.collect();
				assigned.sort_unstable();
				format!(
					"{}/{}#{} {} {assigned:?}\n{}",
					m["owner"].as_str().unwrap(),
					m["repo"].as_str().unwrap(),
					m["number"],
					m["title"].as_str().unwrap(),
					m["description"].as_str().unwrap()
				)
			})
			.collect();
		lines.sort();
		lines.join("\n")
	}

	/// Github's `owner/repo` gains a commit by `author` setting `path` to `content`, an hour after the one before.
	pub fn remote_file_commit(&self, repo: &str, path: &str, author: &str, content: &str) {
		with_state(self, |s| {
			let at = jiff::Timestamp::from_second(BASE_TIMESTAMP_SECS + 3600 * s.remote_file_commits.len() as i64).unwrap();
			s.remote_file_commits.push((repo.to_string(), path.to_string(), author.to_string(), at, content.to_string()));
		});
		self.rebuild_mock_state();
	}

	/// The pull requests `propose_file` opened, oldest first.
	pub fn remote_proposals(&self) -> Vec<tedi_task_operations::github::FileProposal> {
		#[derive(serde::Deserialize)]
		struct State {
			#[serde(default)] // a mock that never proposed writes none
			proposals: Vec<Proposal>,
		}
		#[derive(serde::Deserialize)]
		struct Proposal {
			proposal: tedi_task_operations::github::FileProposal,
		}
		let state: State = serde_json::from_str(&std::fs::read_to_string(&self.mock_state_path).unwrap()).unwrap();
		state.proposals.into_iter().map(|p| p.proposal).collect()
	}

	/// Commits in the store's git history: one per consensus advance.
	pub fn git_commit_count(&self) -> usize {
		let out = Command::new("git")
			.arg("-C")
			.arg(self.xdg.data_dir().join("issues"))
			.args(["rev-list", "--count", "HEAD"])
			.output()
			.unwrap();
		String::from_utf8(out.stdout).unwrap().trim().parse().unwrap()
	}

	/// Where a clash on `repo#number` waits for resolution.
	pub fn conflict_file(&self, repo: tedi_task_operations::RepoInfo, number: u64) -> PathBuf {
		self.set_issues_dir_override();
		tedi_task_operations::local::conflict_detect::conflict_path(tedi_task_operations::IssueIndex::with_index(repo, vec![tedi_task_operations::IssueSelector::GitId(number)]))
	}

	/// Github holds `pr` in `repo`, replacing one of its number.
	pub fn remote_pull_request(&self, repo: tedi_task_operations::RepoInfo, pr: tedi_core::PullRequest) {
		let (owner, name) = (repo.owner().expect("github project").to_string(), repo.repo().to_string());
		with_state(self, |s| {
			s.remote_pull_requests.retain(|(o, r, held)| !(*o == owner && *r == name && held.number == pr.number));
			s.remote_pull_requests.push((owner, name, pr));
		});
		self.rebuild_mock_state();
	}

	/// Github holds a pull request referencing `issue`.
	pub fn remote_pr(&self, issue: &Issue, url: &str, state: &str) {
		let link = issue.identity.link().expect("seed a linked issue").clone();
		with_state(self, |s| s.remote_prs.push((link, url.to_string(), state.to_string())));
		self.rebuild_mock_state();
	}

	/// Overwrite a seeded issue's Github body verbatim — for bodies our own renderer would never
	/// produce, because a human typed them into the Github UI.
	pub fn set_remote_body(&self, repo_info: tedi_task_operations::RepoInfo, number: u64, body: &str) {
		let (owner, repo) = (repo_info.owner().expect("github project").to_string(), repo_info.repo().to_string());
		with_state(self, |state| {
			let issue = state
				.remote_issues
				.iter_mut()
				.find(|i| i.owner == owner && i.repo == repo && i.number == number)
				.expect("seed the issue with remote() first");
			issue.body = body.to_string();
		});
		self.rebuild_mock_state();
	}

	/// Overwrite a seeded issue's Github title verbatim — Github accepts titles our model can't hold.
	pub fn set_remote_title(&self, repo_info: tedi_task_operations::RepoInfo, number: u64, title: &str) {
		let (owner, repo) = (repo_info.owner().expect("github project").to_string(), repo_info.repo().to_string());
		with_state(self, |state| {
			let issue = state
				.remote_issues
				.iter_mut()
				.find(|i| i.owner == owner && i.repo == repo && i.number == number)
				.expect("seed the issue with remote() first");
			issue.title = title.to_string();
		});
		self.rebuild_mock_state();
	}

	/// Write issue to local filesystem (uncommitted). Uses defaults: owner="o", repo="r", user="mock_user".
	///
	/// If `seed` is provided, timestamps are generated from it and written to `.meta.json`.
	pub async fn local(&self, issue: &tedi_task_operations::VirtualIssue, seed: Option<Seed>) -> Issue {
		let mut issue = with_timestamps(issue, seed, self.is_virtual_repo);
		let (owner, repo, number) = extract_issue_coords(&issue);
		with_state(self, |state| assert!(state.local_issues.insert((owner, repo, number)), "local() called twice for same issue"));
		self.sink_local(&mut issue, seed).await;
		issue
	}

	/// Write issue and commit to git as consensus state. Uses defaults: owner="o", repo="r", user="mock_user".
	/// Panics if same (owner, repo, number) is submitted twice.
	///
	/// If `seed` is provided, timestamps are generated from it and written to `.meta.json`.
	pub async fn consensus(&self, issue: &tedi_task_operations::VirtualIssue, seed: Option<Seed>) -> Issue {
		self.consensus_in((OWNER, REPO).into(), issue, seed).await
	}

	/// [`consensus`](Self::consensus), stored in `repo` instead of the default one.
	pub async fn consensus_in(&self, repo: tedi_task_operations::RepoInfo, issue: &tedi_task_operations::VirtualIssue, seed: Option<Seed>) -> Issue {
		let mut issue = with_timestamps_in(repo, issue, seed, self.is_virtual_repo);
		let (owner, repo, number) = extract_issue_coords(&issue);
		with_state(self, |state| {
			assert!(state.consensus_issues.insert((owner, repo, number)), "consensus() called twice for same issue")
		});
		self.init_git();
		self.sink_local(&mut issue, seed).await;
		let store = tedi_task_operations::local::lock_store().await.expect("the store lock is free in setup");
		<Issue as Sink<Consensus>>::sink(&mut issue, None).await.expect("consensus sink failed");
		drop(store);
		issue
	}

	/// Set the issues directory override for `Local::issues_dir()`.
	///
	/// Uses the thread_local mock mechanism to isolate test filesystem state.
	/// This is preferred over `set_xdg_env` as it doesn't modify global process env vars.
	pub(crate) fn set_issues_dir_override(&self) {
		tedi_task_operations::mocks::set_issues_dir(self.xdg.data_dir().join("issues"));
	}

	async fn sink_local(&self, issue: &mut Issue, seed: Option<Seed>) {
		self.set_issues_dir_override();
		<Issue as Sink<LocalFs>>::sink(issue, None).await.expect("local sink failed");
		if let Some(seed) = seed {
			let (owner, repo, number) = extract_issue_coords(issue);
			let timestamps = timestamps_from_seed(seed);
			let meta = IssueMeta {
				user: Some(USER.to_string()),
				created: None,
				timestamps,
				blocked_by: Vec::new(),
				prs: Vec::new(),
			};
			Local::save_issue_meta(tedi_task_operations::RepoInfo::new(&owner, &repo), number, &meta).expect("save_issue_meta failed");
		}
	}

	fn rebuild_mock_state(&self) {
		with_state(self, |state| {
			let issues: Vec<serde_json::Value> = state
				.remote_issues
				.iter()
				.map(|i| {
					let mut json = serde_json::json!({
						"owner": i.owner,
						"repo": i.repo,
						"number": i.number,
						"title": i.title,
						"body": i.body,
						"state": i.state,
						"owner_login": i.owner_login
					});
					if let Some(reason) = &i.state_reason {
						json["state_reason"] = serde_json::Value::String(reason.clone());
					}
					if let Some(status) = &i.status {
						json["status"] = serde_json::Value::String(status.clone());
					}
					if let Some((_, number, ..)) = state
						.remote_milestones
						.iter()
						.find(|(repo, .., assigned)| *repo == format!("{}/{}", i.owner, i.repo) && assigned.contains(&i.number))
					{
						json["milestone"] = serde_json::json!(number);
					}
					if !i.labels.is_empty() {
						json["labels"] = serde_json::json!(i.labels);
					}
					if !i.assignees.is_empty() {
						json["assignees"] = serde_json::json!(i.assignees);
					}
					// Add timestamps if provided
					if let Some(ts) = &i.timestamps {
						if let Some(t) = ts.title {
							json["title_timestamp"] = serde_json::Value::String(t.to_string());
						}
						if let Some(t) = ts.description {
							json["description_timestamp"] = serde_json::Value::String(t.to_string());
						}
						if let Some(t) = ts.labels {
							json["labels_timestamp"] = serde_json::Value::String(t.to_string());
						}
						if let Some(t) = ts.state {
							json["state_timestamp"] = serde_json::Value::String(t.to_string());
						}
						if let Some(t) = ts.assignees {
							json["assignees_timestamp"] = serde_json::Value::String(t.to_string());
						}
					}
					json
				})
				.collect();

			// Group sub-issue relations by (owner, repo, parent)
			let mut sub_issues_map: std::collections::HashMap<(String, String, u64), Vec<u64>> = std::collections::HashMap::new();
			for rel in &state.remote_sub_issues {
				sub_issues_map.entry((rel.owner.clone(), rel.repo.clone(), rel.parent)).or_default().push(rel.child);
			}

			let sub_issues: Vec<serde_json::Value> = sub_issues_map
				.into_iter()
				.map(|((owner, repo, parent), children)| {
					serde_json::json!({
						"owner": owner,
						"repo": repo,
						"parent": parent,
						"children": children
					})
				})
				.collect();

			let comments: Vec<serde_json::Value> = state
				.remote_comments
				.iter()
				.map(|c| {
					// Use provided timestamp or default to base timestamp
					let ts = c.timestamp.unwrap_or_else(|| jiff::Timestamp::from_second(BASE_TIMESTAMP_SECS).unwrap());
					serde_json::json!({
						"owner": c.owner,
						"repo": c.repo,
						"issue_number": c.issue_number,
						"comment_id": c.comment_id,
						"body": c.body,
						"owner_login": c.owner_login,
						"created_at": ts.to_string(),
						"updated_at": ts.to_string()
					})
				})
				.collect();

			let node = |link: &tedi_task_operations::IssueLink| {
				let project = link.project();
				serde_json::json!({ "owner": project.owner().expect("github project"), "repo": project.repo(), "number": link.number() })
			};
			let dependencies: Vec<serde_json::Value> = state
				.remote_dependencies
				.iter()
				.map(|(blocked, blocker, at)| {
					let mut json = serde_json::json!({ "blocked": node(blocked), "blocker": node(blocker) });
					if let Some(at) = at {
						json["at"] = serde_json::Value::String(at.to_string());
					}
					json
				})
				.collect();

			let unlinked: Vec<serde_json::Value> = state
				.remote_unlinked
				.iter()
				.map(|(blocked, blocker, at)| serde_json::json!({ "blocked": node(blocked), "blocker": node(blocker), "at": at.to_string() }))
				.collect();

			let prs: Vec<serde_json::Value> = state
				.remote_prs
				.iter()
				.map(|(issue, url, pr_state)| serde_json::json!({ "issue": node(issue), "url": url, "state": pr_state }))
				.collect();

			let mut mock_state = serde_json::json!({ "issues": issues });
			if !prs.is_empty() {
				mock_state["prs"] = serde_json::Value::Array(prs);
			}
			if !state.remote_pull_requests.is_empty() {
				mock_state["pull_requests"] = state
					.remote_pull_requests
					.iter()
					.map(|(owner, repo, pr)| serde_json::json!({ "owner": owner, "repo": repo, "pr": pr }))
					.collect();
			}
			if !state.remote_milestones.is_empty() {
				mock_state["milestones"] = state
					.remote_milestones
					.iter()
					.map(|(repo, number, title, description, _)| {
						let (owner, repo) = repo.split_once('/').expect("owner/repo");
						serde_json::json!({ "owner": owner, "repo": repo, "number": number, "title": title, "description": description })
					})
					.collect();
			}
			if !state.remote_renames.is_empty() {
				mock_state["renames"] = state.remote_renames.iter().map(|(old, new)| serde_json::json!({ "old": old, "new": new })).collect();
			}
			if !state.remote_labels.is_empty() {
				mock_state["labels"] = state
					.remote_labels
					.iter()
					.map(|(owner, repo, names)| serde_json::json!({ "owner": owner, "repo": repo, "names": names }))
					.collect();
			}
			if !dependencies.is_empty() {
				mock_state["dependencies"] = serde_json::Value::Array(dependencies);
			}
			if !unlinked.is_empty() {
				mock_state["unlinked"] = serde_json::Value::Array(unlinked);
			}
			if !sub_issues.is_empty() {
				mock_state["sub_issues"] = serde_json::Value::Array(sub_issues);
			}
			if !comments.is_empty() {
				mock_state["comments"] = serde_json::Value::Array(comments);
			}
			let mut files: Vec<serde_json::Value> = Vec::new();
			for (repo, path, author, at, content) in &state.remote_file_commits {
				let (owner, name) = repo.split_once('/').expect("owner/repo");
				let commit = serde_json::json!({ "author": author, "at": at.to_string(), "content": content });
				match files.iter_mut().find(|f| f["owner"] == owner && f["repo"] == name && f["path"] == path.as_str()) {
					Some(file) => file["commits"].as_array_mut().unwrap().push(commit),
					None => files.push(serde_json::json!({ "owner": owner, "repo": name, "path": path, "commits": [commit] })),
				}
			}
			if !files.is_empty() {
				mock_state["files"] = serde_json::Value::Array(files);
			}

			self.setup_mock_state(&mock_state);
		});
	}
}

impl<'a> OpenBuilder<'a> {
	/// Add extra CLI arguments.
	pub fn args(mut self, args: &[&'a str]) -> Self {
		self.extra_args.extend(args);
		self
	}

	/// Edit the file to this issue while "editor is open".
	pub fn edit(mut self, issue: &tedi_task_operations::VirtualIssue) -> Self {
		self.edit_op = Some(EditOperation::FullIssue(Box::new(issue.clone())));
		self
	}

	/// Skip editor and pretend edit was made. Syncs the issue without user interaction.
	pub fn ghost_edit(mut self) -> Self {
		self.ghost_edit = true;
		self
	}

	/// Pause execution when the virtual file is ready for editing.
	///
	/// Returns `(virtual_file_path, continuation)`. The test can:
	/// 1. Read the virtual file at the returned path
	/// 2. Modify it as needed
	/// 3. Call `.resume()` on the continuation to signal completion and get the result
	pub fn break_to_edit(self) -> (PathBuf, PausedEdit) {
		self.ctx.set_issues_dir_override();

		let (global_args, subcommand_args): (Vec<&str>, Vec<&str>) = self.extra_args.into_iter().partition(|arg| GLOBAL_FLAGS.iter().any(|f| arg.starts_with(f)));

		let mut cmd = Command::new(get_binary_path());
		cmd.arg("--mock");
		cmd.args(&global_args);
		cmd.arg("open");
		cmd.args(&subcommand_args);

		match &self.target {
			BuilderTarget::Issue(issue) => {
				let issue_path = tedi_task_operations::local::LocalPath::from(*issue)
					.resolve_parent(tedi_task_operations::local::FsReader)
					.expect("failed to resolve issue parent path")
					.search()
					.expect("failed to find issue file")
					.path();
				cmd.arg(&issue_path);
			}
			BuilderTarget::Url(url) => {
				cmd.arg(url);
			}
			BuilderTarget::Touch(pattern) => {
				cmd.arg("--touch").arg(pattern);
			}
		}

		cmd.envs(BINARY_ENV);
		cmd.env("EDITOR", "true"); // an unmocked editor exits untouched instead of hanging the suite
		cmd.env(ENV_GITHUB_TOKEN, "test_token");
		for (key, value) in self.ctx.xdg.env_vars() {
			cmd.env(key, value);
		}
		cmd.env(ENV_MOCK_STATE, &self.ctx.mock_state_path);
		cmd.env(ENV_MOCK_PIPE, &self.ctx.pipe_path);
		cmd.env(ENV_MOCK_CALL_LOG, self.ctx.call_log_path());
		cmd.stdout(std::process::Stdio::piped());
		cmd.stderr(std::process::Stdio::piped());

		let mut child = cmd.spawn().unwrap();
		let mut stdout = child.stdout.take().unwrap();
		let mut stderr = child.stderr.take().unwrap();
		set_nonblocking(&stdout);
		set_nonblocking(&stderr);
		let (mut stdout_buf, mut stderr_buf) = (Vec::new(), Vec::new());

		let pipe_path = self.ctx.pipe_path.clone();
		let virtual_edit_base = self.ctx.xdg.inner.root.clone();

		// Race-free barrier: `open_file()` opens the FIFO for reading only AFTER the binary has
		// fully written the virtual file. A non-blocking write-open of the FIFO returns ENXIO
		// until a reader is present, then succeeds — at which point the binary is provably parked
		// in `read()` with the file complete. Holding this write end keeps it parked until resume.
		use std::os::unix::fs::OpenOptionsExt;
		let pipe = loop {
			match std::fs::OpenOptions::new().write(true).custom_flags(libc::O_NONBLOCK).open(&pipe_path) {
				Ok(f) => break f,
				Err(e) if e.raw_os_error() == Some(libc::ENXIO) => {} // no reader yet — binary hasn't reached the edit point
				Err(e) => panic!("failed to open editor pipe: {e}"),
			}
			if child.try_wait().unwrap().is_some() {
				panic!("Process exited before reaching the edit point");
			}
			drain_pipe(&mut stdout, &mut stdout_buf); // a full pipe would block the binary short of the edit point
			drain_pipe(&mut stderr, &mut stderr_buf);
			std::thread::sleep(std::time::Duration::from_millis(5));
		};

		let vpath = find_virtual_edit_file(&virtual_edit_base).expect("virtual file must exist once the binary is parked at the edit point");
		(
			vpath,
			PausedEdit {
				child,
				stdout,
				stderr,
				stdout_buf,
				stderr_buf,
				pipe,
			},
		)
	}

	/// Run the command and return RunOutput.
	pub fn run(self) -> RunOutput {
		self.ctx.set_issues_dir_override();

		// Separate global flags from subcommand flags
		let (global_args, subcommand_args): (Vec<&str>, Vec<&str>) = self.extra_args.into_iter().partition(|arg| GLOBAL_FLAGS.iter().any(|f| arg.starts_with(f)));

		let mut cmd = Command::new(get_binary_path());

		// Global flags come first (before subcommand)
		if self.ghost_edit {
			cmd.arg("--mock=ghost-edit");
		} else {
			cmd.arg("--mock");
		}
		cmd.args(&global_args);

		// Then the subcommand
		cmd.arg("open");

		// Then subcommand-specific flags
		cmd.args(&subcommand_args);

		// Then the target
		match &self.target {
			BuilderTarget::Issue(issue) => {
				let issue_path = tedi_task_operations::local::LocalPath::from(*issue)
					.resolve_parent(tedi_task_operations::local::FsReader)
					.expect("failed to resolve issue parent path")
					.search()
					.expect("failed to find issue file")
					.path();
				cmd.arg(&issue_path);
			}
			BuilderTarget::Url(url) => {
				cmd.arg(url);
			}
			BuilderTarget::Touch(pattern) => {
				cmd.arg("--touch").arg(pattern);
			}
		}

		cmd.envs(BINARY_ENV);
		cmd.env("EDITOR", "true"); // an unmocked editor exits untouched instead of hanging the suite
		cmd.env(ENV_GITHUB_TOKEN, "test_token");
		for (key, value) in self.ctx.xdg.env_vars() {
			cmd.env(key, value);
		}
		cmd.env(ENV_MOCK_STATE, &self.ctx.mock_state_path);
		cmd.env(ENV_MOCK_PIPE, &self.ctx.pipe_path);
		cmd.env(ENV_MOCK_CALL_LOG, self.ctx.call_log_path());
		cmd.stdout(std::process::Stdio::piped());
		cmd.stderr(std::process::Stdio::piped());

		let mut child = cmd.spawn().unwrap();

		// Take ownership of stdout/stderr to drain them and prevent pipe buffer deadlock
		let mut stdout = child.stdout.take().unwrap();
		let mut stderr = child.stderr.take().unwrap();
		set_nonblocking(&stdout);
		set_nonblocking(&stderr);
		let mut stdout_buf = Vec::new();
		let mut stderr_buf = Vec::new();

		// Poll for process completion, signaling pipe when it's waiting
		let pipe_path = self.ctx.pipe_path.clone();
		let is_virtual = self.ctx.is_virtual_repo;
		let edit_op = self.edit_op.clone();
		let mut signaled = false;

		while child.try_wait().unwrap().is_none() {
			// Drain pipes to prevent deadlock from full pipe buffers
			drain_pipe(&mut stdout, &mut stdout_buf);
			drain_pipe(&mut stderr, &mut stderr_buf);

			// Process still running
			if !signaled {
				// A non-blocking open of the FIFO for writing only succeeds once the binary holds the
				// read end — which it opens *after* writing the issue file for the editor. That is the
				// only point at which the user's edit can be applied: written any earlier it is either
				// clobbered by that write, or picked up by the pre-open sync as a local divergence the
				// user never made.
				#[cfg(unix)]
				{
					use std::os::unix::fs::OpenOptionsExt;
					if let Ok(mut pipe) = std::fs::OpenOptions::new().write(true).custom_flags(0x800).open(&pipe_path) {
						if let Some(EditOperation::FullIssue(virtual_issue)) = &edit_op {
							let issue = with_timestamps(virtual_issue, None, is_virtual);
							let path = tedi_task_operations::local::LocalPath::from(&issue)
								.resolve_parent(tedi_task_operations::local::FsReader)
								.and_then(|r| r.search())
								.expect("the editor flow writes the issue file before parking on the pipe")
								.path();
							let content = issue.to_string();
							eprintln!("[test:OpenBuilder] submitting user input // writing to {path:?}:\n{content}");
							std::fs::write(&path, &content).unwrap();
						}
						if pipe.write_all(b"x").is_ok() {
							signaled = true;
						}
					}
				}
			}
			std::thread::sleep(std::time::Duration::from_millis(10));
		}

		// Final drain after process exits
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

impl PausedEdit {
	/// Resume execution after modifying the virtual file.
	pub fn resume(mut self) -> RunOutput {
		let (mut stdout_buf, mut stderr_buf) = (self.stdout_buf, self.stderr_buf);

		// Unblock the binary's `read()` via the write end held open since the barrier, then close
		// it (EOF) so the binary never waits on a second byte.
		let mut pipe = self.pipe;
		pipe.write_all(b"x").expect("failed to signal editor pipe");
		drop(pipe);

		while self.child.try_wait().unwrap().is_none() {
			drain_pipe(&mut self.stdout, &mut stdout_buf);
			drain_pipe(&mut self.stderr, &mut stderr_buf);
			std::thread::sleep(std::time::Duration::from_millis(10));
		}

		drain_pipe(&mut self.stdout, &mut stdout_buf);
		drain_pipe(&mut self.stderr, &mut stderr_buf);

		self.child.wait().unwrap();
		RunOutput {
			status: self.child.try_wait().unwrap().unwrap(),
			stdout: String::from_utf8_lossy(&stdout_buf).into_owned(),
			stderr: String::from_utf8_lossy(&stderr_buf).into_owned(),
		}
	}
}

/// Unsafe filesystem operations for tests that genuinely need path-based access.
///
/// **DO NOT USE** unless you are testing filesystem edge cases specifically.
/// Normal tests should use `ctx.open_issue(&issue)` with the proper `Issue` type.
///
/// To use: `use crate::common::are_you_sure::UnsafePathExt;`
pub mod are_you_sure {
	use std::path::{Path, PathBuf};

	use tedi_task_operations::local::{FsReader, LocalPath};

	use super::TestContext;

	/// Extension trait for unsafe path-based operations.
	///
	/// These methods bypass the proper IssueIndex-based addressing and work
	/// directly with filesystem paths. Only use for tests that specifically
	/// need to verify filesystem behavior or edge cases.
	pub trait UnsafePathExt {
		/// Get the flat format path for an issue: `{number}_-_{title}.md`
		///
		/// **Unsafe**: bypasses proper issue addressing. Use only for filesystem tests.
		fn flat_issue_path(&self, repo_info: tedi_task_operations::RepoInfo, number: u64, title: &str) -> PathBuf;

		/// Get the directory format path for an issue: `{number}_-_{title}/__main__.md`
		///
		/// **Unsafe**: bypasses proper issue addressing. Use only for filesystem tests.
		fn dir_issue_path(&self, repo_info: tedi_task_operations::RepoInfo, number: u64, title: &str) -> PathBuf;

		/// Resolve an issue's actual filesystem path after it's been written.
		///
		/// **Unsafe**: uses filesystem search. Prefer working with Issue directly.
		fn resolve_issue_path(&self, issue: &tedi_task_operations::Issue) -> PathBuf;
	}

	impl UnsafePathExt for TestContext {
		fn flat_issue_path(&self, repo_info: tedi_task_operations::RepoInfo, number: u64, title: &str) -> PathBuf {
			let sanitized = title.replace(' ', "_");
			self.xdg
				.data_dir()
				.join(format!("issues/{}/{}/{number}_-_{sanitized}.md", repo_info.owner().expect("github project"), repo_info.repo()))
		}

		fn dir_issue_path(&self, repo_info: tedi_task_operations::RepoInfo, number: u64, title: &str) -> PathBuf {
			let sanitized = title.replace(' ', "_");
			self.xdg.data_dir().join(format!(
				"issues/{}/{}/{number}_-_{sanitized}/__main__.md",
				repo_info.owner().expect("github project"),
				repo_info.repo()
			))
		}

		fn resolve_issue_path(&self, issue: &tedi_task_operations::Issue) -> PathBuf {
			self.set_issues_dir_override();
			LocalPath::from(issue).resolve_parent(FsReader).unwrap().search().unwrap().path()
		}
	}

	/// Read an issue file's contents directly from the filesystem.
	///
	/// **Unsafe**: bypasses proper issue loading. Use only for filesystem verification tests.
	pub fn read_issue_file(path: &Path) -> String {
		std::fs::read_to_string(path).expect("failed to read issue file")
	}

	/// Write content directly to a filesystem path.
	///
	/// **Unsafe**: bypasses virtual edit path. Use only for tests checking filesystem edge cases.
	pub fn write_to_path(path: &Path, content: &str) {
		if let Some(parent) = path.parent() {
			std::fs::create_dir_all(parent).expect("failed to create parent dirs");
		}
		std::fs::write(path, content).expect("failed to write file");
	}
}
mod snapshot;
use std::{
	cell::RefCell,
	collections::HashSet,
	io::{Read, Write},
	os::fd::AsRawFd,
	path::{Path, PathBuf},
	process::{Command, ExitStatus},
};

pub use snapshot::FixtureIssuesExt;
use tedi_task_operations::{
	Issue, IssueTimestamps,
	local::{Consensus, IssueMeta, Local, LocalFs},
	sink::Sink,
};
use v_fixtures::{
	Fixture, FixtureRenderer,
	fs_standards::{git::Git, xdg::Xdg},
};

/// Generate timestamps from a seed value.
///
/// Seed must be in range -100..=100. Each timestamp field gets:
/// 1. A pseudo-random offset in ±12h range (deterministic per seed+index)
/// 2. A deterministic offset based on seed: -100 → -12h, 0 → 0, +100 → +12h
///
/// This means same seed produces same timestamps, but different fields have different
/// random-looking values. Higher seed = newer timestamps = wins in merge conflicts.
///
/// Index mapping for fields:
/// - title: -2
/// - description: -1
/// - labels: 0
/// - comments: 1 (aggregate timestamp for "most recent comment")
const DESCRIPTION_FIELD_INDEX: i64 = -1;

/// Set timestamps on an issue and all its children.
pub fn set_timestamps(issue: &mut Issue, seed: Seed) {
	let timestamps = timestamps_from_seed(seed);
	for (_, node) in issue.iter_mut() {
		node.identity.mut_linked_issue_meta().unwrap().timestamps = timestamps.clone();
	}
}

pub fn timestamps_from_seed(seed: Seed) -> IssueTimestamps {
	IssueTimestamps {
		title: Some(timestamp_for_field(seed, -2)),
		description: Some(timestamp_for_field(seed, DESCRIPTION_FIELD_INDEX)),
		labels: Some(timestamp_for_field(seed, 0)),
		state: Some(timestamp_for_field(seed, 1)),
		assignees: Some(timestamp_for_field(seed, 2)),
		comments: vec![],
	}
}

/// Handle for a paused edit operation. Call `.resume()` to continue execution.
pub struct PausedEdit {
	child: std::process::Child,
	stdout: std::process::ChildStdout,
	stderr: std::process::ChildStderr,
	stdout_buf: Vec<u8>,
	stderr_buf: Vec<u8>,
	/// Held write end of the editor FIFO. Keeping it open parks the binary in `read()`;
	/// `resume()` writes to it to unblock. Opened only once the binary is a confirmed reader.
	pipe: std::fs::File,
}

/// Output from running a command.
pub struct RunOutput {
	pub status: ExitStatus,
	pub stdout: String,
	pub stderr: String,
}

/// Render a fixture with optional error output if the command failed.
pub fn render_fixture(renderer: FixtureRenderer<'_>, output: &RunOutput) -> String {
	let result = renderer.always_show_filepath().render();

	// will only see it if snapshot failed. //Q: how much overhead this has though?
	let s = format!("\n\nBINARY FAILED\nstatus: {}\nstdout:\n{}\nstderr:\n{}", output.status, output.stdout, output.stderr);
	eprintln!("{s}");

	result
}

pub fn parse_virtual(content: &str) -> tedi_task_operations::VirtualIssue {
	tedi_task_operations::VirtualIssue::parse(content, PathBuf::from("test.md")).expect("failed to parse test issue")
}

/// Builder for running the `open` command with various options.
pub struct OpenBuilder<'a> {
	ctx: &'a TestContext,
	target: BuilderTarget<'a>,
	extra_args: Vec<&'a str>,
	edit_op: Option<EditOperation>,
	ghost_edit: bool,
}

/// Unified test context for integration tests.
///
/// Combines functionality from the old `TodoTestContext` and `SyncTestContext`.
/// Handles XDG directory setup, command execution, and optional mock state.
pub struct TestContext {
	/// The Xdg wrapper managing temp directories
	pub xdg: Xdg,
	/// Path to mock Github state file (for sync tests)
	pub mock_state_path: PathBuf,
	/// Path to named pipe for editor simulation (for sync tests)
	pub pipe_path: PathBuf,
	/// encodes whether the repo associated with test context is virtual.
	//DEPENDS: on us hardcoding `repo` across the board. If that's not a case, then having two issue at different repos where only one is virtual is possible. But with current arch it's always the same repo, so can't have two ways about it.
	pub(crate) is_virtual_repo: bool,
}

/// Seed for deterministic timestamp generation. Must be in range -100..=100.
#[derive(Clone, Copy, Debug, Eq, PartialEq, derive_more::Deref, derive_more::DerefMut, derive_more::Display, derive_more::Into)]
pub struct Seed(i64);

/// Every stored issue file, relative to the issues dir.
pub fn issue_tree(ctx: &TestContext) -> String {
	let issues = ctx.xdg.data_dir().join("issues");
	let mut tree: Vec<String> = walkdir::WalkDir::new(&issues)
		.into_iter()
		.map(|e| e.unwrap().path().strip_prefix(&issues).unwrap().display().to_string())
		.filter(|p| (p.ends_with(".md") || p.ends_with(".md.bak")) && !p.starts_with("__milestones__") && !p.starts_with(".git") && !p.starts_with(".conflicts"))
		.collect();
	tree.sort();
	tree.join("\n")
}

/// What target the OpenBuilder opens.
enum BuilderTarget<'a> {
	/// Open by issue reference (derives path from issue)
	Issue(&'a Issue),
	/// Open by Github URL
	Url(String),
	/// Open by touch pattern (--touch flag)
	Touch(String),
}

/// Set a file descriptor to non-blocking mode.
pub(crate) fn set_nonblocking<F: AsRawFd>(f: &F) {
	//SAFETY: don't care if log is overwritten
	unsafe {
		let fd = f.as_raw_fd();
		let flags = libc::fcntl(fd, libc::F_GETFL);
		libc::fcntl(fd, libc::F_SETFL, flags | libc::O_NONBLOCK);
	}
}

/// Drain available data from a non-blocking pipe into a buffer.
pub(crate) fn drain_pipe<R: Read>(pipe: &mut R, buf: &mut Vec<u8>) {
	let mut tmp = [0u8; 4096];
	//LOOP: we're just draining, so if fs is functioning, we will see the `Ok(0)`
	loop {
		match pipe.read(&mut tmp) {
			Ok(0) => break,
			Ok(n) => buf.extend_from_slice(&tmp[..n]),
			Err(e) if e.kind() == std::io::ErrorKind::WouldBlock => break,
			Err(e) => panic!("pipe read error: {e}"),
		}
	}
}

pub(crate) fn get_binary_path() -> PathBuf {
	static BUILT: std::sync::Once = std::sync::Once::new();
	// the profile dir holds `deps/<test>` (cargo's classic layout) or `build/<pkg>/<hash>/out/<test>` (its build-dir layout)
	let exe = std::env::current_exe().unwrap();
	let profile_dir = exe
		.ancestors()
		.find(|a| a.file_name().is_some_and(|n| n == "deps" || n == "build"))
		.and_then(Path::parent)
		.expect("test binaries run from under the profile dir");
	let path = profile_dir.join("tedi");
	// `cargo test` never builds another package's binary; nextest's setup script keeps it fresh locally
	BUILT.call_once(|| {
		if !path.exists() {
			let status = Command::new(env!("CARGO")).args(["build", "-p", "tedi"]).status().expect("cargo is runnable");
			assert!(status.success(), "building the tedi binary failed");
		}
	});
	path
}

/// Type of edit operation for the builder.
#[derive(Clone)]
enum EditOperation {
	/// Edit using a full VirtualIssue (converted to Issue at run time, written to the real file as `Display`)
	FullIssue(Box<tedi_task_operations::VirtualIssue>),
}

/// Find the most recently modified .md file under the virtual edit base path.
fn find_virtual_edit_file(base: &Path) -> Option<PathBuf> {
	if !base.exists() {
		return None;
	}

	let mut best: Option<(PathBuf, std::time::SystemTime)> = None;

	fn walk(dir: &Path, best: &mut Option<(PathBuf, std::time::SystemTime)>) {
		if let Ok(entries) = std::fs::read_dir(dir) {
			for entry in entries.flatten() {
				let path = entry.path();
				if path.is_dir() {
					walk(&path, best);
				} else if path.extension().is_some_and(|e| e == "md")
					&& let Ok(meta) = path.metadata()
					&& let Ok(mtime) = meta.modified()
					&& best.as_ref().map(|(_, t)| mtime > *t).unwrap_or(true)
				{
					*best = Some((path, mtime));
				}
			}
		}
	}

	walk(base, &mut best);
	best.map(|(p, _)| p)
}

// --- Git/issue setup helpers (formerly in git.rs) ---

/// Convert VirtualIssue to Issue by building HollowIssue with timestamps from seed.
/// Uses defaults: owner="o", repo="r", user="mock_user".
pub(crate) fn with_timestamps(virtual_issue: &tedi_task_operations::VirtualIssue, seed: Option<Seed>, is_virtual: bool) -> Issue {
	with_timestamps_in((OWNER, REPO).into(), virtual_issue, seed, is_virtual)
}

fn with_timestamps_in(repo: tedi_task_operations::RepoInfo, virtual_issue: &tedi_task_operations::VirtualIssue, seed: Option<Seed>, is_virtual: bool) -> Issue {
	let timestamps = seed.map(timestamps_from_seed).unwrap_or_default();
	let hollow = build_hollow_from_virtual(repo, virtual_issue, &timestamps);
	let parent_idx = tedi_task_operations::IssueIndex::repo_only(repo);
	Issue::from_combined(hollow, virtual_issue.clone(), parent_idx, is_virtual).expect("test hollow must match virtual")
}

/// Generate a timestamp for a specific field index.
///
/// Combines pseudo-random scatter (from seed+index) with deterministic offset (from seed).
fn timestamp_for_field(seed: Seed, field_index: i64) -> jiff::Timestamp {
	// Pseudo-random scatter: hash seed+index to get a value in ±12h range
	let random_offset = pseudo_random_offset(seed, field_index);

	// Deterministic offset: seed maps linearly to ±12h
	// -100 → -12h, 0 → 0, +100 → +12h
	let deterministic_offset = (*seed * HALF_DAY_SECS).div_euclid(100);

	let total_offset = random_offset + deterministic_offset;
	jiff::Timestamp::from_second(BASE_TIMESTAMP_SECS + total_offset).expect("valid timestamp")
}

/// Simple pseudo-random number generator seeded by seed+index.
/// Returns a value in range [-HALF_DAY_SECS, +HALF_DAY_SECS].
fn pseudo_random_offset(seed: Seed, index: i64) -> i64 {
	// Combine seed and index into a single value, then hash it
	let combined = (*seed as u64).wrapping_mul(31).wrapping_add(index as u64);
	// Simple xorshift-style mixing
	let mut x = combined;
	x ^= x << 13;
	x ^= x >> 7;
	x ^= x << 17;
	// Map to [-HALF_DAY_SECS, +HALF_DAY_SECS]
	let normalized = (x % (2 * HALF_DAY_SECS as u64 + 1)) as i64;
	normalized - HALF_DAY_SECS
}

thread_local! {
	static GIT_STATE: RefCell<std::collections::HashMap<usize, GitState>> = RefCell::new(std::collections::HashMap::new());
}

fn get_ctx_id(ctx: &TestContext) -> usize {
	ctx as *const TestContext as usize
}

fn with_state<F, R>(ctx: &TestContext, f: F) -> R
where
	F: FnOnce(&mut GitState) -> R, {
	GIT_STATE.with(|state| {
		let mut map = state.borrow_mut();
		let id = get_ctx_id(ctx);
		let entry = map.entry(id).or_default();
		f(entry)
	})
}

/// Recursively build HollowIssue tree from VirtualIssue, setting up remote with timestamps.
fn build_hollow_from_virtual(repo: tedi_task_operations::RepoInfo, virtual_issue: &tedi_task_operations::VirtualIssue, timestamps: &IssueTimestamps) -> tedi_task_operations::HollowIssue {
	let remote = match &virtual_issue.selector {
		tedi_task_operations::IssueSelector::GitId(n) => {
			let link = tedi_task_operations::IssueLink::in_project(repo, *n);
			Some(Box::new(tedi_task_operations::LinkedIssueMeta::new(Some(USER.to_string()), link, timestamps.clone(), Vec::new())))
		}
		tedi_task_operations::IssueSelector::Title(_) | tedi_task_operations::IssueSelector::Exact(_) => None,
	};

	let children = virtual_issue
		.children
		.iter()
		.map(|(selector, child)| {
			let child_hollow = build_hollow_from_virtual(repo, child, timestamps);
			(*selector, child_hollow)
		})
		.collect();

	tedi_task_operations::HollowIssue::new(remote, children)
}

/// Extract owner, repo, number from an Issue's identity, with defaults.
/// Uses `issue.identity.link()` from the library, with test-specific fallback defaults
/// for unlinked issues (owner="owner", repo="repo", number=1).
fn extract_issue_coords(issue: &Issue) -> (String, String, u64) {
	if let Some(link) = issue.identity.link() {
		let p = link.project();
		(p.owner().expect("github project").to_string(), p.repo().to_string(), link.number())
	} else {
		(DEFAULT_OWNER.to_string(), DEFAULT_REPO.to_string(), DEFAULT_NUMBER)
	}
}

/// Recursively add an issue and all its children to the mock state.
/// Transforms library `Issue` types into mock JSON state for the test mock server.
fn add_issue_recursive(state: &mut GitState, repo_info: tedi_task_operations::RepoInfo, number: u64, parent_number: Option<u64>, issue: &Issue, timestamps: Option<&IssueTimestamps>) {
	let owner = repo_info.owner().expect("github project");
	let repo = repo_info.repo();
	let key = (owner.to_string(), repo.to_string(), number);

	if state.remote_issue_ids.contains(&key) {
		panic!("remote() would add duplicate issue: {owner}/{repo}#{number}");
	}
	state.remote_issue_ids.insert(key);

	// Add the issue itself
	let issue_owner_login = issue.user().expect("issue identity must have user - use @user format in test fixtures").to_string();
	state.remote_issues.push(MockIssue {
		owner: owner.to_string(),
		repo: repo.to_string(),
		number,
		title: issue.contents.title.clone(),
		body: issue.body().into(),
		state: issue.contents.state.to_github_state().to_string(),
		state_reason: issue.contents.state.to_github_state_reason().map(|s| s.to_string()),
		status: issue.contents.state.to_github_status().map(|s| s.to_string()),
		labels: issue.contents.labels.clone(),
		assignees: issue.contents.assignees.clone(),
		owner_login: issue_owner_login,
		timestamps: timestamps.cloned(),
	});

	// Add sub-issue relation if this is a child
	if let Some(parent) = parent_number {
		state.remote_sub_issues.push(SubIssueRelation {
			owner: owner.to_string(),
			repo: repo.to_string(),
			parent,
			child: number,
		});
	}

	// Extract comments (skip first which is the body)
	// Use the per-comment timestamps from IssueTimestamps if available
	let comment_timestamps = timestamps.map(|ts| &ts.comments);
	for (i, comment) in issue.contents.comments.iter().skip(1).enumerate() {
		if let Some(id) = comment.id() {
			let comment_owner_login = comment.user().expect("comment identity must have user - use @user format in test fixtures").to_string();
			let comment_ts = comment_timestamps.and_then(|ts| ts.get(i).copied());
			state.remote_comments.push(MockComment {
				owner: owner.to_string(),
				repo: repo.to_string(),
				issue_number: number,
				comment_id: id,
				body: comment.body.to_string(),
				owner_login: comment_owner_login,
				timestamp: comment_ts,
			});
		}
	}

	// Recursively add children (they inherit the same timestamps)
	for child in issue.children.values() {
		let child_number = child.git_id().expect("child issue must have number for remote mock state");
		add_issue_recursive(state, repo_info, child_number, Some(number), child, timestamps);
	}
}

/// State tracking for additive operations
#[derive(Default)]
struct GitState {
	/// Track which (owner, repo, number) have been used for local files
	local_issues: HashSet<(String, String, u64)>,
	/// Track which (owner, repo, number) have been used for consensus commits
	consensus_issues: HashSet<(String, String, u64)>,
	/// Accumulated mock remote state
	remote_issues: Vec<MockIssue>,
	remote_sub_issues: Vec<SubIssueRelation>,
	remote_comments: Vec<MockComment>,
	/// (blocked, blocker, linked at)
	remote_dependencies: Vec<(tedi_task_operations::IssueLink, tedi_task_operations::IssueLink, Option<jiff::Timestamp>)>,
	/// (owner, repo, label names)
	remote_labels: Vec<(String, String, Vec<String>)>,
	/// (owner/repo, number, title, description, issues assigned)
	remote_milestones: Vec<(String, u64, String, String, Vec<u64>)>,
	remote_renames: Vec<(String, String)>,
	/// (issue, pr url, `draft` | `open` | `merged` | `closed`)
	remote_prs: Vec<(tedi_task_operations::IssueLink, String, String)>,
	/// (owner, repo, pull request)
	remote_pull_requests: Vec<(String, String, tedi_core::PullRequest)>,
	/// (blocked, blocker, unlinked at)
	remote_unlinked: Vec<(tedi_task_operations::IssueLink, tedi_task_operations::IssueLink, jiff::Timestamp)>,
	/// (owner/repo, path, author, at, content)
	remote_file_commits: Vec<(String, String, String, jiff::Timestamp, String)>,
	/// Track which (owner, repo, number) have been added to remote
	remote_issue_ids: HashSet<(String, String, u64)>,
}

/// Intermediate type for building mock JSON state. Stores owner/repo per-entry
/// because the mock JSON format requires them (unlike library types where they're implicit).
struct MockIssue {
	owner: String,
	repo: String,
	number: u64,
	title: String,
	body: String,
	state: String,
	state_reason: Option<String>,
	status: Option<String>,
	labels: Vec<String>,
	assignees: Vec<String>,
	owner_login: String,
	/// Timestamps for this issue (if provided via seed)
	timestamps: Option<IssueTimestamps>,
}

/// Intermediate type for building mock JSON state. Stores owner/repo/issue_number per-entry
/// because the mock JSON format requires them (unlike library types where they're implicit).
struct MockComment {
	owner: String,
	repo: String,
	issue_number: u64,
	comment_id: u64,
	body: String,
	owner_login: String,
	/// Timestamp for this comment (if provided via seed)
	timestamp: Option<jiff::Timestamp>,
}

struct SubIssueRelation {
	owner: String,
	repo: String,
	parent: u64,
	child: u64,
}
