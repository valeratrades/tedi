//! Sprint operations: expand/refresh a sprint's embedded issues, fold edited issue blocks
//! back into their own files, drive the active sprint's selection (`select`), and the
//! per-selected-issue operations (`selected add/pop/set/list/open/resume/halt`) plus `search`.
//!
//! These are the config-free halves of the sprint command — the bin owns config and CLI dispatch;
//! editing is [`crate::tabs`]'.

use std::{
	collections::HashMap,
	path::{Path, PathBuf},
};

use color_eyre::eyre::{Result, bail, eyre};
use tedi_core::Sprint;
use tedi_utils::search::{Candidate, SearchKind};

use crate::{
	HollowIssue, Issue, IssueIdentity, IssueIndex, IssueLink, LazyIssue, Milestone, MilestoneBody, MilestoneLink, NodeLink, RepoInfo, Status, TaskView, VirtualIssue,
	clockify_tracking::{self, HaltArgs, ResumeArgs},
	github::GithubError,
	local::{Consensus, FsReader, Local, LocalFs},
	open_interactions::{
		BodyWrite, MergeMode, MilestoneModifier, Modifier, Pull, SyncMode, SyncOptions, fetch_and_store_missing, modify_and_sync_issue, modify_and_sync_milestone, pull_issues,
		pull_milestone, unsynced,
	},
	remote::Remote,
	selection::{Landing, Selected, URGENT_KEY},
	sink::Sink,
};

/// Expand shorthand refs and refresh all embedded sections.
///
/// Parses the content into a `TaskView`, resolves bare refs, then renders each issue
/// ref as the issue's fresh `Display`, and each *cached* milestone ref as an inline
/// block (title line + materialized content, its own issue refs expanded the same way —
/// one level, inner milestone refs stay bare links). Uncached milestones stay bare.
///
/// `pull` reconciles every referenced issue with Github first. A view about to be edited must
/// be built from current state — anything typed on top of a superseded body folds back as a
/// deletion of everything Github gained since. A read-only view (`search`) keeps it off.
///
pub async fn expand_and_refresh(mut doc: TaskView, pull: bool) -> Result<Expanded> {
	doc.resolve_bare_refs(None);

	let mut milestones: Vec<Milestone> = Vec::new();
	for link in doc.milestone_links() {
		if milestones.iter().any(|m| *m.link() == link) {
			continue;
		}
		match Local::load_milestone(&link, &FsReader)? {
			Some(milestone) => milestones.push(milestone),
			None => tracing::warn!("milestone {} not stored locally; leaving as bare link (run `sprints get/edit` online to fetch it)", link.as_str()),
		}
	}

	let mut links = doc.issue_links();
	for milestone in &milestones {
		links.extend(milestone.body.0.issue_links());
	}

	let mut seen = std::collections::HashSet::new();
	links.retain(|l| seen.insert(l.to_string()));
	// Stored before any local issue is read: an ancestor read first would see the stored child as its own deletion.
	let unavailable = fetch_and_store_missing(&links).await;
	links.retain(|l| !unavailable.contains(l));

	let mut issues = Vec::with_capacity(links.len());
	for link in &links {
		issues.push(load_local_issue(link).await?);
	}
	if pull {
		pull_issues(&mut issues, MergeMode::Normal).await?;
	}
	let mut expansions: std::collections::HashMap<String, tedi_core::Expansion> = links
		.iter()
		.zip(&issues)
		.map(|(link, issue)| (link.to_string(), tedi_core::Expansion::Issue(issue.to_string())))
		.collect();

	for milestone in &milestones {
		let url = milestone.link().as_str().to_string();
		let checkbox = if milestone.is_closed() { 'x' } else { ' ' };
		// markdown-link title → `gf`-jumpable to the milestone's own local file from the edit buffer;
		// the marker still carries identity, so this collapses back to the bare URL on save.
		let abspath = Local::milestone_file_path(milestone.identity.link.repo_info(), milestone.number(), &milestone.identity.title);
		let head = format!("- [{checkbox}] [{}]({}) <!-- {url} -->", milestone.identity.title, abspath.display());
		let body = milestone.body.0.clone();
		expansions.insert(url, tedi_core::Expansion::Milestone { head, body });
	}

	Ok(Expanded {
		text: doc.render(&expansions),
		milestones: milestones.into_iter().map(|m| (m.identity.link, m.body)).collect(),
	})
}

/// A task view as its buffer opens.
pub struct Expanded {
	pub text: String,
	/// The milestones inlined in it, as they were then.
	milestones: Vec<(MilestoneLink, MilestoneBody)>,
}

/// Reconcile each milestone with GitHub, and all it contains, and store the issues they host, so navigation and
/// inline expansion resolve offline. One that can't be is said so, and stays as stored.
pub async fn refresh_milestones(links: &[MilestoneLink]) -> Result<()> {
	let mut pull = Pull::default();
	pull.contained(links.to_vec()).await;
	pull.finish().await?;
	Ok(())
}

/// `sprint` of whoever owns `repo`, reconciled with GitHub along with what it references; Offline, as stored.
pub async fn fetch_sprint(repo: RepoInfo, sprint: Sprint, mode: SyncMode) -> Result<Milestone> {
	let link = find_sprint(repo, sprint, mode).await?;
	match mode {
		SyncMode::Offline => Ok(Local::load_milestone(&link, &FsReader)?.expect("listed in its project's meta")),
		SyncMode::Full | SyncMode::OnExit => pull_milestone(&link, MergeMode::Normal).await,
	}
}

/// Materialize every item of an edited task view: linked refs not stored locally are fetched,
/// unlinked open `- [ ]` items become issues (replaced by their link). Returns the created links.
///
/// A task's home decides its kind: a task naming a repo in its checkbox (`- [repo] Title`, owner
/// taken from its milestone else the current user; or `- [owner/repo] Title`) or belonging to a
/// milestone (its own inlined milestone ref, else `ambient` — the milestone whose body is being
/// edited) is created upstream as a pending Github issue, since milestones host only real issues.
/// A task with neither (a plain urgent item) becomes a local-only numbered virtual issue. A task
/// listing issues directly under it is created in their project instead, and adopts them as its children.
///
/// Offline, a milestone task can't be uploaded — it's left as text and retried on the next online
/// edit. Tasks living inside an inlined milestone leave their new link in that milestone's body;
/// persisting it upstream is `sync_milestone_changes`'s job (call it after this).
pub async fn materialize_new_tasks(doc: &mut TaskView, ambient: Option<MilestoneLink>, mode: SyncMode) -> Result<Vec<IssueLink>> {
	if mode != SyncMode::Offline {
		fetch_and_store_missing(&doc.issue_links()).await;
	}
	let candidates = doc.homeless_tasks();
	if candidates.is_empty() {
		return Ok(Vec::new());
	}

	let mut created = Vec::new();
	for task in candidates {
		let block = &task.block;
		let title_line = block.lines().next().expect("serialized block always has a title line").trim_end();
		if title_line.ends_with("!n") || title_line.ends_with("!N") {
			bail!("`!n` no longer makes an issue here; name its repo in the checkbox, `- [repo] Title`:\n{block}");
		}
		let context = task.milestone.or_else(|| ambient.clone()).map(|m| m.repo_info());
		let named = match task.repo {
			Some((owner, repo)) => {
				let owner = owner
					.or_else(|| context.and_then(|c| c.owner().map(String::from)))
					.or_else(crate::current_user::get)
					.ok_or_else(|| eyre!("no owner to put `[{repo}]` under; write `[owner/{repo}]`:\n{block}"))?;
				Some(RepoInfo::new(&owner, &repo))
			}
			None => None,
		};
		let home = match task.adopts.split_first() {
			Some((first, rest)) => {
				let repo = first.project();
				if let Some(other) = rest.iter().find(|l| l.project() != repo) {
					bail!("can't make an issue of:\n{block}\nit groups issues of different projects ({first}, {other}) — an issue's children live in its own");
				}
				if let Some(named) = named
					&& named != repo
				{
					bail!("can't make an issue of:\n{block}\nin {named}: it groups issues of {repo} — an issue's children live in its own");
				}
				Some(repo)
			}
			None => named.or(context),
		};
		let link = match home {
			Some(repo) if repo != RepoInfo::Virtual && mode == SyncMode::Offline => {
				tracing::warn!("new task can't be created on Github offline; left as text, will upload on next online edit ({repo}):\n{block}");
				continue;
			}
			Some(repo) if repo != RepoInfo::Virtual => match create_pending_upstream(block, repo).await? {
				Some(link) => link,
				None => continue,
			},
			_ => match materialize_virtual(block).await? {
				Some(link) => link,
				None => continue,
			},
		};
		if !task.adopts.is_empty() {
			adopt(&link, &task.adopts).await?;
		}
		doc.assign_link(&task.id, link.clone());
		created.push(link);
	}

	Ok(created)
}

/// Propagate edits made inside the milestone blocks `expanded` inlined back to each milestone's
/// own durable store + upstream, as any body edit, so materialized tasks persist and never
/// re-materialize. A block left as it opened is nobody's edit.
pub async fn sync_milestone_changes(expanded: &Expanded, edited: &TaskView, mode: SyncMode) -> Result<()> {
	let opened = TaskView::parse(&expanded.text).embedded_milestone_bodies();
	for (link, text) in edited.embedded_milestone_bodies() {
		if opened.iter().any(|(l, t)| *l == link && *t == text) {
			continue;
		}
		if mode == SyncMode::Offline && Local::load_milestone(&link, &FsReader)?.is_none() {
			tracing::warn!("milestone {} not stored locally; its inline edits will sync on the next online edit", link.as_str());
			continue;
		}
		let write = BodyWrite {
			rendered: expanded.milestones.iter().find(|(l, _)| *l == link).map(|(_, body)| body.clone()).unwrap_or_default(), // expanded by hand: all of it is the edit
			body: MilestoneBody::parse(&text, link.repo_info()),
		};
		println!("Syncing milestone changes for {}", link.as_str());
		modify_and_sync_milestone(&link, mode, MilestoneModifier::BodyWrite(write), SyncOptions::default()).await?;
	}
	Ok(())
}

/// Fold every issue block edited inside buffers opened together back into its own issue, in full —
/// a task view stores only links, so anything not carried here has no second home.
///
/// Each block is parsed by the same `VirtualIssue::parse` an issue's own file goes through, so a
/// block that doesn't compose (stray text under `# Blockers`, say) is a loud error, not a drop.
///
/// An issue whose edit fails is left as stored and warned about, the buffers kept in rejected-changes;
/// the other issues still land.
pub async fn sync_embedded_issue_changes(buffers: &[String], mode: SyncMode) -> Result<()> {
	let mut rejected: Vec<(IssueLink, color_eyre::Report)> = Vec::new();
	// An issue can be rendered several times (held by the sprint *and* by an inlined milestone, or in
	// two buffers). Grouping is what keeps the untouched copies from reverting the edited one.
	let mut grouped: Vec<(IssueLink, Vec<VirtualIssue>)> = Vec::new();
	for (link, block) in buffers.iter().flat_map(|b| tedi_core::embedded_issues(b)) {
		let path = match &link {
			IssueLink::Virtual(p) => p.clone(),
			IssueLink::Owned(_) => PathBuf::from(format!("<sprint block for {link}>")),
		};
		let edited = match VirtualIssue::parse(&block, path) {
			// `VirtualIssue::parse` only rejects stray content *after* the blocker list; inside the
			// section it is `Blockers::parse` that drops what belongs to no item.
			Ok(edited) if edited.contents.blockers.had_orphans => Err(eyre!(
				"blocker section for {link} contains lines that don't belong to any blocker item — \
				fix the format (all text must be under a `- ` blocker line)",
			)),
			parsed => parsed.map_err(Into::into),
		};
		match edited {
			Ok(edited) => match grouped.iter_mut().find(|(l, _)| *l == link) {
				Some((_, copies)) => copies.push(edited),
				None => grouped.push((link, vec![edited])),
			},
			Err(e) => rejected.push((link, e)),
		}
	}
	grouped.retain(|(link, _)| !rejected.iter().any(|(r, _)| r == link));

	let mut blocks: Vec<(IssueLink, Issue, Vec<VirtualIssue>)> = Vec::new();
	for (link, copies) in grouped {
		match load_local_issue(&link).await {
			Ok(issue) => blocks.push((link, issue, copies)),
			Err(e) => rejected.push((link, e)),
		}
	}

	// An expanded child's state is also rendered on its link line inside its parent's block: one more copy of it.
	let mut states: HashMap<IssueIndex, Status> = HashMap::new();
	for (link, issue, copies) in &blocks {
		let index = issue.full_index();
		let in_parents = blocks.iter().flat_map(|(_, parent, parent_copies)| {
			parent
				.children
				.iter()
				.filter(|(_, child)| child.full_index() == index)
				.flat_map(move |(selector, _)| parent_copies.iter().filter_map(move |copy| copy.children.get(selector)))
		});
		let mut edited = copies.iter().chain(in_parents).map(|copy| &copy.contents.state).filter(|state| **state != issue.contents.state);
		let state = match edited.next() {
			Some(first) if edited.any(|other| other != first) => {
				rejected.push((
					link.clone(),
					eyre!("{link}'s state is rendered more than once here and its copies were edited differently — leave a single version of it and retry"),
				));
				issue.contents.state.clone()
			}
			Some(first) => first.clone(),
			None => issue.contents.state.clone(),
		};
		states.insert(index, state);
	}
	for (_, issue, copies) in &mut blocks {
		for copy in copies.iter_mut() {
			copy.contents.state = states[&issue.full_index()].clone();
			for (selector, child) in &mut copy.children {
				if let Some(state) = issue.children.get(selector).and_then(|c| states.get(&c.full_index())) {
					child.contents.state = state.clone();
				}
			}
		}
	}

	let mut edits = Vec::new();
	let mut untouched = Vec::new();
	for (link, issue, copies) in blocks {
		if rejected.iter().any(|(r, _)| *r == link) {
			continue;
		}
		let rendered = VirtualIssue::parse(&issue.to_string(), PathBuf::from(format!("<{link} as stored>")))?;
		let mut changed = copies.into_iter().filter(|copy| *copy != rendered);
		let Some(edited) = changed.next() else {
			// on exit is the only time `--sync-on-exit` reaches Github: an issue nobody edits has no other pull
			if mode == SyncMode::OnExit || (mode == SyncMode::Full && unsynced(&issue).await?) {
				untouched.push(link);
			}
			continue;
		};
		if changed.any(|other| other != edited) {
			rejected.push((
				link.clone(),
				eyre!("{link} is rendered more than once here and its copies were edited differently — leave a single version of it and retry"),
			));
			continue;
		}

		let mut folded = issue.clone();
		overlay_states(&mut folded, &states);
		match crate::open_interactions::apply_edited_buffer(&mut folded, &issue, edited.clone()) {
			Ok(()) => edits.push((link, issue.full_index().index().len(), edited)),
			Err(e) => {
				if mode == SyncMode::OnExit {
					untouched.push(link.clone()); // judged against local state, which Github may have moved past
				}
				rejected.push((link, e.into()));
			}
		}
	}

	// An ancestor's commit reloads its subtree from disk, so its descendants' edits must land first.
	edits.sort_by_key(|(_, depth, _)| std::cmp::Reverse(*depth));
	for (link, _, edited) in edits {
		println!("Syncing changes for {link}");
		if let Err(e) = modify_and_sync_issue(load_local_issue(&link).await?, mode, Modifier::Write { edited: Box::new(edited) }, SyncOptions::default()).await {
			rejected.push((link, e));
		}
	}

	// Reloaded: an edited descendant has moved on disk since `blocks` was read.
	let mut untouched = futures::future::try_join_all(untouched.iter().map(load_local_issue)).await?;
	if let Err(e) = pull_issues(&mut untouched, MergeMode::Normal).await {
		eprintln!("warning: pulling the issues left untouched failed (they stay as stored):\n{e:#}");
	}

	if !rejected.is_empty() {
		crate::utils::persist_rejected_changes(buffers)?;
		for (link, e) in &rejected {
			eprintln!("warning: {link} was not saved: {e:#}");
		}
		eprintln!("Your changes were saved to /tmp/tedi/rejected-changes.md — you can recover them from there.");
	}
	Ok(())
}
/// `sprints search <query>` — a task view of the open local issues matching `query`, best first.
pub async fn search(query: &str, kind: SearchKind) -> Result<()> {
	let (paths, candidates): (Vec<PathBuf>, Vec<Candidate>) = Local::issue_candidates()?.into_iter().filter(|(path, _)| !path.extension().is_some_and(|e| e == "bak")).unzip();
	let mut links: Vec<IssueLink> = Vec::new();
	for i in tedi_utils::search::rank(&candidates, kind, query)? {
		let path = &paths[i];
		// Directory issues match on `__main__.md`; take the issue number from the parent dir.
		let index_path = match path.file_name().and_then(|n| n.to_str()).is_some_and(|n| n.starts_with(tedi_core::MAIN_ISSUE_FILENAME)) {
			true => path.parent().expect("__main__ sits in its issue dir"),
			false => path,
		};
		let index = Local::extract_index_from_path(index_path)?;
		if let Some(number) = index.issue_number() {
			links.push(Local::issue_link(index.repo_info(), number));
		}
	}

	if links.is_empty() {
		println!("No issues matching '{query}'.");
		return Ok(());
	}
	let content: String = links.iter().map(|l| format!("- {l}\n")).collect();
	println!("{}", expand_and_refresh(TaskView::parse(&content), false).await?.text);
	Ok(())
}
//#[codestyle::skip(swappable-args)]
/// `sprints select [pattern] [--next|--prev|--up|--down|--in|--out|--top]` — change the active sprint's selection.
#[expect(clippy::too_many_arguments)]
pub async fn select(pattern: Option<String>, kind: SearchKind, next: bool, prev: bool, up: bool, down: bool, enter: bool, out: bool, top: bool, yes: bool) -> Result<()> {
	let landing = if next {
		Selected::select_history(false)
	} else if prev {
		Selected::select_history(true)
	} else if up {
		Selected::select_move(-1)
	} else if down {
		Selected::select_move(1)
	} else if enter {
		Selected::select_in()
	} else if out {
		Selected::select_out()
	} else if top {
		Selected::select_top()
	} else {
		Selected::select_pattern(pattern.as_deref(), kind).await
	}
	.map_err(|e| eyre!("{e}"))?;

	match landing {
		Landing::Issue(link) => println!("Selected: {}", issue_key(&link)),
		Landing::Milestone { title, resolved: Some(link) } => println!("Selected milestone: {title} → {}", issue_key(&link)),
		Landing::Milestone { title, resolved: None } => println!("Selected milestone: {title} (no workable issue)"),
	}
	retrack_if_changed(yes).await?;
	Ok(())
}
/// Print the active sprint's current selection (auto-defaulting to the top open item).
pub async fn selected_show(yes: bool) -> Result<()> {
	let (link, _) = selected_link_path()?;
	println!("Selected: {}", issue_key(&link));
	retrack_if_changed(yes).await?;
	Ok(())
}
/// `sprints selected open` — edit the selected node. A milestone terminal opens the
/// milestone's own file (synced as a milestone); an issue terminal opens the issue.
pub async fn selected_open(mode: SyncMode, yes: bool) -> Result<()> {
	match Selected::load().current_node().map_err(|e| eyre!("{e}"))? {
		Some(NodeLink::Milestone(ml)) => {
			modify_and_sync_milestone(&ml, mode, MilestoneModifier::Editor, SyncOptions::default()).await?;
		}
		Some(NodeLink::Issue(link)) => {
			let path = Local::find_by_number(link.project(), link.number(), FsReader).ok_or_else(|| eyre!("issue #{} not found locally", link.number()))?;
			let local = crate::conflict_resolve::build_resolving_from_path(&path).await?;
			let issue = Issue::load(local).await?;
			modify_and_sync_issue(issue, mode, Modifier::Editor { open_at_blocker: true }, SyncOptions::default()).await?;
		}
		None => bail!("No selected issue. Edit a sprint (`todo sprints edit 1d`) or the urgent list first."),
	}
	retrack_if_changed(yes).await?;
	Ok(())
}
/// `sprints selected list` — print the active sprint's strip (one box per must plus
/// the period's completion), then the selected issue's blockers.
///
/// `markup`: emit Pango markup for eww labels (GTK, not a terminal) instead of ANSI color.
pub fn selected_list(markup: bool) -> Result<()> {
	if let Some(strip) = must_strip(markup)? {
		println!("{strip}\n---");
	}
	let (_, path) = selected_link_path()?;
	let content = std::fs::read_to_string(&path)?;
	let blockers = VirtualIssue::parse(&content, path)?.contents.blockers;
	if blockers.is_empty() {
		println!("No blockers.");
	} else {
		println!("{}", String::from(&blockers));
	}
	Ok(())
}
/// `sprints selected current` — compactly print the current (deepest) blocker.
///
/// `markup`: emit Pango markup for eww labels (GTK, not a terminal) and suffix a tracking dot.
pub fn selected_current(markup: bool) -> Result<()> {
	let (link, path) = selected_link_path()?;
	let content = std::fs::read_to_string(&path)?;
	let contents = VirtualIssue::parse(&content, path)?.contents;
	let current = contents.blockers.current_with_context(&[]).unwrap_or(contents.title);
	// Truncated for status-bar consumers (eww polls this).
	const MAX_LEN: usize = 70;
	let current = if current.chars().count() <= MAX_LEN {
		current
	} else {
		format!("{}...", current.chars().take(MAX_LEN - 3).collect::<String>())
	};
	if markup {
		println!("{} {}", pango_escape(&current), tracking_dot(&issue_key(&link)));
	} else {
		println!("{current}");
	}
	Ok(())
}
//#[codestyle::skip(swappable-args)]
pub async fn selected_add(text: String, nest: bool, mode: SyncMode, yes: bool) -> Result<()> {
	modify_selected(mode, Modifier::BlockerAdd { text, nest }, yes).await
}
pub async fn selected_pop(parents: usize, mode: SyncMode, yes: bool) -> Result<()> {
	modify_selected(mode, Modifier::BlockerPop { parents }, yes).await
}
pub async fn selected_set(text: String, mode: SyncMode, yes: bool) -> Result<()> {
	modify_selected(mode, Modifier::BlockerSet { text }, yes).await
}
/// `sprints selected resume` — start a Clockify timer on the selected issue.
pub async fn selected_resume(mut resume_args: ResumeArgs, yes: bool) -> Result<()> {
	let (link, path) = selected_link_path()?;
	let info = track_info(&path)?;
	if resume_args.project.is_none() {
		resume_args.project = Some(info.project);
	}
	clockify_tracking::start_tracking_for_task(|_fq| info.description.clone(), &resume_args, None, yes).await?;
	clockify_tracking::set_tracked_issue(Some(&issue_key(&link)))?;
	println!("Tracking resumed on {}.", issue_key(&link));
	Ok(())
}
/// `sprints selected halt` — stop the Clockify timer.
pub async fn selected_halt(halt_args: HaltArgs) -> Result<()> {
	clockify_tracking::stop_current_tracking(halt_args.workspace.as_deref()).await?;
	clockify_tracking::set_tracked_issue(None)?;
	println!("Tracking halted.");
	Ok(())
}
/// Those of `links` stored here reconciled with GitHub, where a move made elsewhere may have edited them.
pub async fn pull_stored(links: &[IssueLink]) -> Result<()> {
	let mut issues = Vec::new();
	for link in links {
		if Local::find_by_number(link.project(), link.number(), FsReader).is_some() {
			issues.push(load_local_issue(link).await?);
		}
	}
	pull_issues(&mut issues, MergeMode::Normal).await
}
/// `sprint` of whoever owns `repo`, as GitHub lists it; Offline, as stored.
pub(crate) async fn find_sprint(repo: RepoInfo, sprint: Sprint, mode: SyncMode) -> Result<MilestoneLink> {
	let home = sprint.home(repo);
	if mode == SyncMode::Offline {
		return Ok(Local::stored_sprint(repo, sprint).ok_or(NoSprint::Stored { sprint, home })?);
	}
	let listed = match crate::github::client::get()?.list_milestones(home).await {
		Err(GithubError::Api { status, .. }) if status.as_u16() == 404 && home != repo => Vec::new(), // no such repo
		listed => listed?,
	};
	match listed.iter().find(|m| m.title == sprint.to_string()) {
		Some(m) => Ok(MilestoneLink::in_project(home, m.number)),
		None => Err(NoSprint::Listed {
			sprint,
			home,
			titles: listed.into_iter().map(|m| m.title).collect(),
		}
		.into()),
	}
}

#[derive(Debug, thiserror::Error)]
pub(crate) enum NoSprint {
	#[error("no milestone '{sprint}' in {home}. It has: {titles:?}")]
	Listed { sprint: Sprint, home: RepoInfo, titles: Vec<String> },
	#[error("'{sprint}' of {home} was never fetched while online")]
	Stored { sprint: Sprint, home: RepoInfo },
}

/// Descendants that are blocks of the same buffer take their state from there, not from disk.
fn overlay_states(issue: &mut Issue, states: &HashMap<IssueIndex, Status>) {
	for child in issue.children.values_mut() {
		if let Some(state) = states.get(&child.full_index()) {
			child.contents.state = state.clone();
		}
		overlay_states(child, states);
	}
}

/// One `[state] title` line per must of the active sprint, in document order, followed by its
/// completion. `None` for urgent, which is no collection of musts, and for an empty sprint.
///
/// Completion weighs `[x]` full and `[.]`/`[:]` half over the items that are still on the table; `[-]`
/// and `[N]` were taken off it, so they leave the denominator entirely. With nothing left in it
/// there is no completion to report and the line is omitted.
fn must_strip(markup: bool) -> Result<Option<String>> {
	let Some(active) = Selected::load().active().filter(|a| a.key != URGENT_KEY) else {
		return Ok(None);
	};
	let mut states: Vec<(Status, String)> = Vec::new();
	for node in active.view.nodes() {
		states.extend(match node {
			NodeLink::Issue(link) => crate::selection::link_local(&link).map(|vi| (vi.contents.state, vi.contents.title)),
			NodeLink::Milestone(link) => Local::load_milestone(&link, &FsReader)?.map(|m| {
				let state = match m.identity.state {
					tedi_core::CloseState::Open => Status::Backlog,
					tedi_core::CloseState::Closed => Status::Done,
					tedi_core::CloseState::NotPlanned => Status::NotPlanned,
				};
				(state, m.identity.title)
			}),
		});
	}
	if states.is_empty() {
		return Ok(None);
	}

	let mut out = String::new();
	for (state, title) in &states {
		out.push_str(&paint(&format!("[{}]", state.to_checkbox_contents()), weight(state), markup));
		out.push(' ');
		out.push_str(&if markup { pango_escape(title) } else { title.clone() });
		out.push('\n');
	}

	let counted: Vec<u32> = states.iter().filter_map(|(state, _)| weight(state)).collect();
	if !counted.is_empty() {
		let done = f64::from(counted.iter().sum::<u32>()) / f64::from(2 * counted.len() as u32);
		out.push_str(&format!("{}%", (done * 100.).round()));
	}
	Ok(Some(out.trim_end_matches('\n').to_string()))
}

/// A must's contribution to the completion, counted in halves so a started one is exact.
/// `None` — the item is off the table and leaves the denominator with it.
fn weight(state: &Status) -> Option<u32> {
	match state {
		Status::Done => Some(2),
		Status::InProgress | Status::InReview => Some(1),
		Status::Backlog | Status::Todo => Some(0),
		Status::NotPlanned | Status::Duplicate(_) => None,
	}
}

/// Color a checkbox by how much of it is done. Palette and restraint follow
/// `~/nix/home/config/tmux/claude_sessions.rs`: only the state cell is painted, and only when
/// it carries a completion — the off-the-table states stay uncolored.
fn paint(cell: &str, weight: Option<u32>, markup: bool) -> String {
	use colored::Colorize as _;
	match (markup, weight) {
		(true, Some(2)) => format!("<span foreground=\"#b8d8b4\">{}</span>", pango_escape(cell)),
		(true, Some(1)) => format!("<span foreground=\"#ba6e3d\">{}</span>", pango_escape(cell)),
		(true, Some(_)) => format!("<span foreground=\"#ffffff\">{}</span>", pango_escape(cell)),
		(true, None) => pango_escape(cell),
		(false, Some(2)) => cell.green().to_string(),
		(false, Some(1)) => cell.yellow().to_string(),
		(false, Some(_)) => cell.white().to_string(),
		(false, None) => cell.to_string(),
	}
}
/// Pango-colored hollow dot for the Clockify timer's state on `key`.
///
/// Read off the local tracking record rather than the Clockify API: this rides a 0.5s eww poll
/// that must not touch the network. tedi owns every resume/halt, so the record is authoritative
/// for tedi-driven transitions — a timer stopped outside tedi still reads active.
/// ponytail: local record only; poll the API behind a TTL cache if out-of-band stops start biting.
fn tracking_dot(key: &str) -> String {
	// #68d4ff/#ffffff/#ff6565 — same palette as the claude_sessions bar widget.
	let color = match clockify_tracking::tracked_issue() {
		Some(tracked) if tracked == key => "#68d4ff",
		None => "#ffffff",
		Some(_) => "#ff6565", // tracking some other issue: a retrack after selection failed
	};
	format!("<span foreground=\"{color}\">○</span>")
}
/// Escape text so Pango reads it as literal content. Blocker text carries `<`, `>` and `&`
/// freely, and one raw bracket blanks the whole eww label.
fn pango_escape(s: &str) -> String {
	s.replace('&', "&amp;").replace('<', "&lt;").replace('>', "&gt;")
}
//#[codestyle::skip(swappable-args)]
/// Mark a homeless task block with `marker` on its title line so `VirtualIssue::parse` accepts it.
fn mark_task_block(block: &str, marker: &str) -> String {
	let mut lines = block.lines();
	let first = lines.next().expect("serialized block always has a title line");
	std::iter::once(format!("{first} {marker}")).chain(lines.map(str::to_string)).collect::<Vec<_>>().join("\n")
}

/// Sprint task → local-only numbered virtual issue. `Ok(None)` if the block failed to parse
/// (already warned; the item stays as text, the burned number is harmless).
async fn materialize_virtual(block: &str) -> Result<Option<IssueLink>> {
	Local::ensure_virtual_project()?;
	let n = Local::allocate_virtual_issue_number()?;

	// parse first to learn the title, which the deterministic file path depends on
	let vi = match VirtualIssue::parse(&mark_task_block(block, "<!-- virtual -->"), PathBuf::from("<sprint item>")) {
		Ok(vi) => vi,
		Err(e) => {
			tracing::warn!("skipping materialization of sprint item:\n{block}\n{e}");
			return Ok(None);
		}
	};
	let title = vi.contents.title.clone();

	// the file path is the virtual issue's id; compute where the sink will deterministically write it
	let path = Local::project_dir(RepoInfo::Virtual).join(tedi_core::issue_file_name(Some(n), &title, false));
	let link = IssueLink::Virtual(path);

	let home = IssueIndex::repo_only(RepoInfo::Virtual);
	let identity = IssueIdentity::virtual_linked(home, link.clone());
	// hollow carries the remote so children get parent_index rooted under this issue's number
	let hollow = HollowIssue::new(identity.remote.clone(), std::collections::HashMap::new());
	let mut issue = Issue::from_combined(hollow, vi, home, true)?;
	issue.identity = identity;
	<Issue as Sink<LocalFs>>::sink(&mut issue, None).await?;

	println!("Created virtual issue virtual#{n}: {title}");
	Ok(Some(link))
}

/// Task → pending issue created upstream in `repo`, then synced to local + consensus.
/// Returns the created issue's real link. `Ok(None)` if the block failed to parse (already
/// warned; the item stays as text).
async fn create_pending_upstream(block: &str, repo: RepoInfo) -> Result<Option<IssueLink>> {
	let vi = match VirtualIssue::parse(&mark_task_block(block, "<!-- pending -->"), PathBuf::from("<milestone item>")) {
		Ok(vi) => vi,
		Err(e) => {
			tracing::warn!("skipping materialization of milestone item:\n{block}\n{e}");
			return Ok(None);
		}
	};
	let title = vi.contents.title.clone();

	let parent_index = IssueIndex::repo_only(repo);
	let mut issue = Issue::from_combined(HollowIssue::new(None, std::collections::HashMap::new()), vi, parent_index, false)?;

	let store = crate::local::lock_store().await?;
	<Issue as Sink<Remote>>::sink(&mut issue, None).await?;
	<Issue as Sink<LocalFs>>::sink(&mut issue, None).await?;
	<Issue as Sink<Consensus>>::sink(&mut issue, None).await?;
	drop(store);

	let link = issue.identity.link().expect("issue is linked after remote sink").clone();
	println!("Created issue {repo}#{}: {title}", link.number());
	Ok(Some(link))
}

/// Re-home top-level `children` under the freshly created `parent`, upstream as sub-issues and
/// locally into its directory.
async fn adopt(parent: &IssueLink, children: &[IssueLink]) -> Result<()> {
	fn rehome(issue: &mut Issue, parent_index: IssueIndex) {
		issue.identity.parent_index = parent_index;
		let child_index = issue.identity.child_parent_index().expect("stored issues are numbered");
		for child in issue.children.values_mut() {
			rehome(child, child_index);
		}
	}

	let before = load_local_issue(parent).await?;
	let mut tree = before.clone();
	let child_index = tree.identity.child_parent_index().expect("created issues are numbered");
	let mut olds = Vec::new();
	for link in children {
		let old = load_local_issue(link).await?;
		if let Some(owner) = old.identity.git_lineage()?.last() {
			bail!("{link} is already a sub-issue of #{owner}; move it out before grouping it under a new issue");
		}
		if let IssueLink::Owned(_) = link {
			let gh = crate::github::client::get()?;
			let id = gh.fetch_issue(link.project(), link.number()).await?.id;
			gh.add_sub_issue(link.project(), parent.number(), id).await?;
		}
		let mut child = old.clone();
		rehome(&mut child, child_index);
		tree.children.insert(child.selector(), child);
		olds.push(old);
	}

	let store = crate::local::lock_store().await?;
	<Issue as Sink<LocalFs>>::sink(&mut tree, Some(&before)).await?;
	for old in &olds {
		let child = tree.children.get_mut(&old.selector()).expect("inserted above");
		<Issue as Sink<LocalFs>>::sink(child, Some(old)).await?;
	}
	<Issue as Sink<Consensus>>::sink(&mut tree, Some(&before)).await?;
	drop(store);
	println!("Grouped {} issue(s) under {parent}", children.len());
	Ok(())
}

/// Load a local issue by its IssueLink. A virtual link's path is the file directly; a remote
/// link is resolved by number under its project.
pub(crate) async fn load_local_issue(link: &IssueLink) -> Result<Issue> {
	let path = match link {
		IssueLink::Virtual(p) => p.clone(),
		IssueLink::Owned(_) => Local::find_by_number(link.project(), link.number(), FsReader).ok_or_else(|| eyre!("issue #{} not found locally", link.number()))?,
	};
	let local_source = crate::conflict_resolve::build_resolving_from_path(&path).await?;
	Issue::load(local_source).await.map_err(Into::into)
}

// ─── Selection & the `sprints selected` operations ────────────────────────────

async fn modify_selected(mode: SyncMode, modifier: Modifier, yes: bool) -> Result<()> {
	let (_, path) = selected_link_path()?;
	let local = crate::conflict_resolve::build_resolving_from_path(&path).await?;
	let issue = Issue::load(local).await?;
	let result = modify_and_sync_issue(issue, mode, modifier, SyncOptions::default()).await?;
	if let Some(output) = result.output {
		println!("{output}");
	}
	retrack_if_changed(yes).await?;
	Ok(())
}

/// The selected issue's link and local path in the active sprint.
fn selected_link_path() -> Result<(IssueLink, PathBuf)> {
	let mut selected = Selected::load();
	let link = selected
		.current_link()
		.map_err(|e| eyre!("{e}"))?
		.ok_or_else(|| eyre!("No selected issue. Edit a sprint (`todo sprints edit 1d`) or the urgent list first."))?;
	let path = Local::find_by_number(link.project(), link.number(), FsReader).ok_or_else(|| eyre!("issue #{} not found locally", link.number()))?;
	Ok((link, path))
}

struct TrackInfo {
	description: String,
	project: String,
}

/// Clockify description (issue title + current blocker) and project (`repo/title`).
fn track_info(path: &Path) -> Result<TrackInfo> {
	let content = std::fs::read_to_string(path)?;
	let vi = VirtualIssue::parse(&content, path.to_path_buf())?;
	let title = vi.contents.title.clone();
	let repo = path
		.strip_prefix(Local::issues_dir())
		.ok()
		.and_then(|rel| rel.components().nth(1).map(|c| c.as_os_str().to_string_lossy().into_owned()))
		.unwrap_or_default();
	let description = match vi.contents.blockers.current_with_context(&[]) {
		Some(current) => format!("{title}: {current}"),
		None => title.clone(),
	};
	Ok(TrackInfo {
		description,
		project: format!("{repo}/{title}"),
	})
}

fn issue_key(link: &IssueLink) -> String {
	format!("{}#{}", link.project(), link.number())
}

/// After a selection/edit, restart the Clockify timer on the newly-selected issue if it
/// changed (and stop entirely if nothing is selected). No-op when not tracking.
async fn retrack_if_changed(yes: bool) -> Result<()> {
	let Some(tracked) = clockify_tracking::tracked_issue() else { return Ok(()) };

	let mut selected = Selected::load();
	let Some(link) = selected.current_link().map_err(|e| eyre!("{e}"))? else {
		let _ = clockify_tracking::stop_current_tracking(None).await;
		let _ = clockify_tracking::set_tracked_issue(None);
		return Ok(());
	};
	let key = issue_key(&link);
	if key == tracked {
		return Ok(());
	}

	let _ = clockify_tracking::stop_current_tracking(None).await;
	if let Some(path) = Local::find_by_number(link.project(), link.number(), FsReader)
		&& let Ok(info) = track_info(&path)
	{
		let resume = ResumeArgs {
			project: Some(info.project.clone()),
			..Default::default()
		};
		if let Err(e) = clockify_tracking::start_tracking_for_task(|_fq| info.description.clone(), &resume, None, yes).await {
			tracing::warn!("failed to restart tracking on {key}: {e}");
		}
	}
	let _ = clockify_tracking::set_tracked_issue(Some(&key));
	Ok(())
}
