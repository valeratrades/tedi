//! Pure blocker types for issue files.
//!
//! Blockers are the ordered, exact actions owned by an Issue.
//!
//! # Format
//!
//! Blockers use indent-based nesting:
//! - Lines starting with `- ` are blocker items
//! - All other non-empty lines are comments (attached to the preceding item)
//! - Indent level (a tab, or 2 spaces) determines nesting depth
//! - Once a nested blocker appears under an item, no more comments can follow at that level

use tedi_md::{Events, OwnedEvent, OwnedTag, OwnedTagEnd};

use crate::{IssueLink, IssueRef, Marker, MilestoneLink, MilestoneRef, RepoInfo};

/// Split text at the blockers marker, returning (content_before, blockers).
/// If no blockers marker is found, returns the original text and an empty `Blockers`.
pub fn split_blockers(text: &str) -> (String, Blockers) {
	let lines: Vec<&str> = text.lines().collect();

	// Only a top-level heading opens the section — an indented one belongs to the list item
	// holding it, and splitting there would drop everything under it.
	let marker_idx = lines
		.iter()
		.position(|line| !line.starts_with([' ', '\t']) && matches!(Marker::decode(line), Some(Marker::BlockersSection(_))));

	match marker_idx {
		Some(idx) => {
			let before: String = lines[..idx].join("\n");
			(before, Blockers::parse(&lines[idx + 1..].join("\n")))
		}
		None => (text.to_string(), Blockers::default()),
	}
}

/// A single blocker item with optional comments and nested sub-blockers.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct BlockerItem {
	pub text: String,
	pub comments: Vec<String>,
	pub children: Vec<BlockerItem>,
}
impl BlockerItem {
	/// Try to parse this item's text as an issue reference.
	pub fn issue_ref(&self) -> Option<IssueRef> {
		let trimmed = self.text.trim();
		if trimmed.is_empty() || trimmed.contains(' ') {
			return None;
		}
		IssueRef::parse_word(trimmed)
	}
}

/// Whether this blocker block has been marked as the active selection via `!s`.
#[derive(Clone, Copy, Debug)]
pub enum BlockerSetState {
	/// Parsed `!s` but not yet persisted to cache.
	Pending,
	/// Successfully persisted to cache.
	Applied,
}

/// A sequence of blocker items.
#[derive(Clone, Debug, Default)]
pub struct Blockers {
	pub items: Vec<BlockerItem>,
	/// Transient state for `!s` marker. Not serialized, not compared.
	pub set_state: Option<BlockerSetState>,
	/// Set when parse dropped lines that didn't fit the format. Not serialized, not compared.
	pub had_orphans: bool,
}
impl Blockers {
	/// Parse raw text content into a `Blockers`.
	pub fn parse(content: &str) -> Self {
		let lines: Vec<String> = content
			.lines()
			.map(|l| {
				let tabs = l.len() - l.trim_start_matches('\t').len();
				format!("{}{}", "  ".repeat(tabs), &l[tabs..]) // a tab nests one level, as two spaces do: local files render with tabs, GitHub with spaces
			})
			.collect();
		Self::build_from_lines(&lines.iter().map(String::as_str).collect::<Vec<_>>())
	}

	/// Build tree from raw lines, using indentation for nesting.
	fn build_from_lines(lines: &[&str]) -> Self {
		let mut root_items: Vec<BlockerItem> = Vec::new();
		let mut had_orphans = false;
		Self::parse_items_at_indent(lines, &mut 0, 0, &mut root_items, &mut had_orphans);
		Self {
			items: root_items,
			had_orphans,
			..Default::default()
		}
	}

	/// Parse items at a given indent level, advancing `pos` through the lines.
	/// `indent` is the number of 2-space units expected for items at this level.
	fn parse_items_at_indent(lines: &[&str], pos: &mut usize, indent: usize, items: &mut Vec<BlockerItem>, had_orphans: &mut bool) {
		let indent_str = "  ".repeat(indent);

		while *pos < lines.len() {
			let line = lines[*pos];

			if line.trim().is_empty() {
				*pos += 1;
				continue;
			}

			let Some(content) = line.strip_prefix(&indent_str) else {
				// Less indented than us — return to parent
				break;
			};

			if content.starts_with("  ") {
				// Deeper than us with no parent item to attach to — break
				break;
			}

			if let Some(item_text) = content.strip_prefix("- ") {
				*pos += 1;
				let mut item = BlockerItem {
					text: item_text.trim_end().to_string(), // trailing whitespace isn't markdown content: the local file's render drops it
					comments: Vec::new(),
					children: Vec::new(),
				};

				let child_indent = indent + 1;
				let child_indent_str = "  ".repeat(child_indent);

				while *pos < lines.len() {
					let next_line = lines[*pos];

					if next_line.trim().is_empty() {
						*pos += 1;
						continue;
					}

					let Some(child_content) = next_line.strip_prefix(&child_indent_str) else {
						break;
					};

					if child_content.starts_with("  ") {
						break;
					}

					if child_content.starts_with("- ") {
						Self::parse_items_at_indent(lines, pos, child_indent, &mut item.children, had_orphans);
					} else {
						if !item.children.is_empty() {
							tracing::warn!("comment after nested blockers at indent level {child_indent}: {child_content:?}");
						}
						item.comments.push(child_content.trim_end().to_string());
						*pos += 1;
					}
				}

				items.push(item);
			} else {
				tracing::warn!("orphan comment (no preceding blocker item): {content:?}");
				*had_orphans = true;
				*pos += 1;
			}
		}
	}

	/// Check if the sequence has no blocker items
	pub fn is_empty(&self) -> bool {
		self.items.is_empty()
	}

	/// Walk the path to the current (deepest, rightmost) blocker item,
	/// returning the deepest issue ref found along that path.
	pub fn deepest_issue_ref(&self) -> Option<IssueRef> {
		fn walk(items: &[BlockerItem]) -> Option<IssueRef> {
			let last = items.last()?;
			let mine = last.issue_ref();
			if last.children.is_empty() {
				return mine;
			}
			walk(&last.children).or(mine)
		}
		walk(&self.items)
	}

	/// The current (deepest, rightmost) blocker item.
	pub fn current(&self) -> Option<&BlockerItem> {
		last_item_in_list(&self.items)
	}

	/// The current blocker with its ancestor context prepended (joined by `": "`).
	pub fn current_with_context(&self, ownership_hierarchy: &[String]) -> Option<String> {
		let current = self.current()?;
		let path = path_to_last(&self.items);
		let mut parts: Vec<&str> = ownership_hierarchy.iter().map(|s| s.as_str()).collect();
		parts.extend(path.iter().map(|s| s.as_str()));
		if parts.is_empty() {
			Some(current.text.clone())
		} else {
			Some(format!("{}: {}", parts.join(": "), current.text))
		}
	}

	/// Append a blocker at the current (deepest) position.
	pub fn add(&mut self, text: &str) {
		add_item_to_current(
			&mut self.items,
			BlockerItem {
				text: text.to_string(),
				..Default::default()
			},
		);
	}

	/// Append a blocker as a child of the current deepest item.
	pub fn add_child(&mut self, text: &str) {
		add_child_to_current(
			&mut self.items,
			BlockerItem {
				text: text.to_string(),
				..Default::default()
			},
		);
	}

	/// Remove the current (deepest) blocker plus `parents` ancestors along its path.
	/// Returns the text of the topmost popped item, or None if empty / `parents` exceeds depth.
	pub fn pop(&mut self, parents: usize) -> Option<String> {
		pop_last(&mut self.items, parents).map(|item| item.text)
	}

	/// Replace the current (deepest) blocker's text in-place, preserving its tree position.
	/// Clears the item's comments. Returns the previous text, or None if empty.
	pub fn set(&mut self, text: &str) -> Option<String> {
		replace_last(&mut self.items, text.to_string())
	}

	/// Every issue an item names outright, resolved against `home`, each once.
	pub fn issue_links(&self, home: RepoInfo) -> Vec<IssueLink> {
		fn walk(items: &[BlockerItem], home: RepoInfo, out: &mut Vec<IssueLink>) {
			for item in items {
				if let Some(mut r) = item.issue_ref() {
					r.resolve_with_context(None, Some(home));
					if let Some(link) = r.to_issue_link()
						&& !out.contains(&link)
					{
						out.push(link);
					}
				}
				walk(&item.children, home, out);
			}
		}
		let mut out = Vec::new();
		walk(&self.items, home, &mut out);
		out
	}

	/// Every milestone an item names outright.
	pub(crate) fn milestone_links(&self) -> Vec<MilestoneLink> {
		fn walk(items: &[BlockerItem], out: &mut Vec<MilestoneLink>) {
			for item in items {
				out.extend(MilestoneRef::parse_word(item.text.trim()).map(|r| r.to_milestone_link()));
				walk(&item.children, out);
			}
		}
		let mut out = Vec::new();
		walk(&self.items, &mut out);
		out
	}

	/// Point refs (resolved against `home`) to an issue in `moved` at its new place, spelled relative to
	/// `to` — where these blockers live from now on.
	pub fn relink(&mut self, home: RepoInfo, moved: &std::collections::HashMap<IssueLink, IssueLink>, to: RepoInfo) -> bool {
		fn walk(items: &mut [BlockerItem], home: RepoInfo, moved: &std::collections::HashMap<IssueLink, IssueLink>, to: RepoInfo) -> bool {
			let mut changed = false;
			for item in items {
				if let Some(mut r) = item.issue_ref() {
					let relative = matches!(r, IssueRef::Shorthand { owner: None, .. });
					r.resolve_with_context(None, Some(home));
					if let Some(link) = r.to_issue_link() {
						let target = match moved.get(&link) {
							Some(new) => Some(new),
							None if relative && to != home => Some(&link),
							None => None,
						};
						if let Some(target) = target {
							item.text = match r {
								IssueRef::Url(_) => target.to_string(),
								IssueRef::Shorthand { .. } => target.shorthand(to),
							};
							changed = true;
						}
					}
				}
				changed |= walk(&mut item.children, home, moved, to);
			}
			changed
		}
		walk(&mut self.items, home, moved, to)
	}

	/// `link` as a blocker linked on GitHub alone: last in sequence, the top of the list.
	pub fn join(&mut self, link: &IssueLink, home: RepoInfo) {
		self.items.insert(
			0,
			BlockerItem {
				text: link.shorthand(home),
				..Default::default()
			},
		);
	}

	/// Drop each bare ref (resolved against `home`) to an issue in `was` that isn't in `now`: a link removed
	/// upstream. An item holding sub-blockers or notes is structure of its own, so it stays.
	pub fn drop_unlinked(&mut self, home: RepoInfo, now: &[IssueLink], was: &[IssueLink]) {
		fn walk(items: &mut Vec<BlockerItem>, home: RepoInfo, now: &[IssueLink], was: &[IssueLink]) {
			items.retain(|item| {
				let Some(mut r) = item.issue_ref().filter(|_| item.children.is_empty() && item.comments.is_empty()) else {
					return true;
				};
				r.resolve_with_context(None, Some(home));
				!r.to_issue_link().is_some_and(|l| was.contains(&l) && !now.contains(&l))
			});
			for item in items {
				walk(&mut item.children, home, now, was);
			}
		}
		walk(&mut self.items, home, now, was)
	}

	/// Build cmark event stream representing this blocker sequence as a list.
	pub fn to_events(&self) -> Events {
		if self.items.is_empty() {
			return Events::default();
		}
		let mut events = Vec::new();
		events.push(OwnedEvent::Start(OwnedTag::List(None)));
		for item in &self.items {
			item_to_events(item, &mut events);
		}
		events.push(OwnedEvent::End(OwnedTagEnd::List(false)));
		events.into()
	}
}

/// Inverse of [`split_blockers`].
pub(crate) fn with_blockers(body: &[OwnedEvent], blockers: &Blockers) -> Events {
	let mut events = body.to_vec();
	if !blockers.is_empty() {
		events.push(OwnedEvent::Start(OwnedTag::Heading {
			level: pulldown_cmark::HeadingLevel::H1,
			id: None,
			classes: Vec::new(),
			attrs: Vec::new(),
		}));
		events.push(OwnedEvent::Text("Blockers".to_string()));
		events.push(OwnedEvent::End(OwnedTagEnd::Heading(pulldown_cmark::HeadingLevel::H1)));
		events.extend(blockers.to_events());
	}
	events.into()
}

impl From<&Blockers> for String {
	fn from(seq: &Blockers) -> Self {
		let mut out = String::new();
		for item in &seq.items {
			render_item_text(&mut out, item, 0);
		}
		// render_item_text appends \n after each item; trim the trailing one
		if out.ends_with('\n') {
			out.pop();
		}
		out
	}
}

/// Render a blocker item as raw text lines with indentation.
/// Avoids pulldown_cmark_to_cmark which escapes `#` at line start.
fn render_item_text(out: &mut String, item: &BlockerItem, indent: usize) {
	let prefix = "\t".repeat(indent);
	out.push_str(&prefix);
	out.push_str("- ");
	out.push_str(&item.text);
	out.push('\n');
	for comment in &item.comments {
		out.push_str(&prefix);
		out.push_str("\t");
		out.push_str(comment);
		out.push('\n');
	}
	for child in &item.children {
		render_item_text(out, child, indent + 1);
	}
}

impl PartialEq for Blockers {
	fn eq(&self, other: &Self) -> bool {
		self.items == other.items
	}
}

// ─── Blocker-tree navigation/mutation helpers ─────────────────────────────────

/// The last item in a list (depth-first, rightmost).
fn last_item_in_list(items: &[BlockerItem]) -> Option<&BlockerItem> {
	let last = items.last()?;
	last_item_in_list(&last.children).or(Some(last))
}

/// Parent item texts leading to the last item (excluding the leaf itself).
fn path_to_last(items: &[BlockerItem]) -> Vec<String> {
	let mut path = Vec::new();
	path_to_last_inner(items, &mut path);
	path
}

fn path_to_last_inner(items: &[BlockerItem], path: &mut Vec<String>) {
	let Some(last) = items.last() else { return };
	if !last.children.is_empty() {
		path.push(last.text.clone());
		path_to_last_inner(&last.children, path);
	}
}

/// Replace the deepest leaf's text in-place, clearing its comments. Returns the old text.
fn replace_last(items: &mut [BlockerItem], new_text: String) -> Option<String> {
	let last = items.last_mut()?;
	if !last.children.is_empty() {
		return replace_last(&mut last.children, new_text);
	}
	let old = std::mem::replace(&mut last.text, new_text);
	last.comments.clear();
	Some(old)
}

/// Pop the deepest (rightmost) item plus `parents` ancestors along its path.
/// Returns None if empty or `parents` exceeds the available chain depth.
fn pop_last(items: &mut Vec<BlockerItem>, parents: usize) -> Option<BlockerItem> {
	let last = items.last()?;
	let depth = chain_depth(last);
	if parents > depth {
		return None;
	}
	if parents == depth {
		return items.pop();
	}
	let last = items.last_mut().expect("just inspected via .last()");
	pop_last(&mut last.children, parents)
}

/// Additional levels reachable by descending the last-child chain (leaf = 0).
fn chain_depth(item: &BlockerItem) -> usize {
	match item.children.last() {
		Some(child) => 1 + chain_depth(child),
		None => 0,
	}
}

/// Add an item at the deepest current section (sibling of the deepest leaf).
fn add_item_to_current(items: &mut Vec<BlockerItem>, item: BlockerItem) {
	if let Some(last) = items.last_mut()
		&& !last.children.is_empty()
	{
		add_item_to_current(&mut last.children, item);
		return;
	}
	items.push(item);
}

/// Add an item as a child of the deepest current item.
fn add_child_to_current(items: &mut Vec<BlockerItem>, item: BlockerItem) {
	let Some(last) = items.last_mut() else {
		items.push(item);
		return;
	};
	if last.children.is_empty() {
		last.children.push(item);
	} else {
		add_child_to_current(&mut last.children, item);
	}
}

/// Parse inline markdown text into events, stripping the paragraph wrapper.
///
/// pulldown_cmark wraps bare text in Start(Paragraph)..End(Paragraph).
/// We strip that wrapper since the caller provides block-level context.
fn inline_text_to_events(text: &str, events: &mut Vec<OwnedEvent>) {
	let parsed = Events::parse(text);
	let slice: &[OwnedEvent] = &parsed;
	let inner = match slice {
		[OwnedEvent::Start(OwnedTag::Paragraph), inner @ .., OwnedEvent::End(OwnedTagEnd::Paragraph)] => inner,
		other => other,
	};
	events.extend(inner.iter().cloned());
}

/// Build events for a single blocker item (including comments and children).
fn item_to_events(item: &BlockerItem, events: &mut Vec<OwnedEvent>) {
	events.push(OwnedEvent::Start(OwnedTag::Item));
	inline_text_to_events(&item.text, events);
	for comment in &item.comments {
		events.push(OwnedEvent::SoftBreak);
		inline_text_to_events(comment, events);
	}
	if !item.children.is_empty() {
		events.push(OwnedEvent::Start(OwnedTag::List(None)));
		for child in &item.children {
			item_to_events(child, events);
		}
		events.push(OwnedEvent::End(OwnedTagEnd::List(false)));
	}
	events.push(OwnedEvent::End(OwnedTagEnd::Item));
}

#[cfg(test)]
mod tests {
	use super::*;

	#[test]
	fn test_parse_simple_items() {
		let seq = Blockers::parse("- task 1\n- task 2");
		assert_eq!(seq.items.len(), 2);
		assert_eq!(seq.items[0].text, "task 1");
		assert_eq!(seq.items[1].text, "task 2");
	}

	#[test]
	fn test_parse_items_with_comments() {
		let content = "- task 1\n  comment on task 1\n  another comment\n- task 2";
		let seq = Blockers::parse(content);
		assert_eq!(seq.items.len(), 2);
		assert_eq!(seq.items[0].text, "task 1");
		assert_eq!(seq.items[0].comments, vec!["comment on task 1", "another comment"]);
		assert_eq!(seq.items[1].text, "task 2");
		assert!(seq.items[1].comments.is_empty());
	}

	#[test]
	fn test_parse_nested_items() {
		let content = "- parent\n  - child 1\n  - child 2";
		let seq = Blockers::parse(content);
		assert_eq!(seq.items.len(), 1);
		assert_eq!(seq.items[0].text, "parent");
		assert_eq!(seq.items[0].children.len(), 2);
		assert_eq!(seq.items[0].children[0].text, "child 1");
		assert_eq!(seq.items[0].children[1].text, "child 2");
	}

	#[test]
	fn test_parse_comments_then_children() {
		let content = "- parent\n  comment\n  - child";
		let seq = Blockers::parse(content);
		assert_eq!(seq.items.len(), 1);
		assert_eq!(seq.items[0].comments, vec!["comment"]);
		assert_eq!(seq.items[0].children.len(), 1);
		assert_eq!(seq.items[0].children[0].text, "child");
	}

	#[test]
	fn test_parse_deeply_nested() {
		let content = "- level 0\n  - level 1\n    - level 2\n      - level 3";
		let seq = Blockers::parse(content);
		assert_eq!(seq.items[0].text, "level 0");
		assert_eq!(seq.items[0].children[0].text, "level 1");
		assert_eq!(seq.items[0].children[0].children[0].text, "level 2");
		assert_eq!(seq.items[0].children[0].children[0].children[0].text, "level 3");
	}

	#[test]
	fn test_serialize_roundtrip() {
		let content = "- task 1\n  comment\n  - child\n- task 2";
		let seq = Blockers::parse(content);
		let serialized = String::from(&seq);
		let reparsed = Blockers::parse(&serialized);
		assert_eq!(seq, reparsed);
	}

	#[test]
	fn test_serialize_nested_roundtrip() {
		let content = "- parent\n  comment on parent\n  - child 1\n    comment on child\n  - child 2\n- sibling";
		let seq = Blockers::parse(content);
		let serialized = String::from(&seq);
		let reparsed = Blockers::parse(&serialized);
		assert_eq!(seq, reparsed);
	}

	#[test]
	fn test_split_blockers_no_marker() {
		let text = "Some content\nwithout blockers";
		let (content, blockers) = split_blockers(text);
		assert_eq!(content, text);
		assert!(blockers.is_empty());
	}

	#[test]
	fn test_split_blockers_with_marker() {
		let text = "Description here\n\n# Blockers\n- task 1\n- task 2";
		let (content, blockers) = split_blockers(text);
		insta::assert_snapshot!(format!("content: {content:?}\nblockers: {}", String::from(&blockers)), @r#"
		content: "Description here\n"
		blockers: - task 1
		- task 2
		"#);
	}

	#[test]
	fn test_blocker_sequence_strips_empty_lines() {
		let content = "\n\n- task 1\n- task 2\n\n\n";
		let seq = Blockers::parse(content);
		let serialized = String::from(&seq);
		insta::assert_snapshot!(serialized, @r"
  - task 1
  - task 2
  ");
	}

	#[test]
	fn test_is_empty() {
		let empty = Blockers::default();
		let with_content = Blockers::parse("- task");
		insta::assert_snapshot!(
			format!("default: {}\nwith_content: {}", empty.is_empty(), with_content.is_empty()),
			@"
		default: true
		with_content: false
		"
		);
	}

	#[test]
	fn test_deepest_issue_ref_simple() {
		let seq = Blockers::parse("- o/r#42");
		let r = seq.deepest_issue_ref().unwrap();
		assert_eq!(r.to_string(), "o/r#42");
	}

	#[test]
	fn test_deepest_issue_ref_nested() {
		let seq = Blockers::parse("- parent\n  - o/r#99");
		let r = seq.deepest_issue_ref().unwrap();
		assert_eq!(r.to_string(), "o/r#99");
	}

	#[test]
	fn test_deepest_issue_ref_none_for_text() {
		let seq = Blockers::parse("- some plain task");
		assert!(seq.deepest_issue_ref().is_none());
	}

	#[test]
	fn test_deepest_issue_ref_parent_ref_with_text_child() {
		let seq = Blockers::parse("- o/r#10\n  - plain task");
		let r = seq.deepest_issue_ref().unwrap();
		assert_eq!(r.to_string(), "o/r#10");
	}

	#[test]
	fn test_issue_ref_blocker_roundtrip_no_escaping() {
		let content = "- #13\n- #42";
		let seq = Blockers::parse(content);
		let serialized = String::from(&seq);
		let reparsed = Blockers::parse(&serialized);
		assert_eq!(seq, reparsed, "structural roundtrip must preserve blocker items");
		insta::assert_snapshot!(serialized, @"
		- #13
		- #42
		");
	}

	#[test]
	fn test_current() {
		let seq = Blockers::parse("- task 1\n- task 2\n- task 3");
		assert_eq!(seq.current().map(|i| i.text.as_str()), Some("task 3"));
	}

	#[test]
	fn test_current_skips_comments() {
		let seq = Blockers::parse("- task 1\n  comment\n- task 2\n  another comment");
		assert_eq!(seq.current().map(|i| i.text.as_str()), Some("task 2"));
		assert_eq!(seq.current().map(|i| i.comments.len()), Some(1));
	}

	#[test]
	fn test_current_with_context_no_hierarchy() {
		let seq = Blockers::parse("- Phase 1\n  - task 1\n- Phase 2\n  - task 2");
		assert_eq!(seq.current_with_context(&[]), Some("Phase 2: task 2".to_string()));
	}

	#[test]
	fn test_current_with_context_with_hierarchy() {
		let seq = Blockers::parse("- Phase 1\n  - task 1");
		let hierarchy = vec!["project".to_string()];
		assert_eq!(seq.current_with_context(&hierarchy), Some("project: Phase 1: task 1".to_string()));
	}

	#[test]
	fn test_add_to_section() {
		let mut seq = Blockers::parse("- Section\n  - task 1");
		seq.add("task 2");
		assert_eq!(String::from(&seq), "- Section\n\t- task 1\n\t- task 2");
	}

	#[test]
	fn test_pop_from_section() {
		let mut seq = Blockers::parse("- Section\n  - task 1\n  - task 2");
		let popped = seq.pop(0);
		assert_eq!(popped, Some("task 2".to_string()));
		assert_eq!(String::from(&seq), "- Section\n\t- task 1");
	}

	#[test]
	fn test_multiple_top_sections() {
		let content = "- A\n  - task a\n- B\n  - task b\n- C\n  - task c";
		let mut seq = Blockers::parse(content);
		assert_eq!(seq.current_with_context(&[]), Some("C: task c".to_string()));
		seq.pop(0);
		assert_eq!(seq.current_with_context(&[]), Some("C".to_string()));
		seq.pop(0);
		assert_eq!(seq.current_with_context(&[]), Some("B: task b".to_string()));
	}

	#[test]
	fn test_add_child_flat() {
		let mut seq = Blockers::parse("- task 1");
		seq.add_child("subtask");
		insta::assert_snapshot!(String::from(&seq), @"
		- task 1
			- subtask
		");
	}

	#[test]
	fn test_set_only_child_preserves_nesting() {
		let mut seq = Blockers::parse("- Section\n  - lonely task");
		seq.set("replacement");
		insta::assert_snapshot!(String::from(&seq), @"
		- Section
			- replacement
		");
	}

	#[test]
	fn test_set_clears_comments() {
		let mut seq = Blockers::parse("- task\n  comment 1\n  comment 2");
		seq.set("replaced");
		assert_eq!(String::from(&seq), "- replaced");
	}

	#[test]
	fn test_pop_with_one_parent_linear_chain() {
		let mut seq = Blockers::parse("- farm tasks\n  - shave yak\n    - get a stool\n      - remember where I left it");
		let popped = seq.pop(1);
		assert_eq!(popped, Some("get a stool".to_string()));
		assert_eq!(seq.current_with_context(&[]), Some("farm tasks: shave yak".to_string()));
	}

	#[test]
	fn test_pop_with_two_parents_linear_chain() {
		let mut seq = Blockers::parse("- farm tasks\n  - shave yak\n    - get a stool\n      - remember where I left it");
		let popped = seq.pop(2);
		assert_eq!(popped, Some("shave yak".to_string()));
		assert_eq!(seq.current_with_context(&[]), Some("farm tasks".to_string()));
	}

	#[test]
	fn test_pop_parents_exceeds_chain() {
		let mut seq = Blockers::parse("- only");
		let before: String = (&seq).into();
		assert!(seq.pop(1).is_none());
		let after: String = (&seq).into();
		assert_eq!(before, after, "sequence must be unchanged when pop fails");
	}
}
