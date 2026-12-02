//! Owned markdown event types for storage.
//!
//! This module provides owned versions of pulldown_cmark events that can be stored
//! in data structures without lifetime concerns. Events are parsed using pulldown_cmark
//! and rendered back to markdown on demand.

use std::{collections::HashMap, fmt};

use pulldown_cmark::{Alignment, BlockQuoteKind, CodeBlockKind, Event, HeadingLevel, LinkType, MetadataBlockKind, Tag, TagEnd};

/// An owned markdown event that can be stored without lifetimes.
/// This is the internal representation - we parse markdown into these and render back on demand.
#[derive(Clone, Debug, PartialEq)]
pub enum OwnedEvent {
	Start(OwnedTag),
	End(OwnedTagEnd),
	Text(String),
	Code(String),
	InlineHtml(String),
	Html(String),
	InlineMath(String),
	DisplayMath(String),
	FootnoteReference(String),
	SoftBreak,
	HardBreak,
	Rule,
	/// Checkbox: raw contents between `[` and `]`.
	/// Standard: `" "` (unchecked), `"x"` (checked).
	/// Custom: anything else (e.g. `"."` for partial).
	CheckBox(String),
}

impl OwnedEvent {
	/// Convert from a pulldown_cmark Event (borrowing the data).
	pub fn from_event(event: Event<'_>) -> Self {
		match event {
			Event::Start(tag) => OwnedEvent::Start(OwnedTag::from_tag(tag)),
			Event::End(tag_end) => OwnedEvent::End(OwnedTagEnd::from_tag_end(tag_end)),
			Event::Text(text) => OwnedEvent::Text(text.into_string()),
			Event::Code(code) => OwnedEvent::Code(code.into_string()),
			Event::InlineHtml(html) => OwnedEvent::InlineHtml(html.into_string()),
			Event::Html(html) => OwnedEvent::Html(html.into_string()),
			Event::InlineMath(math) => OwnedEvent::InlineMath(math.into_string()),
			Event::DisplayMath(math) => OwnedEvent::DisplayMath(math.into_string()),
			Event::FootnoteReference(name) => OwnedEvent::FootnoteReference(name.into_string()),
			Event::SoftBreak => OwnedEvent::SoftBreak,
			Event::HardBreak => OwnedEvent::HardBreak,
			Event::Rule => OwnedEvent::Rule,
			Event::TaskListMarker(checked) => OwnedEvent::CheckBox(if checked { "x" } else { " " }.into()),
		}
	}

	/// Convert back to a pulldown_cmark Event (borrowing from self).
	pub fn to_event(&self) -> Event<'_> {
		match self {
			OwnedEvent::Start(tag) => Event::Start(tag.to_tag()),
			OwnedEvent::End(tag_end) => Event::End(tag_end.to_tag_end()),
			OwnedEvent::Text(text) => Event::Text(text.as_str().into()),
			OwnedEvent::Code(code) => Event::Code(code.as_str().into()),
			OwnedEvent::InlineHtml(html) => Event::InlineHtml(html.as_str().into()),
			OwnedEvent::Html(html) => Event::Html(html.as_str().into()),
			OwnedEvent::InlineMath(math) => Event::InlineMath(math.as_str().into()),
			OwnedEvent::DisplayMath(math) => Event::DisplayMath(math.as_str().into()),
			OwnedEvent::FootnoteReference(name) => Event::FootnoteReference(name.as_str().into()),
			OwnedEvent::SoftBreak => Event::SoftBreak,
			OwnedEvent::HardBreak => Event::HardBreak,
			OwnedEvent::Rule => Event::Rule,
			OwnedEvent::CheckBox(inner) => match inner.as_str() {
				" " => Event::TaskListMarker(false),
				"x" => Event::TaskListMarker(true),
				_ => panic!("CheckBox(\"{inner}\") cannot be converted to Event directly; use prepare_for_render()"),
			},
		}
	}
}

/// An owned tag for Start events.
#[derive(Clone, Debug, PartialEq)]
pub enum OwnedTag {
	Paragraph,
	Heading {
		level: HeadingLevel,
		id: Option<String>,
		classes: Vec<String>,
		attrs: Vec<(String, Option<String>)>,
	},
	BlockQuote(Option<BlockQuoteKind>),
	CodeBlock(OwnedCodeBlockKind),
	HtmlBlock,
	List(Option<u64>),
	Item,
	FootnoteDefinition(String),
	DefinitionList,
	DefinitionListTitle,
	DefinitionListDefinition,
	Table(Vec<Alignment>),
	TableHead,
	TableRow,
	TableCell,
	Emphasis,
	Strong,
	Strikethrough,
	Link {
		link_type: LinkType,
		dest_url: String,
		title: String,
		id: String,
	},
	Image {
		link_type: LinkType,
		dest_url: String,
		title: String,
		id: String,
	},
	MetadataBlock(MetadataBlockKind),
	Superscript,
	Subscript,
}

impl OwnedTag {
	pub fn from_tag(tag: Tag<'_>) -> Self {
		match tag {
			Tag::Paragraph => OwnedTag::Paragraph,
			Tag::Heading { level, id, classes, attrs } => OwnedTag::Heading {
				level,
				id: id.map(|s| s.into_string()),
				classes: classes.into_iter().map(|s| s.into_string()).collect(),
				attrs: attrs.into_iter().map(|(k, v)| (k.into_string(), v.map(|s| s.into_string()))).collect(),
			},
			Tag::BlockQuote(kind) => OwnedTag::BlockQuote(kind),
			Tag::CodeBlock(kind) => OwnedTag::CodeBlock(OwnedCodeBlockKind::from_kind(kind)),
			Tag::HtmlBlock => OwnedTag::HtmlBlock,
			Tag::List(start) => OwnedTag::List(start),
			Tag::Item => OwnedTag::Item,
			Tag::FootnoteDefinition(name) => OwnedTag::FootnoteDefinition(name.into_string()),
			Tag::DefinitionList => OwnedTag::DefinitionList,
			Tag::DefinitionListTitle => OwnedTag::DefinitionListTitle,
			Tag::DefinitionListDefinition => OwnedTag::DefinitionListDefinition,
			Tag::Table(alignments) => OwnedTag::Table(alignments),
			Tag::TableHead => OwnedTag::TableHead,
			Tag::TableRow => OwnedTag::TableRow,
			Tag::TableCell => OwnedTag::TableCell,
			Tag::Emphasis => OwnedTag::Emphasis,
			Tag::Strong => OwnedTag::Strong,
			Tag::Strikethrough => OwnedTag::Strikethrough,
			Tag::Link { link_type, dest_url, title, id } => OwnedTag::Link {
				link_type,
				dest_url: dest_url.into_string(),
				title: title.into_string(),
				id: id.into_string(),
			},
			Tag::Image { link_type, dest_url, title, id } => OwnedTag::Image {
				link_type,
				dest_url: dest_url.into_string(),
				title: title.into_string(),
				id: id.into_string(),
			},
			Tag::MetadataBlock(kind) => OwnedTag::MetadataBlock(kind),
			Tag::Superscript => OwnedTag::Superscript,
			Tag::Subscript => OwnedTag::Subscript,
		}
	}

	pub fn to_tag(&self) -> Tag<'_> {
		match self {
			OwnedTag::Paragraph => Tag::Paragraph,
			OwnedTag::Heading { level, id, classes, attrs } => Tag::Heading {
				level: *level,
				id: id.as_deref().map(Into::into),
				classes: classes.iter().map(|s| s.as_str().into()).collect(),
				attrs: attrs.iter().map(|(k, v)| (k.as_str().into(), v.as_deref().map(Into::into))).collect(),
			},
			OwnedTag::BlockQuote(kind) => Tag::BlockQuote(*kind),
			OwnedTag::CodeBlock(kind) => Tag::CodeBlock(kind.to_kind()),
			OwnedTag::HtmlBlock => Tag::HtmlBlock,
			OwnedTag::List(start) => Tag::List(*start),
			OwnedTag::Item => Tag::Item,
			OwnedTag::FootnoteDefinition(name) => Tag::FootnoteDefinition(name.as_str().into()),
			OwnedTag::DefinitionList => Tag::DefinitionList,
			OwnedTag::DefinitionListTitle => Tag::DefinitionListTitle,
			OwnedTag::DefinitionListDefinition => Tag::DefinitionListDefinition,
			OwnedTag::Table(alignments) => Tag::Table(alignments.clone()),
			OwnedTag::TableHead => Tag::TableHead,
			OwnedTag::TableRow => Tag::TableRow,
			OwnedTag::TableCell => Tag::TableCell,
			OwnedTag::Emphasis => Tag::Emphasis,
			OwnedTag::Strong => Tag::Strong,
			OwnedTag::Strikethrough => Tag::Strikethrough,
			OwnedTag::Link { link_type, dest_url, title, id } => Tag::Link {
				link_type: *link_type,
				dest_url: dest_url.as_str().into(),
				title: title.as_str().into(),
				id: id.as_str().into(),
			},
			OwnedTag::Image { link_type, dest_url, title, id } => Tag::Image {
				link_type: *link_type,
				dest_url: dest_url.as_str().into(),
				title: title.as_str().into(),
				id: id.as_str().into(),
			},
			OwnedTag::MetadataBlock(kind) => Tag::MetadataBlock(*kind),
			OwnedTag::Superscript => Tag::Superscript,
			OwnedTag::Subscript => Tag::Subscript,
		}
	}
}

/// An owned tag end for End events.
#[derive(Clone, Debug, PartialEq)]
pub enum OwnedTagEnd {
	Paragraph,
	Heading(HeadingLevel),
	BlockQuote(Option<BlockQuoteKind>),
	CodeBlock,
	HtmlBlock,
	List(bool),
	Item,
	FootnoteDefinition,
	DefinitionList,
	DefinitionListTitle,
	DefinitionListDefinition,
	Table,
	TableHead,
	TableRow,
	TableCell,
	Emphasis,
	Strong,
	Strikethrough,
	Link,
	Image,
	MetadataBlock(MetadataBlockKind),
	Superscript,
	Subscript,
}

impl OwnedTagEnd {
	pub fn from_tag_end(tag_end: TagEnd) -> Self {
		match tag_end {
			TagEnd::Paragraph => OwnedTagEnd::Paragraph,
			TagEnd::Heading(level) => OwnedTagEnd::Heading(level),
			TagEnd::BlockQuote(kind) => OwnedTagEnd::BlockQuote(kind),
			TagEnd::CodeBlock => OwnedTagEnd::CodeBlock,
			TagEnd::HtmlBlock => OwnedTagEnd::HtmlBlock,
			TagEnd::List(ordered) => OwnedTagEnd::List(ordered),
			TagEnd::Item => OwnedTagEnd::Item,
			TagEnd::FootnoteDefinition => OwnedTagEnd::FootnoteDefinition,
			TagEnd::DefinitionList => OwnedTagEnd::DefinitionList,
			TagEnd::DefinitionListTitle => OwnedTagEnd::DefinitionListTitle,
			TagEnd::DefinitionListDefinition => OwnedTagEnd::DefinitionListDefinition,
			TagEnd::Table => OwnedTagEnd::Table,
			TagEnd::TableHead => OwnedTagEnd::TableHead,
			TagEnd::TableRow => OwnedTagEnd::TableRow,
			TagEnd::TableCell => OwnedTagEnd::TableCell,
			TagEnd::Emphasis => OwnedTagEnd::Emphasis,
			TagEnd::Strong => OwnedTagEnd::Strong,
			TagEnd::Strikethrough => OwnedTagEnd::Strikethrough,
			TagEnd::Link => OwnedTagEnd::Link,
			TagEnd::Image => OwnedTagEnd::Image,
			TagEnd::MetadataBlock(kind) => OwnedTagEnd::MetadataBlock(kind),
			TagEnd::Superscript => OwnedTagEnd::Superscript,
			TagEnd::Subscript => OwnedTagEnd::Subscript,
		}
	}

	pub fn to_tag_end(&self) -> TagEnd {
		match self {
			OwnedTagEnd::Paragraph => TagEnd::Paragraph,
			OwnedTagEnd::Heading(level) => TagEnd::Heading(*level),
			OwnedTagEnd::BlockQuote(kind) => TagEnd::BlockQuote(*kind),
			OwnedTagEnd::CodeBlock => TagEnd::CodeBlock,
			OwnedTagEnd::HtmlBlock => TagEnd::HtmlBlock,
			OwnedTagEnd::List(ordered) => TagEnd::List(*ordered),
			OwnedTagEnd::Item => TagEnd::Item,
			OwnedTagEnd::FootnoteDefinition => TagEnd::FootnoteDefinition,
			OwnedTagEnd::DefinitionList => TagEnd::DefinitionList,
			OwnedTagEnd::DefinitionListTitle => TagEnd::DefinitionListTitle,
			OwnedTagEnd::DefinitionListDefinition => TagEnd::DefinitionListDefinition,
			OwnedTagEnd::Table => TagEnd::Table,
			OwnedTagEnd::TableHead => TagEnd::TableHead,
			OwnedTagEnd::TableRow => TagEnd::TableRow,
			OwnedTagEnd::TableCell => TagEnd::TableCell,
			OwnedTagEnd::Emphasis => TagEnd::Emphasis,
			OwnedTagEnd::Strong => TagEnd::Strong,
			OwnedTagEnd::Strikethrough => TagEnd::Strikethrough,
			OwnedTagEnd::Link => TagEnd::Link,
			OwnedTagEnd::Image => TagEnd::Image,
			OwnedTagEnd::MetadataBlock(kind) => TagEnd::MetadataBlock(*kind),
			OwnedTagEnd::Superscript => TagEnd::Superscript,
			OwnedTagEnd::Subscript => TagEnd::Subscript,
		}
	}
}

/// An owned code block kind.
#[derive(Clone, Debug, PartialEq)]
pub enum OwnedCodeBlockKind {
	Indented,
	Fenced(String),
}

impl OwnedCodeBlockKind {
	pub fn from_kind(kind: CodeBlockKind<'_>) -> Self {
		match kind {
			CodeBlockKind::Indented => OwnedCodeBlockKind::Indented,
			CodeBlockKind::Fenced(info) => OwnedCodeBlockKind::Fenced(info.into_string()),
		}
	}

	pub fn to_kind(&self) -> CodeBlockKind<'_> {
		match self {
			OwnedCodeBlockKind::Indented => CodeBlockKind::Indented,
			OwnedCodeBlockKind::Fenced(info) => CodeBlockKind::Fenced(info.as_str().into()),
		}
	}
}

/// A sequence of owned markdown events.
/// This is the primary type for storing markdown content.
#[derive(Clone, Debug, Default, PartialEq, derive_more::Deref, derive_more::IntoIterator)]
pub struct Events(Vec<OwnedEvent>);
impl Events {
	/// Parse markdown content into events.
	///
	/// Handles checkbox coercion inline: pulldown_cmark turns `\[.\]` into
	/// `Text("[.")` + `Text("] rest")` — we detect this pattern inside list items
	/// and replace with `CheckBox(inner)` + optional `Text(rest)`.
	pub fn parse(content: &str) -> Self {
		use pulldown_cmark::Parser;
		let terminated; // raw-line blocks (html, code) carry their line ending: a text that stops at EOF must not parse apart from the same text re-rendered
		let content = match content.ends_with('\n') || content.is_empty() {
			true => content,
			false => {
				terminated = format!("{content}\n");
				&terminated
			}
		};
		let parser = Parser::new_ext(content, parser_options());
		let mut raw: Vec<OwnedEvent> = Vec::new();
		let mut in_html = false;
		for e in parser.map(OwnedEvent::from_event) {
			match &e {
				OwnedEvent::Start(OwnedTag::HtmlBlock) => in_html = true,
				OwnedEvent::End(OwnedTagEnd::HtmlBlock) => in_html = false,
				OwnedEvent::Text(t) if in_html => {
					assert!(t.trim().is_empty(), "an html block holds Html events alone, got {t:?}");
					continue; // what a tab splits off past its container's column: indentation, not content
				}
				_ => {}
			}
			raw.push(e);
		}

		// Single pass: detect escaped-checkbox patterns and coerce them.
		// After Start(Item) [+ optional Start(Paragraph)], detect:
		//   2-event: Text("[<inner>") + Text("] <rest>")
		//   4-event: Text("[") + Text(<inner>) + Text("]") + Text(" <rest>")
		// Replace with CheckBox(inner) + optional Text(rest).
		let mut events = Vec::with_capacity(raw.len());
		let mut i = 0;
		while i < raw.len() {
			if !matches!(&raw[i], OwnedEvent::Start(OwnedTag::Item)) {
				events.push(raw[i].clone());
				i += 1;
				continue;
			}
			// Push Start(Item)
			events.push(raw[i].clone());
			i += 1;

			// Skip optional Start(Paragraph)
			let had_paragraph = i < raw.len() && matches!(&raw[i], OwnedEvent::Start(OwnedTag::Paragraph));
			if had_paragraph {
				events.push(raw[i].clone());
				i += 1;
			}

			// Already a CheckBox (from TaskListMarker) — skip coercion
			if i < raw.len() && matches!(&raw[i], OwnedEvent::CheckBox(_)) {
				continue;
			}

			// Try 4-event pattern: Text("[") + Text(<inner>) + Text("]") + Text(" <rest>")
			if i + 3 < raw.len()
				&& let (OwnedEvent::Text(open), OwnedEvent::Text(inner), OwnedEvent::Text(close), OwnedEvent::Text(rest)) = (&raw[i], &raw[i + 1], &raw[i + 2], &raw[i + 3])
				&& open == "["
				&& close == "]"
				&& (rest.is_empty() || rest.starts_with(' '))
			{
				events.push(OwnedEvent::CheckBox(inner.clone()));
				let rest = rest.strip_prefix(' ').unwrap_or(rest);
				if !rest.is_empty() {
					events.push(OwnedEvent::Text(rest.to_string()));
				}
				i += 4;
				continue;
			}

			// Try 3-event patterns (two variants from partial escaping):
			//   A: Text("[") + Text(<inner>) + Text("] <rest>")   — \[ escaped, \] joins with rest
			//   B: Text("[<inner>") + Text("]") + Text(" <rest>") — \[ joins with inner, ] separate
			if i + 2 < raw.len() {
				let (a, b, c) = (&raw[i], &raw[i + 1], &raw[i + 2]);
				let matched = if let (OwnedEvent::Text(open), OwnedEvent::Text(inner), OwnedEvent::Text(rest)) = (a, b, c)
					&& open == "[" && let Some(rest) = rest.strip_prefix(']')
					&& (rest.is_empty() || rest.starts_with(' '))
				{
					Some((inner.clone(), rest.strip_prefix(' ').unwrap_or(rest).to_string()))
				} else if let (OwnedEvent::Text(first), OwnedEvent::Text(close), OwnedEvent::Text(rest)) = (a, b, c)
					&& let Some(inner) = first.strip_prefix('[')
					&& close == "]" && (rest.is_empty() || rest.starts_with(' '))
				{
					Some((inner.to_string(), rest.strip_prefix(' ').unwrap_or(rest).to_string()))
				} else {
					None
				};
				if let Some((inner, rest)) = matched {
					events.push(OwnedEvent::CheckBox(inner));
					if !rest.is_empty() {
						events.push(OwnedEvent::Text(rest));
					}
					i += 3;
					continue;
				}
			}

			// Try 2-event pattern: Text("[<inner>") + Text("] <rest>")
			if i + 1 < raw.len()
				&& let (OwnedEvent::Text(first), OwnedEvent::Text(second)) = (&raw[i], &raw[i + 1])
				&& let Some(inner) = first.strip_prefix('[')
				&& let Some(rest) = second.strip_prefix(']')
				&& (rest.is_empty() || rest.starts_with(' '))
			{
				events.push(OwnedEvent::CheckBox(inner.to_string()));
				let rest = rest.strip_prefix(' ').unwrap_or(rest);
				if !rest.is_empty() {
					events.push(OwnedEvent::Text(rest.to_string()));
				}
				i += 2;
				continue;
			}
			// No pattern matched — continue normally
		}

		// Normalize loose list items to tight: strip Paragraph wrappers inside Items,
		// replace End(Paragraph)+Start(Paragraph) boundaries with SoftBreak.
		// This ensures loose and tight lists produce identical event structure.
		let events = normalize_list_items_tight(events);
		let events = preserve_paragraph_spacing(events);

		split_blockers_from_checkboxes(events).into()
	}
}

//#[codestyle::skip(swappable-args)]
/// Append `content` to `out`, prefixing each line with `prefix`.
/// Preserves trailing newline from content.
pub fn indent_into(out: &mut String, content: &str, prefix: &str) {
	for line in content.lines() {
		if line.is_empty() {
			out.push('\n');
		} else {
			out.push_str(prefix);
			out.push_str(line);
			out.push('\n');
		}
	}
}
/// Re-express a span lifted out of a list item as a standalone markdown block.
///
/// Item interiors use the tight convention (`normalize_list_items_tight`): paragraph wrappers
/// stripped, `SoftBreak` standing in for a paragraph boundary. A body that has to render on its
/// own — a GitHub issue body, a comment — needs the block convention instead, and must land on
/// exactly the events that parsing that rendered text back would produce, or local and remote
/// never compare equal.
pub fn as_standalone_block(events: Vec<OwnedEvent>) -> Events {
	let block: Events = preserve_paragraph_spacing(wrap_inline_in_paragraphs(events)).into();
	Events::parse(&String::from(block)) // what continued the title line inside the item can open a block on its own: `<img …/>` is an `HtmlBlock` there
}
/// The source line each list item opens on, in document order — `Events::parse` never adds or drops
/// a `Start(Item)`, so the n-th one here is the n-th one there.
pub fn item_source_lines(content: &str) -> Vec<&str> {
	pulldown_cmark::Parser::new_ext(content, parser_options())
		.into_offset_iter()
		.filter(|(e, _)| matches!(e, pulldown_cmark::Event::Start(pulldown_cmark::Tag::Item)))
		.map(|(_, range)| content[range.start..].trim_start().lines().next().expect("an item spans at least its own line")) // under tab indent the range can open on the preceding newline
		.collect()
}

/// Preserve blank lines between block elements by inserting `Html("\n")` after `End(Paragraph)`; before a `Rule` it is what keeps the paragraph from reading as a setext heading.
///
/// `newlines_after_paragraph: 1` in cmark options means `End(P)` only emits 1 newline.
/// When followed by another block element (Start(P), Start(Heading), etc.), the original blank line
/// is lost. We restore it by inserting a raw `\n` event, so the final output has 2 newlines (blank line).
///
/// Skipped inside list items — list item spacing is handled by normalization and cmark itself.
/// Skipped when next event is `End(...)` — that means we're exiting a scope, not starting a new block.
fn preserve_paragraph_spacing(events: Vec<OwnedEvent>) -> Vec<OwnedEvent> {
	let mut out = Vec::with_capacity(events.len());
	let mut item_depth = 0usize;
	for i in 0..events.len() {
		match &events[i] {
			OwnedEvent::Start(OwnedTag::Item) => item_depth += 1,
			OwnedEvent::End(OwnedTagEnd::Item) => item_depth -= 1,
			_ => {}
		}
		out.push(events[i].clone());
		if item_depth == 0 && matches!(&events[i], OwnedEvent::End(OwnedTagEnd::Paragraph)) && matches!(events.get(i + 1), Some(OwnedEvent::Start(_) | OwnedEvent::Rule)) {
			out.push(OwnedEvent::Html("\n".to_string()));
		}
	}
	out
}

fn wrap_inline_in_paragraphs(events: Vec<OwnedEvent>) -> Vec<OwnedEvent> {
	// Close the paragraph we opened, dropping the breaks that trail it: a `SoftBreak` before a
	// block boundary is `normalize_list_items_tight`'s bridge marker, and the boundary itself
	// already carries that meaning. Keeping both is what grew a blank line per round-trip.
	fn close(out: &mut Vec<OwnedEvent>) {
		while matches!(out.last(), Some(OwnedEvent::SoftBreak)) {
			out.pop();
		}
		match out.last() {
			Some(OwnedEvent::Start(OwnedTag::Paragraph)) => drop(out.pop()),
			_ => out.push(OwnedEvent::End(OwnedTagEnd::Paragraph)),
		}
	}

	let mut out = Vec::with_capacity(events.len() + 2);
	let mut in_inline = false;
	// Wrapping inside any block container — a list item, or a paragraph the span already carries —
	// either turns lists loose again on the next render, or nests a paragraph in a paragraph.
	let mut block_depth = 0usize;

	for ev in events {
		let inline = matches!(
			&ev,
			OwnedEvent::Text(_)
				| OwnedEvent::Code(_)
				| OwnedEvent::InlineHtml(_)
				| OwnedEvent::InlineMath(_)
				| OwnedEvent::SoftBreak
				| OwnedEvent::HardBreak
				| OwnedEvent::Start(OwnedTag::Emphasis)
				| OwnedEvent::End(OwnedTagEnd::Emphasis)
				| OwnedEvent::Start(OwnedTag::Strong)
				| OwnedEvent::End(OwnedTagEnd::Strong)
				| OwnedEvent::Start(OwnedTag::Strikethrough)
				| OwnedEvent::End(OwnedTagEnd::Strikethrough)
				| OwnedEvent::Start(OwnedTag::Link { .. })
				| OwnedEvent::End(OwnedTagEnd::Link)
				| OwnedEvent::Start(OwnedTag::Image { .. })
				| OwnedEvent::End(OwnedTagEnd::Image)
		);
		// A span sliced at a comment marker can start mid-paragraph, leaving an `End` whose `Start`
		// belongs to the stream we were lifted out of. That scope is not ours to close.
		if !inline && matches!(ev, OwnedEvent::End(_)) && block_depth == 0 {
			continue;
		}
		let wrappable = inline && block_depth == 0;
		if wrappable && !in_inline {
			out.push(OwnedEvent::Start(OwnedTag::Paragraph));
			in_inline = true;
		} else if !wrappable && in_inline {
			close(&mut out);
			in_inline = false;
		}
		if !inline {
			match &ev {
				OwnedEvent::Start(_) => block_depth += 1,
				OwnedEvent::End(_) => block_depth -= 1,
				_ => {}
			}
		}
		out.push(ev);
	}
	if in_inline {
		close(&mut out);
	}
	out
}
/// Normalize the first paragraph in each loose list item to match tight structure.
///
/// In loose lists, pulldown_cmark wraps the title in a paragraph:
///   `Start(Item), Start(P₁), CheckBox/Text, End(P₁), Start(P₂), body, End(P₂), ...`
/// Tight items have no paragraph wrapper on the title:
///   `Start(Item), CheckBox/Text, SoftBreak, body text, ...`
///
/// This pass strips `Start(P₁)` and converts the `End(P₁)` boundary to `SoftBreak`
/// (when followed by more content). All subsequent paragraphs are preserved —
/// they provide block-level structure around elements like `Rule`, code blocks, etc.
fn normalize_list_items_tight(events: Vec<OwnedEvent>) -> Vec<OwnedEvent> {
	// Per-item state:
	//   Pending — haven't seen first Start(P) yet
	//   InFirst — inside stripped first paragraph, waiting for its End(P)
	//   Done    — first paragraph handled, pass everything through
	#[derive(Clone, Copy)]
	enum State {
		Pending,
		InFirst,
		Done,
	}

	let mut out = Vec::with_capacity(events.len());
	let mut stack: Vec<State> = Vec::new();

	let mut i = 0;
	while i < events.len() {
		match &events[i] {
			OwnedEvent::Start(OwnedTag::Item) => {
				stack.push(State::Pending);
				out.push(events[i].clone());
				i += 1;
			}
			OwnedEvent::End(OwnedTagEnd::Item) => {
				stack.pop();
				out.push(events[i].clone());
				i += 1;
			}
			// First Start(Paragraph) in a pending item → strip it
			OwnedEvent::Start(OwnedTag::Paragraph) if matches!(stack.last(), Some(State::Pending)) => {
				*stack.last_mut().unwrap() = State::InFirst;
				i += 1; // strip Start(P₁)
			}
			// End(Paragraph) closing the first (stripped) paragraph
			OwnedEvent::End(OwnedTagEnd::Paragraph) if matches!(stack.last(), Some(State::InFirst)) => {
				*stack.last_mut().unwrap() = State::Done;
				if matches!(events.get(i + 1), Some(OwnedEvent::Start(OwnedTag::Paragraph))) {
					// Followed by body paragraph → SoftBreak to bridge title and body
					out.push(OwnedEvent::SoftBreak);
				}
				i += 1; // strip End(P₁)
			}
			_ => {
				out.push(events[i].clone());
				i += 1;
			}
		}
	}
	out
}

/// Split a list after a `# Blockers` heading at the point where checkbox items begin.
///
/// pulldown_cmark merges all consecutive `- ` items into a single list, even when
/// some are plain blocker items and some are checkbox items from a semantically separate list.
/// We split them, but ONLY when all conditions are met:
/// 1. A `Marker::BlockersSection` heading immediately precedes the list
/// 2. The list starts with non-checkbox items (the actual blockers)
/// 3. At some point checkbox items begin — that's where we split
///
/// Any checkbox item after a blockers heading is NOT a blocker — it's either a linked
/// child issue or implicitly a new issue request.
///
/// Milestone lists (where checkboxes and plain refs coexist) are left intact.
fn split_blockers_from_checkboxes(events: Vec<OwnedEvent>) -> Vec<OwnedEvent> {
	let mut out = Vec::with_capacity(events.len());
	let mut i = 0;

	while i < events.len() {
		if !matches!(&events[i], OwnedEvent::Start(OwnedTag::List(_))) {
			out.push(events[i].clone());
			i += 1;
			continue;
		}

		let list_start_event = events[i].clone();
		let list_end = find_matching_end_list(&events, i);

		// Check condition 1: is this list immediately preceded by a BlockersSection heading?
		if !preceded_by_blockers_heading(&out) {
			// Not a blockers list — pass through unchanged, but recurse into nested lists
			out.push(events[i].clone());
			i += 1;
			continue;
		}

		// Walk items at depth=1, record (start_idx, end_idx, has_checkbox)
		let mut items: Vec<(usize, usize, bool)> = Vec::new();
		let mut depth = 0;
		let mut j = i;
		while j < list_end {
			match &events[j] {
				OwnedEvent::Start(OwnedTag::List(_)) => depth += 1,
				OwnedEvent::End(OwnedTagEnd::List(_)) => depth -= 1,
				OwnedEvent::Start(OwnedTag::Item) if depth == 1 => {
					let item_start = j;
					let item_end = find_matching_end_item(&events, j);
					let has_cb = item_has_checkbox(&events[item_start..item_end]);
					items.push((item_start, item_end, has_cb));
					j = item_end;
					continue;
				}
				_ => {}
			}
			j += 1;
		}

		// Need both blocker items (non-checkbox) and checkbox items to split
		let has_blocker = items.iter().any(|(_, _, has_cb)| !*has_cb);
		let has_checkbox = items.iter().any(|(_, _, has_cb)| *has_cb);

		if !has_blocker || !has_checkbox {
			out.push(events[i].clone());
			i += 1;
			continue;
		}

		// Split: non-checkbox items → blocker list, checkbox items → child issues list
		out.push(list_start_event.clone());
		for &(item_start, item_end, has_cb) in &items {
			if !has_cb {
				out.extend(events[item_start..item_end].iter().cloned());
			}
		}
		out.push(OwnedEvent::End(OwnedTagEnd::List(false)));

		// `---` marks where the Blockers section ends: without it the two lists would
		// render adjacent and re-merge into one on the next parse.
		out.push(OwnedEvent::Rule);

		out.push(list_start_event.clone());
		for &(item_start, item_end, has_cb) in &items {
			if has_cb {
				out.extend(events[item_start..item_end].iter().cloned());
			}
		}
		out.push(OwnedEvent::End(OwnedTagEnd::List(false)));

		i = list_end;
	}

	out
}

/// Check whether the events accumulated so far end with a Blockers section heading
/// (a heading whose text is `blockers`/`blocker`, case-insensitive, optionally with a trailing `:`).
fn preceded_by_blockers_heading(out: &[OwnedEvent]) -> bool {
	// Walk backwards: expect End(Heading), then text events, then Start(Heading)
	let Some(last) = out.last() else { return false };
	let OwnedEvent::End(OwnedTagEnd::Heading(level)) = last else { return false };

	// Collect heading text by walking backwards past the End(Heading)
	let mut heading_text = String::new();
	let mut found_start = false;
	for ev in out[..out.len() - 1].iter().rev() {
		match ev {
			OwnedEvent::Start(OwnedTag::Heading { level: start_level, .. }) if start_level == level => {
				found_start = true;
				break;
			}
			OwnedEvent::Text(t) => {
				// Prepend (since we're walking backwards)
				heading_text.insert_str(0, t);
			}
			_ => break, // unexpected event inside heading
		}
	}
	if !found_start {
		return false;
	}

	let content_lower = heading_text.trim().to_ascii_lowercase();
	let content = content_lower.trim_end_matches(':');
	content == "blockers" || content == "blocker"
}

fn find_matching_end_list(events: &[OwnedEvent], start: usize) -> usize {
	let mut depth = 0;
	for (j, ev) in events[start..].iter().enumerate() {
		match ev {
			OwnedEvent::Start(OwnedTag::List(_)) => depth += 1,
			OwnedEvent::End(OwnedTagEnd::List(_)) => {
				depth -= 1;
				if depth == 0 {
					return start + j + 1;
				}
			}
			_ => {}
		}
	}
	events.len()
}

fn find_matching_end_item(events: &[OwnedEvent], start: usize) -> usize {
	let mut depth = 0;
	for (j, ev) in events[start..].iter().enumerate() {
		match ev {
			OwnedEvent::Start(OwnedTag::Item) => depth += 1,
			OwnedEvent::End(OwnedTagEnd::Item) => {
				depth -= 1;
				if depth == 0 {
					return start + j + 1;
				}
			}
			_ => {}
		}
	}
	events.len()
}

fn item_has_checkbox(item_events: &[OwnedEvent]) -> bool {
	let mut i = 0;
	if matches!(item_events.get(i), Some(OwnedEvent::Start(OwnedTag::Item))) {
		i += 1;
	}
	matches!(item_events.get(i), Some(OwnedEvent::CheckBox(_)))
}

fn parser_options() -> pulldown_cmark::Options {
	pulldown_cmark::Options::ENABLE_TASKLISTS | pulldown_cmark::Options::ENABLE_STRIKETHROUGH
}

fn cmark_options() -> pulldown_cmark_to_cmark::Options<'static> {
	pulldown_cmark_to_cmark::Options {
		list_token: '-',
		newlines_after_headline: 1,
		newlines_after_paragraph: 1,
		..Default::default()
	}
}

/// Convert `&[OwnedEvent]` to `Vec<Event>` ready for `pulldown_cmark_to_cmark`.
///
/// Handles:
/// 1. `CheckBox(" ")`/`CheckBox("x")` → `TaskListMarker`
/// 2. Custom `CheckBox` → escaped `Text("[<inner>\] ")`
/// 3. Loose-list spacing: inserts `Html("\n")` between items in lists that contain checkboxes
fn prepare_for_render(events: &[OwnedEvent]) -> Vec<Event<'_>> {
	let mut out = Vec::with_capacity(events.len());

	// Identify which list ranges contain checkboxes (for loose inter-item spacing).
	struct ListInfo {
		start_idx: usize,
		has_checkbox: bool,
	}
	let mut list_stack: Vec<ListInfo> = Vec::new();
	let mut checkbox_lists: Vec<(usize, usize)> = Vec::new();

	for (i, ev) in events.iter().enumerate() {
		match ev {
			OwnedEvent::Start(OwnedTag::List(_)) => {
				list_stack.push(ListInfo { start_idx: i, has_checkbox: false });
			}
			OwnedEvent::CheckBox(_) =>
				if let Some(info) = list_stack.last_mut() {
					info.has_checkbox = true;
				},
			OwnedEvent::End(OwnedTagEnd::List(_)) =>
				if let Some(info) = list_stack.pop()
					&& info.has_checkbox
				{
					checkbox_lists.push((info.start_idx, i));
				},
			_ => {}
		}
	}

	// Build a set of Item end indices where we should insert Html("\n") for loose spacing.
	let mut loose_item_ends: std::collections::HashSet<usize> = std::collections::HashSet::new();
	for (list_start, list_end) in &checkbox_lists {
		let mut depth = 0;
		let mut item_ends = Vec::new();
		for (i, ev) in events[*list_start..=*list_end].iter().enumerate() {
			let abs_i = list_start + i;
			match ev {
				OwnedEvent::Start(OwnedTag::List(_)) => depth += 1,
				OwnedEvent::End(OwnedTagEnd::List(_)) => depth -= 1,
				OwnedEvent::End(OwnedTagEnd::Item) if depth == 1 => item_ends.push(abs_i),
				_ => {}
			}
		}
		if item_ends.len() > 1 {
			for &idx in &item_ends[..item_ends.len() - 1] {
				loose_item_ends.insert(idx);
			}
		}
	}

	let cuts = markup_cuts(events);
	fn pieces<'t>(t: &'t str, at: Option<&Vec<usize>>) -> impl Iterator<Item = &'t str> {
		let mut at: Vec<usize> = at.into_iter().flatten().copied().chain([0, t.len()]).collect();
		at.sort_unstable();
		at.dedup();
		(0..at.len() - 1).map(move |w| &t[at[w]..at[w + 1]])
	}
	let mut item_depth = 0usize;
	let mut in_code_block = false;
	let mut after_inline = false;
	for (i, ev) in events.iter().enumerate() {
		match ev {
			OwnedEvent::Start(OwnedTag::Item) => item_depth += 1,
			OwnedEvent::End(OwnedTagEnd::Item) => item_depth -= 1,
			OwnedEvent::Start(OwnedTag::CodeBlock(_)) => in_code_block = true,
			OwnedEvent::End(OwnedTagEnd::CodeBlock) => in_code_block = false,
			_ => {}
		}
		// a heading opening right after a title line would otherwise be written onto it
		if item_depth > 0 && after_inline && matches!(ev, OwnedEvent::Start(OwnedTag::Heading { .. })) {
			out.push(Event::SoftBreak);
		}
		// an item's leading inline line becomes its own paragraph once a paragraph follows it, else the
		// writer reads the item as loose and leaves a blank line before the body
		if item_depth > 0 && after_inline && matches!(ev, OwnedEvent::Start(OwnedTag::Paragraph)) {
			let start = out.iter().rposition(|e| matches!(e, Event::Start(pulldown_cmark::Tag::Item))).expect("inside an item") + 1;
			if out[start..].iter().all(|e| !matches!(e, Event::Start(_) | Event::End(_))) {
				if matches!(out.last(), Some(Event::SoftBreak)) {
					out.pop();
				}
				out.insert(start, Event::Start(pulldown_cmark::Tag::Paragraph));
				out.push(Event::End(pulldown_cmark::TagEnd::Paragraph));
			}
		}
		after_inline = matches!(
			ev,
			OwnedEvent::Text(_) | OwnedEvent::Code(_) | OwnedEvent::InlineHtml(_) | OwnedEvent::CheckBox(_) | OwnedEvent::SoftBreak
		);
		match ev {
			OwnedEvent::CheckBox(inner) => match inner.as_str() {
				" " => out.push(Event::TaskListMarker(false)),
				"x" => out.push(Event::TaskListMarker(true)),
				_ => out.push(Event::Text(format!("[{inner}] ").into())),
			},
			OwnedEvent::Text(t) if !in_code_block =>
				for (k, piece) in pieces(t, cuts.get(&i)).enumerate() {
					match k == 0 && piece.strip_prefix('#').is_some_and(|r| r.starts_with(|c: char| c.is_ascii_digit())) && !piece.contains('|') {
						true => out.push(Event::InlineHtml(piece.into())), // the writer escapes any text opening on `#`, but `#` before a digit can't open a heading: `#2` is an issue ref
						false => out.push(Event::Text(piece.into())),
					}
				},
			_ => out.push(ev.to_event()),
		}
		if loose_item_ends.contains(&i) {
			out.push(Event::Html("\n".into()));
		}
	}

	out
}

/// Byte offsets, per `Text` event, before which a char would open markup where it stands. The writer
/// escapes only a `Text`'s first char, leaning on pulldown-cmark splitting text at each delimiter it
/// read; `Events` merges those splits back, so the cuts restore them.
fn markup_cuts(events: &[OwnedEvent]) -> HashMap<usize, Vec<usize>> {
	struct Run {
		event: usize,
		bytes: std::ops::Range<usize>,
		delim: char,
		opens: bool,
		closes: bool,
	}
	// CommonMark's flanking rules; `None` is another event's char, so both readings count
	fn flanking(delim: char, prev: Option<char>, next: Option<char>) -> (bool, bool) {
		let ws = |c: char| c.is_whitespace();
		let punct = |c: char| !c.is_alphanumeric() && !c.is_whitespace();
		let mut out = (false, false);
		for p in prev.map_or(vec!['a', '!'], |c| vec![c]) {
			for n in next.map_or(vec!['a', '!'], |c| vec![c]) {
				let left = !ws(n) && (!punct(n) || ws(p) || punct(p));
				let right = !ws(p) && (!punct(p) || ws(n) || punct(n));
				let (opens, closes) = match delim {
					'_' => (left && (!right || punct(p)), right && (!left || punct(n))),
					_ => (left, right),
				};
				out = (out.0 || opens, out.1 || closes);
			}
		}
		out
	}

	let mut cuts: HashMap<usize, Vec<usize>> = HashMap::new();
	let mut runs: Vec<Run> = Vec::new();
	let mut emphasis_in_scope = false;
	let mut in_code_block = false;
	let close_scope = |runs: &mut Vec<Run>, emphasis_in_scope: &mut bool, cuts: &mut HashMap<usize, Vec<usize>>| {
		for delim in ['*', '_'] {
			let of: Vec<&Run> = runs.iter().filter(|r| r.delim == delim).collect();
			// the writer draws emphasis with `*`
			let pairs = (delim == '*' && *emphasis_in_scope) || of.iter().enumerate().any(|(a, r)| r.opens && of[a + 1..].iter().any(|r| r.closes));
			if pairs {
				for r in of.into_iter().filter(|r| r.opens || r.closes) {
					cuts.entry(r.event).or_default().extend(r.bytes.clone());
				}
			}
		}
		runs.clear();
		*emphasis_in_scope = false;
	};
	for (i, ev) in events.iter().enumerate() {
		match ev {
			OwnedEvent::Start(OwnedTag::CodeBlock(_)) => in_code_block = true,
			OwnedEvent::End(OwnedTagEnd::CodeBlock) => in_code_block = false,
			_ => {}
		}
		match ev {
			OwnedEvent::Text(t) if !in_code_block => {
				let chars: Vec<(usize, char)> = t.char_indices().collect();
				let mut k = 0;
				while k < chars.len() {
					let (at, c) = chars[k];
					let prev = k.checked_sub(1).map(|p| chars[p].1);
					let next = chars.get(k + 1).map(|&(_, n)| n);
					match c {
						'*' | '_' => {
							let end = chars[k..].iter().position(|&(_, x)| x != c).map_or(chars.len(), |len| k + len);
							let (opens, closes) = flanking(c, prev, chars.get(end).map(|&(_, n)| n));
							runs.push(Run {
								event: i,
								bytes: at..chars.get(end).map_or(t.len(), |&(b, _)| b),
								delim: c,
								opens,
								closes,
							});
							k = end;
							continue;
						}
						'`' | '[' => cuts.entry(i).or_default().push(at),
						'\\' if next.is_none_or(|n| n.is_ascii_punctuation()) => cuts.entry(i).or_default().push(at),
						'<' if next.is_none_or(|n| n.is_ascii_alphabetic() || matches!(n, '/' | '!' | '?')) => cuts.entry(i).or_default().push(at),
						_ => {}
					}
					k += 1;
				}
			}
			OwnedEvent::Start(OwnedTag::Emphasis | OwnedTag::Strong) | OwnedEvent::End(OwnedTagEnd::Emphasis | OwnedTagEnd::Strong) => emphasis_in_scope = true,
			OwnedEvent::Start(OwnedTag::Strikethrough | OwnedTag::Link { .. } | OwnedTag::Image { .. })
			| OwnedEvent::End(OwnedTagEnd::Strikethrough | OwnedTagEnd::Link | OwnedTagEnd::Image)
			| OwnedEvent::Code(_)
			| OwnedEvent::InlineHtml(_)
			| OwnedEvent::InlineMath(_)
			| OwnedEvent::FootnoteReference(_)
			| OwnedEvent::SoftBreak
			| OwnedEvent::HardBreak
			| OwnedEvent::CheckBox(_)
			| OwnedEvent::Text(_) => {}
			_ => close_scope(&mut runs, &mut emphasis_in_scope, &mut cuts),
		}
	}
	close_scope(&mut runs, &mut emphasis_in_scope, &mut cuts);
	cuts
}

/// Render a slice of `OwnedEvent`s to markdown using the shared cmark options.
fn render_events(events: &[OwnedEvent]) -> String {
	let prepared = prepare_for_render(events);
	let mut output = String::new();
	pulldown_cmark_to_cmark::cmark_with_options(prepared.into_iter(), &mut output, cmark_options()).expect("markdown rendering should not fail");
	output
}

impl From<Events> for String {
	fn from(events: Events) -> Self {
		render_events(&events)
	}
}

impl fmt::Display for Events {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		write!(f, "{}", render_events(self))
	}
}

/// Adjacent `Text`s are merged: pulldown-cmark splits the same text differently by container (a code block's lines inside a list item, not outside), and equality must not see it.
impl From<Vec<OwnedEvent>> for Events {
	fn from(events: Vec<OwnedEvent>) -> Self {
		let mut merged: Vec<OwnedEvent> = Vec::with_capacity(events.len());
		for e in events {
			match (merged.last_mut(), e) {
				(Some(OwnedEvent::Text(prev)), OwnedEvent::Text(next)) => prev.push_str(&next),
				(_, e) => merged.push(e),
			}
		}
		Self(merged)
	}
}

impl From<String> for Events {
	fn from(s: String) -> Self {
		Self::parse(&s)
	}
}

impl From<&str> for Events {
	fn from(s: &str) -> Self {
		Self::parse(s)
	}
}

#[cfg(test)]
mod tests {
	use super::*;

	#[test]
	fn test_parse_simple_text() {
		let events = Events::parse("Hello world");
		assert!(!events.is_empty());
		let rendered: String = events.into();
		assert!(rendered.contains("Hello world"));
	}

	#[test]
	fn test_parse_with_formatting() {
		let events = Events::parse("Hello **bold** and `code`");
		let rendered: String = events.into();
		assert!(rendered.contains("Hello"));
		assert!(rendered.contains("bold"));
		assert!(rendered.contains("code"));
	}

	#[test]
	fn test_roundtrip_simple() {
		let original = "Simple paragraph.";
		let events = Events::parse(original);
		let rendered: String = events.into();
		assert!(rendered.contains("Simple paragraph"));
	}

	#[test]
	fn test_empty() {
		let events = Events::default();
		assert!(events.is_empty());
		assert_eq!(events.len(), 0);
	}

	#[test]
	fn blockers_list_split_from_child_issues() {
		// After # Blockers heading, non-checkbox items then child issue items (checkbox + issue marker) → split
		let events = Events::parse("# Blockers\n- a\n- b\n- [ ] item <!-- https://github.com/o/r/issues/1 -->\n");
		let list_count = events.iter().filter(|e| matches!(e, OwnedEvent::Start(OwnedTag::List(_)))).count();
		assert_eq!(list_count, 2, "blockers + child issue tight should split into 2 lists");

		let events = Events::parse("# Blockers\n- a\n- b\n\n- [ ] item <!-- https://github.com/o/r/issues/1 -->\n");
		let list_count = events.iter().filter(|e| matches!(e, OwnedEvent::Start(OwnedTag::List(_)))).count();
		assert_eq!(list_count, 2, "blockers + child issue loose should split into 2 lists");
	}

	#[test]
	fn blockers_with_checkbox_no_marker_splits() {
		// Checkbox items after blockers heading are NOT blockers — they always split out
		let events = Events::parse("# Blockers\n- a\n- b\n- [ ] just a checkbox item\n");
		let list_count = events.iter().filter(|e| matches!(e, OwnedEvent::Start(OwnedTag::List(_)))).count();
		assert_eq!(list_count, 2, "checkbox items after blockers heading must split into separate list");
	}

	#[test]
	fn milestone_mixed_list_stays_unified() {
		// Milestone: checkbox + plain ref in same list → must NOT split
		let events = Events::parse("- [ ] one item\n- ref in the same list\n");
		let list_count = events.iter().filter(|e| matches!(e, OwnedEvent::Start(OwnedTag::List(_)))).count();
		assert_eq!(list_count, 1, "milestone mixed tight should stay as 1 list");

		let events = Events::parse("- [ ] one item\n\n- ref in the same list\n");
		let list_count = events.iter().filter(|e| matches!(e, OwnedEvent::Start(OwnedTag::List(_)))).count();
		assert_eq!(list_count, 1, "milestone mixed loose should stay as 1 list");
	}

	#[test]
	fn non_blockers_mixed_list_stays_unified() {
		// Mixed list without blockers heading → must NOT split
		let events = Events::parse("- a\n- [ ] item\n");
		let list_count = events.iter().filter(|e| matches!(e, OwnedEvent::Start(OwnedTag::List(_)))).count();
		assert_eq!(list_count, 1, "mixed list without heading should stay as 1 list");
	}

	#[test]
	fn blockers_all_checkbox_stays_unified() {
		// # Blockers followed by all-checkbox list → no split needed
		let events = Events::parse("# Blockers\n- [ ] a\n- [ ] b\n");
		let list_count = events.iter().filter(|e| matches!(e, OwnedEvent::Start(OwnedTag::List(_)))).count();
		assert_eq!(list_count, 1, "all-checkbox list after blockers heading should stay as 1 list");
	}

	#[test]
	fn loose_list_no_padding_before_body() {
		let input = "- [ ] item\n\n  body text\n";
		let rendered: String = Events::parse(input).into();
		insta::assert_snapshot!(rendered, @"
		- [ ] item
		  body text
		");
	}

	#[test]
	fn rule_inside_list_item_survives_normalization() {
		let loose = "- item\n\n  body\n\n  ---\n\n  after rule\n";
		let rendered: String = Events::parse(loose).into();
		assert!(rendered.contains("---"), "Rule must survive normalization");
	}

	#[test]
	fn paragraph_spacing_preserved_at_top_level() {
		// User content with blank line between paragraphs
		let input = "First paragraph\n\nSecond paragraph\n";
		let rendered: String = Events::parse(input).into();
		insta::assert_snapshot!(rendered, @r"
		First paragraph

		Second paragraph
		");
	}

	#[test]
	fn paragraph_spacing_not_added_inside_list_items() {
		// Inside list items, spacing should NOT be added
		let input = "- [ ] item\n\n  body text\n\n  more body\n";
		let rendered: String = Events::parse(input).into();
		insta::assert_snapshot!(rendered, @r"
		- [ ] item
		  body text
		  more body
		");
	}

	#[test]
	fn blockers_split_is_roundtrip_stable() {
		// The inserted `---` must keep the two lists separate in rendered text,
		// so a reparse doesn't merge them back and re-split.
		let events = Events::parse("# Blockers\n- a\n- b\n- [ ] item <!-- https://github.com/o/r/issues/1 -->\n");
		let rendered: String = events.clone().into();
		assert!(rendered.contains("---"), "rendered split must contain the `---` terminator: {rendered}");
		let reparsed = Events::parse(&rendered);
		assert_eq!(*events, *reparsed, "reparse of rendered output must be a fixpoint");
	}

	#[test]
	fn blockers_starts_with_checkbox_splits() {
		// # Blockers where first item is checkbox → still splits (checkbox items are never blockers)
		let events = Events::parse("# Blockers\n- [ ] a\n- b\n");
		let list_count = events.iter().filter(|e| matches!(e, OwnedEvent::Start(OwnedTag::List(_)))).count();
		assert_eq!(list_count, 2, "checkbox-first blockers list should split");
	}
}
