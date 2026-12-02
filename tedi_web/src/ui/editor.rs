//! Markdown being written, as GitHub's comment box: Write and Preview, a toolbar formatting the selection, and
//! the same by keys. A format is typed into the field, so its own undo takes it back.

use std::ops::Range;

use dioxus::{prelude::*, web::WebEventExt as _};
use strum::IntoEnumIterator as _;
use wasm_bindgen::JsCast as _;

use super::{
	icons::{Glyph, Icon},
	issue::Markdown,
};

#[derive(Clone, Copy, PartialEq, strum::EnumIter)]
enum Format {
	Heading,
	Bold,
	Italic,
	Quote,
	Code,
	Link,
	Bullets,
	Numbers,
	Tasks,
}
impl Format {
	fn glyph(self) -> Glyph {
		match self {
			Format::Heading => Glyph::Heading,
			Format::Bold => Glyph::Bold,
			Format::Italic => Glyph::Italic,
			Format::Quote => Glyph::Quote,
			Format::Code => Glyph::Code,
			Format::Link => Glyph::Link,
			Format::Bullets => Glyph::Bullets,
			Format::Numbers => Glyph::Numbers,
			Format::Tasks => Glyph::Tasks,
		}
	}

	fn title(self) -> &'static str {
		match self {
			Format::Heading => "Heading",
			Format::Bold => "Bold (Ctrl+B)",
			Format::Italic => "Italic (Ctrl+I)",
			Format::Quote => "Quote (Ctrl+Shift+.)",
			Format::Code => "Code (Ctrl+E)",
			Format::Link => "Link (Ctrl+K)",
			Format::Bullets => "Unordered list (Ctrl+Shift+8)",
			Format::Numbers => "Ordered list (Ctrl+Shift+7)",
			Format::Tasks => "Task list",
		}
	}

	/// `text` with `at` selected (bytes): the span it replaces, with what, and what is selected after, in the new text.
	fn apply(self, text: &str, at: Range<usize>) -> (Range<usize>, String, Range<usize>) {
		let selected = &text[at.clone()];
		let wrap = |mark: &str| {
			if text[..at.start].ends_with(mark) && text[at.end..].starts_with(mark) {
				let span = at.start - mark.len()..at.end + mark.len();
				let start = span.start;
				return (span, selected.to_string(), start..start + selected.len());
			}
			(at.clone(), format!("{mark}{selected}{mark}"), at.start + mark.len()..at.end + mark.len())
		};
		let prefix = |i: usize| match self {
			Format::Heading => "### ".to_string(),
			Format::Quote => "> ".to_string(),
			Format::Bullets => "- ".to_string(),
			Format::Numbers => format!("{}. ", i + 1),
			Format::Tasks => "- [ ] ".to_string(),
			_ => unreachable!("a format of lines"),
		};
		let unprefixed = |line: &'_ str| -> Option<String> {
			match self {
				Format::Numbers => line
					.split_once(". ")
					.filter(|(n, _)| !n.is_empty() && n.bytes().all(|b| b.is_ascii_digit()))
					.map(|(_, rest)| rest.to_string()),
				Format::Tasks => line.strip_prefix("- [ ] ").or_else(|| line.strip_prefix("- [x] ")).map(str::to_string),
				_ => line.strip_prefix(prefix(0).as_str()).map(str::to_string),
			}
		};
		match self {
			Format::Bold => wrap("**"),
			Format::Italic => wrap("_"),
			Format::Code if !selected.contains('\n') => wrap("`"),
			Format::Code => (at.clone(), format!("```\n{selected}\n```"), at.start + 4..at.end + 4),
			Format::Link => {
				let url = at.start + selected.len() + 3;
				(at.clone(), format!("[{selected}](url)"), url..url + 3)
			}
			Format::Heading | Format::Quote | Format::Bullets | Format::Numbers | Format::Tasks => {
				let start = text[..at.start].rfind('\n').map_or(0, |i| i + 1);
				let end = text[at.end..].find('\n').map_or(text.len(), |i| at.end + i);
				let lines: Vec<&str> = text[start..end].split('\n').collect();
				let off = lines.iter().all(|l| unprefixed(l).is_some());
				let new: Vec<String> = lines
					.iter()
					.enumerate()
					.map(|(i, l)| match off {
						true => unprefixed(l).expect("checked above"),
						false => format!("{}{l}", prefix(i)),
					})
					.collect();
				let then = match at.is_empty() {
					true => {
						let moved = at.start.saturating_add_signed(new[0].len() as isize - lines[0].len() as isize).max(start);
						moved..moved
					}
					false => start..start + new.join("\n").len(),
				};
				(start..end, new.join("\n"), then)
			}
		}
	}
}

/// The byte of `text` that `units` UTF-16 units into it start, as a field counts its selection.
fn byte(text: &str, units: u32) -> usize {
	let mut seen = 0;
	for (at, c) in text.char_indices() {
		if seen >= units {
			return at;
		}
		seen += c.len_utf16() as u32;
	}
	text.len()
}

fn units(text: &str, byte: usize) -> u32 {
	text[..byte].encode_utf16().count() as u32
}

fn format(area: &web_sys::HtmlTextAreaElement, f: Format) {
	let text = area.value();
	let at = byte(&text, area.selection_start().expect("a textarea has a selection").expect("a textarea has a selection"))
		..byte(&text, area.selection_end().expect("a textarea has a selection").expect("a textarea has a selection"));
	let (span, with, then) = f.apply(&text, at);
	area.set_selection_range(units(&text, span.start), units(&text, span.end)).expect("a textarea takes a selection");
	type_in(area, &with);
	let now = area.value();
	area.set_selection_range(units(&now, then.start), units(&now, then.end)).expect("a textarea takes a selection");
}

/// Over the selection, as if typed: the field's undo holds it and its `input` fires.
fn type_in(area: &web_sys::HtmlTextAreaElement, text: &str) {
	area.focus().expect("a textarea takes focus");
	let document = web_sys::window().expect("a browser window").document().expect("a window has a document");
	let typed = document
		.unchecked_into::<web_sys::HtmlDocument>()
		.exec_command_with_show_ui_and_value("insertText", false, text)
		.expect("insertText is a command");
	if !typed {
		// a browser without `insertText` in a textarea: the text lands, outside the field's undo
		area.set_range_text(text).expect("a textarea takes text");
		let init = web_sys::EventInit::new();
		init.set_bubbles(true);
		area.dispatch_event(&web_sys::Event::new_with_event_init_dict("input", &init).expect("an input event"))
			.expect("a textarea takes events");
	}
}

/// `text` quoted at the end of `area`, as GitHub's quote reply.
pub(super) fn quote_into(area: &web_sys::HtmlTextAreaElement, text: &str) {
	let held = area.value();
	let end = units(&held, held.len());
	area.set_selection_range(end, end).expect("a textarea takes a selection");
	let gap = match () {
		_ if held.is_empty() || held.ends_with("\n\n") => "",
		_ if held.ends_with('\n') => "\n",
		_ => "\n\n",
	};
	let quoted: Vec<String> = text.trim_end().lines().map(|l| format!("> {l}")).collect();
	type_in(area, &format!("{gap}{}\n\n", quoted.join("\n")));
}

//#[codestyle::skip(swappable-args)]
/// Markdown being written: Ctrl+Enter keeps it. One `ondrop` can end is an edit: it takes focus, and Esc or leaving
/// it drops it.
#[component]
pub(super) fn Draft(text: String, #[props(default)] placeholder: String, oninput: EventHandler<String>, onsave: EventHandler<()>, ondrop: Option<EventHandler<()>>) -> Element {
	let mut preview = use_signal(|| false);
	let mut area = use_signal(|| None::<web_sys::HtmlTextAreaElement>);
	let mut root = use_signal(|| None::<web_sys::Element>);
	let mut toggle = move || {
		let to = !preview();
		preview.set(to);
		if !to && let Some(area) = area.peek().as_ref() {
			area.focus().expect("a textarea takes focus");
		}
	};
	let apply = move |f: Format| {
		if let Some(area) = area.peek().as_ref() {
			format(area, f);
		}
	};
	rsx! {
		div {
			class: "flex flex-col rounded-[var(--control-radius)] border border-border focus-within:border-ring",
			onmounted: move |e| root.set(Some(e.as_web_event())),
			onfocusout: move |e: FocusEvent| {
				let Some(drop) = ondrop else { return };
				let e = e.as_web_event();
				let into = e.related_target().and_then(|n| n.dyn_into::<web_sys::Node>().ok());
				if !into.is_some_and(|n| root.peek().as_ref().is_some_and(|r| r.contains(Some(&n)))) {
					drop.call(());
				}
			},
			onkeydown: move |e: KeyboardEvent| {
				let (cmd, shift) = (e.modifiers().ctrl() || e.modifiers().meta(), e.modifiers().shift());
				let format = |f: Format| (!preview()).then_some(f);
				let format = match (cmd, shift, e.code()) {
					(true, false, Code::KeyB) => format(Format::Bold),
					(true, false, Code::KeyI) => format(Format::Italic),
					(true, false, Code::KeyE) => format(Format::Code),
					(true, false, Code::KeyK) => format(Format::Link),
					(true, true, Code::Digit7) => format(Format::Numbers),
					(true, true, Code::Digit8) => format(Format::Bullets),
					(true, true, Code::Period) => format(Format::Quote),
					(true, true, Code::KeyP) => {
						e.prevent_default();
						mine(&e);
						return toggle();
					}
					_ => None,
				};
				if let Some(f) = format {
					e.prevent_default();
					return apply(f);
				}
				match e.key() {
					Key::Enter if cmd => {
						e.prevent_default();
						onsave.call(());
					}
					Key::Escape => {
						if let Some(drop) = ondrop {
							mine(&e);
							drop.call(());
						}
					}
					_ => {}
				}
			},
			div { class: "flex h-8 shrink-0 items-end gap-0.5 border-b border-border-subtle px-1", onmousedown: keep_focus,
				for (label , on) in [("Write", false), ("Preview", true)] {
					button {
						key: "{label}",
						r#type: "button",
						class: if preview() == on { "-mb-px h-7 rounded-t-[var(--control-radius)] border border-b-0 border-border-subtle bg-card px-3 text-body-s font-medium text-ink" } else { "h-7 px-3 text-body-s text-ink-soft hover:text-ink" },
						title: "Ctrl+Shift+P",
						onclick: move |_| if preview() != on { toggle() },
						"{label}"
					}
				}
				div { class: "flex-1" }
				if !preview() {
					div { class: "flex h-7 items-center",
						for f in Format::iter() {
							span { key: "{f.title()}", class: "flex items-center",
							if f == Format::Quote || f == Format::Bullets {
								span { class: "mx-1 h-4 w-px bg-border-subtle" }
							}
							button {
								r#type: "button",
								class: "inline-flex size-6 items-center justify-center rounded-[var(--control-radius)] text-ink-soft hover:bg-hover hover:text-ink",
								title: f.title(),
								aria_label: f.title(),
								onclick: move |_| apply(f),
								Icon { glyph: f.glyph(), class: "size-3.5" }
							}
							}
						}
					}
				}
			}
			if preview() {
				div {
					class: "min-h-24 px-2 py-1.5 outline-none",
					tabindex: "-1",
					onmounted: move |e| async move {
						_ = e.set_focus(true).await; // focus is a nicety: a pane gone before it lands needs none
					},
					if text.trim().is_empty() {
						span { class: "text-body text-ink-faint", "Nothing to preview" }
					} else {
						Markdown { text: text.clone() }
					}
				}
			}
			// kept focusable under the preview, so focus moves between the two without leaving the draft
			textarea {
				class: if preview() { "h-0 min-h-0 resize-none overflow-hidden p-0 opacity-0" } else { "min-h-24 w-full resize-y bg-transparent p-2 text-mono text-ink outline-none placeholder:text-ink-faint" },
				tabindex: if preview() { "-1" } else { "0" },
				placeholder,
				value: text.clone(),
				onmounted: move |e| async move {
					area.set(Some(e.as_web_event().unchecked_into()));
					if ondrop.is_some() {
						_ = e.set_focus(true).await; // focus is a nicety: a field gone before it lands needs none
					}
				},
				oninput: move |e: FormEvent| oninput.call(e.value()),
			}
		}
	}
}

/// Keeps a key off the window's listeners (the tiles'): the field it was aimed at is gone by the time they ask.
pub(super) fn mine(e: &KeyboardEvent) {
	e.as_web_event().stop_propagation();
}

/// Holds focus where it is on a press, so a button beside an edit is clicked before the edit's blur drops it.
pub(super) fn keep_focus(e: MouseEvent) {
	e.prevent_default();
}
