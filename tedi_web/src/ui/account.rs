//! The viewer's account: the GitHub connected to it, and what of it is stored for them.

use dioxus::prelude::*;

use super::{
	Ctx,
	card::ago,
	icons::{Glyph, Icon},
	kit::IconBtn,
};
use crate::api::{self, Account, Outcome};

#[component]
pub(super) fn AccountPanel() -> Element {
	let ctx = use_context::<Ctx>();
	let account = use_resource(move || {
		_ = ctx.board.read(); // reread on every change announced: a pull's end is one
		async move { api::account().await }
	});
	let close = move || {
		let mut m = ctx.modal;
		m.set(None);
	};
	let body = match &*account.read() {
		None => rsx! { span { class: "text-body text-ink-soft", "…" } },
		Some(Err(e)) => rsx! { span { class: "text-body text-accent-error", "{e}" } },
		Some(Ok(Account { login, unusable, manage, consent, scopes })) => rsx! {
			Part { title: "GitHub", about: "The GitHub connected to your account: what it reaches is what you see here, and what you do there is done as you. Its token stays with your account.",
				div { class: "flex h-7 items-center gap-2",
					match (login, unusable) {
						(Some(login), _) => rsx! { span { class: "text-mono text-ink", "@{login}" } },
						(None, Some(why)) => rsx! { span { class: "text-body-s text-accent-error", "{why}" } },
						(None, None) => rsx! {},
					}
					div { class: "flex-1" }
					if let Some(consent) = consent {
						a {
							class: "text-body-s text-primary-ink hover:underline",
							href: {
								let here = web_sys::window().expect("a browser window").location().href().expect("a page has an address");
								format!("{consent}&return_to={}", String::from(web_sys::js_sys::encode_uri_component(&here)))
							},
							"Allow"
						}
					} else if let Some(manage) = manage {
						a { class: "text-body-s text-primary-ink hover:underline", href: "{manage}", target: "_blank", if login.is_some() { "Manage" } else { "Connect" } }
					}
				}
			}
			if !scopes.is_empty() {
				Part { title: "Reached", about: "Where the App is installed and you can see: stored here beside everyone else's, yours alone to see.",
					for s in scopes.iter() {
						div { key: "{s.scope}", class: "flex h-7 items-center gap-2",
							span { class: "text-mono text-ink", "{s.scope}" }
							span { class: "text-caption text-ink-soft", if s.repos == 1 { "1 repo" } else { "{s.repos} repos" } }
							div { class: "flex-1" }
							Ended { outcome: s.outcome.clone() }
						}
					}
				}
			}
		},
	};
	let me = ctx.me();
	rsx! {
		div { class: "fixed inset-0 z-[100] flex items-center justify-center bg-scrim p-4", onclick: move |_| close(),
			div {
				role: "dialog",
				aria_label: "Account",
				class: "flex max-h-full w-[560px] max-w-full flex-col gap-4 overflow-y-auto rounded-[10px] border border-border bg-popover px-5 py-4 text-ink",
				onclick: |e: MouseEvent| e.stop_propagation(),
				onkeydown: move |e: KeyboardEvent| if e.key() == Key::Escape { close() },
				div { class: "flex h-6 items-center gap-2",
					Icon { glyph: Glyph::User, class: "size-4 text-ink-soft" }
					span { class: "text-h3 text-ink", "Account" }
					if let Some(me) = me { span { class: "text-caption text-ink-soft", "{me}" } }
					div { class: "flex-1" }
					IconBtn { glyph: Glyph::X, title: "Close", onclick: move |_| close() }
				}
				{body}
			}
		}
	}
}

#[component]
fn Part(title: String, about: String, children: Element) -> Element {
	rsx! {
		div { class: "flex flex-col gap-1.5",
			span { class: "text-body-s font-medium text-ink-mid", "{title}" }
			{children}
			span { class: "text-caption text-ink-soft", "{about}" }
		}
	}
}

/// How the last pull ended.
#[component]
fn Ended(outcome: Option<Outcome>) -> Element {
	match outcome {
		None => rsx! { span { class: "text-caption text-ink-faint", "not pulled yet" } },
		Some(Outcome { at, error: None }) => rsx! { span { class: "text-caption text-ink-soft", title: "{at}", "pulled {ago(at)}" } },
		Some(Outcome { at, error: Some(error) }) => rsx! { span { class: "max-w-60 truncate text-caption text-accent-error", title: "{at}: {error}", "{error}" } },
	}
}
