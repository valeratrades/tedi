//! What a workspace can be scoped to: the chain's points, read off the board; and the named scopes' editor (Figma:
//! ScopeEditor): name, the scope it nests in, the repos it covers — explicit or patterns, with their live count —
//! and the terms every card holds. Saved, it is a starting point: no workspace it was applied to follows it.

use std::{cell::RefCell, collections::HashMap, rc::Rc};

use dioxus::prelude::*;
use tedi_core::{
	board::{Query, Scope, Slice, Terms},
	chain::{Orgs, Point},
};

use super::{
	Ctx, Editing, Need,
	icons::{Glyph, Icon},
	kit::{Btn, IconBtn, MenuItem, Picker, Style},
};
use crate::api::{Kept, LibraryEdit, Shelf, WorkspacePart};

/// Open cards per scope, as `open_in` counted them since the board or setup last changed: a count runs a query
/// over every card.
#[derive(Clone, Default)]
pub(super) struct Counted(Rc<RefCell<HashMap<String, usize>>>);
impl PartialEq for Counted {
	fn eq(&self, other: &Self) -> bool {
		Rc::ptr_eq(&self.0, &other.0)
	}
}

/// A point as the scope bar offers it.
#[derive(Clone, PartialEq)]
pub(super) struct Offered {
	pub(super) point: Point,
	pub(super) name: String,
	/// Its open cards; `None` before the board arrives.
	pub(super) open: Option<usize>,
}

impl Ctx {
	pub(super) fn orgs(&self) -> Orgs {
		self.setup.read().as_ref().expect("read once setup arrived").orgs.clone()
	}

	/// `point` and what holds it, from the top.
	pub(super) fn crumbs(&self, point: &Point) -> Vec<Point> {
		let orgs = self.orgs();
		let mut crumbs: Vec<Point> = std::iter::successors(Some(point.clone()), |p| p.above(&orgs)).collect();
		crumbs.reverse();
		crumbs
	}

	pub(super) fn called(&self, point: &Point) -> String {
		match point {
			Point::Org(org) => org.to_string(),
			Point::Repo(repo) => repo.repo().to_string(),
			Point::Milestone(link) => {
				let board = self.board.read();
				let title = board.targets.iter().find(|t| t.link == *link).map(|t| t.title.clone());
				title.unwrap_or_else(|| format!("milestone {}", link.number())) // not on the board, or not yet
			}
			Point::Issue(link) => self.card(link).map_or_else(|| format!("#{}", link.number()), |c| format!("#{} {}", link.number(), c.title)),
		}
	}

	pub(super) fn path(&self, point: &Point) -> String {
		self.crumbs(point).iter().map(|p| self.called(p)).collect::<Vec<_>>().join(" / ")
	}

	/// Open cards `scope` leaves in; `None` before they arrive.
	pub(super) fn open_in(&self, scope: &Slice) -> Option<usize> {
		let counted = self.counted.read().clone();
		let key = scope.to_string();
		if let Some(n) = counted.0.borrow().get(&key) {
			return Some(*n);
		}
		let q: Query = "is:open".parse().expect("a constant, valid query");
		let mut narrowed = q.clone();
		narrowed.narrow(&scope.terms(&self.orgs()));
		if self.awaits(&Need::Query(narrowed)) {
			return None;
		}
		let within = self.left_in(scope)?;
		let n = q.run(&within, &self.board.read().cards, self.me().as_deref()).expect("clauses run").len();
		counted.0.borrow_mut().insert(key, n);
		Some(n)
	}

	/// Every org, repo and milestone holding something on the board, from the top.
	pub(super) fn places(&self) -> Vec<Offered> {
		let mut offered: Vec<Offered> = self.points().into_iter().filter_map(|p| self.offered(p)).collect();
		offered.sort_by_key(|o| self.path(&o.point).to_lowercase());
		offered
	}

	/// What `at` holds right below it, orgs at the top, as far as it holds something on the board. A repo's
	/// issues aside: the palette finds those.
	pub(super) fn below(&self, at: Option<&Point>) -> Vec<Offered> {
		let orgs = self.orgs();
		let Some(at) = at else {
			let mut tops: Vec<Offered> = self.points().into_iter().filter(|p| p.above(&orgs).is_none()).filter_map(|p| self.offered(p)).collect(); // counted only once kept: a count runs the query
			tops.sort_by_key(|o| o.name.to_lowercase());
			return tops;
		};
		let owned: Vec<Point> = {
			let board = self.board.read();
			let mut owned = board.below(at, &orgs);
			owned.retain(|p| match p {
				Point::Issue(link) => !matches!(at, Point::Repo(_)) && board.cards.iter().any(|c| c.link == *link && c.open()),
				Point::Org(_) | Point::Repo(_) | Point::Milestone(_) => true,
			});
			owned
		};
		let mut offered: Vec<Offered> = owned.into_iter().filter_map(|p| self.offered(p)).collect();
		if let Point::Org(_) | Point::Repo(_) = at {
			offered.sort_by_key(|o| o.name.to_lowercase());
		}
		offered
	}

	/// Every org, repo and milestone the board's cards and targets are in, uncounted.
	fn points(&self) -> Vec<Point> {
		let (board, orgs) = (self.board.read(), self.orgs());
		let repos = board.cards.iter().map(|c| c.link.project()).chain(board.targets.iter().map(|t| t.link.repo_info()));
		let mut points: Vec<Point> = Vec::new();
		for point in repos.map(Point::Repo).chain(board.targets.iter().map(|t| Point::Milestone(t.link.clone()))) {
			for p in std::iter::successors(Some(point), |p| p.above(&orgs)) {
				if !points.contains(&p) {
					points.push(p);
				}
			}
		}
		points
	}

	/// `None`: it holds nothing on the board.
	fn offered(&self, point: Point) -> Option<Offered> {
		let within = self.left_in(&Slice::Point(point.clone()))?;
		if let Point::Milestone(_) = point {
			let board = self.board.read();
			let held = Query::default().run(&within, &board.cards, None).expect("an empty query runs");
			if held.is_empty() {
				return None;
			}
		}
		Some(Offered {
			name: self.called(&point),
			open: self.open_in(&Slice::Point(point.clone())),
			point,
		})
	}
}

pub(super) fn glyph_at(point: &Point) -> Glyph {
	match point {
		Point::Org(_) => Glyph::Users,
		Point::Repo(_) => Glyph::Scope,
		Point::Milestone(_) => Glyph::Sprint,
		Point::Issue(_) => Glyph::Issue,
	}
}

#[component]
pub(super) fn ScopeEditor(editing: Editing, on_done: EventHandler<()>) -> Element {
	let ctx = use_context::<Ctx>();
	let (initial_path, initial) = {
		let library = ctx.library.read();
		let library = library.as_ref().expect("the editor opens from a loaded screen");
		match &editing {
			Editing::New(scope) | Editing::Applied(scope) => (String::new(), scope.clone()),
			Editing::Own(path) => (path.clone(), library.scopes[path].clone()),
			Editing::Team(path) => {
				let at = ctx.scopes().into_iter().find(|s| s.path == *path).expect("offered from the team's");
				(path.clone(), Scope::from(at.scope.filter())) // flat: what it and every one nested in it cover
			}
		}
	};
	let team = matches!(editing, Editing::Team(_));
	let applied = matches!(editing, Editing::Applied(_));
	let (initial_parent, initial_name) = match initial_path.rsplit_once(" / ") {
		Some((parent, name)) => (Some(parent.to_string()), name.to_string()),
		None => (None, initial_path.clone()),
	};
	let mut name = use_signal(|| if team { format!("my {initial_name}") } else { initial_name.clone() });
	let mut parent = use_signal(|| initial_parent.clone());
	let mut repos = use_signal(|| initial.repos.clone());
	let mut typed = use_signal(String::new);
	let mut terms = use_signal(|| initial.terms.clone());
	let mut term = use_signal(String::new);
	let mut bad = use_signal(|| None::<String>);
	let nested = initial.children.clone();
	let close = move || on_done.call(());
	let board = ctx.board.read();
	let mut known: Vec<String> = board.cards.iter().map(|c| c.link.project().to_string()).collect();
	known.extend(known.clone().iter().map(|r| format!("{}/*", r.split('/').next().expect("owner/repo"))));
	drop(board);
	known.sort();
	known.dedup();
	let needle = typed.read().trim().to_lowercase();
	let offered: Vec<(String, Option<usize>)> = known
		.into_iter()
		.filter(|r| !repos.read().contains(r) && r.to_lowercase().contains(&needle))
		.take(12)
		.map(|r| {
			let scope = Scope {
				repos: vec![r.clone()],
				..Default::default()
			};
			let n = ctx.open_in(&Slice::Terms(scope.filter()));
			(r, n)
		})
		.collect();
	let scope = Scope {
		repos: repos.read().clone(),
		terms: terms.read().clone(),
		children: nested,
	};
	let covers = (!scope.is_empty()).then(|| ctx.open_in(&Slice::Terms(scope.filter()))).flatten();
	let inside = format!("{initial_path} / ");
	let parents: Vec<String> = ctx.scopes().into_iter().map(|s| s.path).filter(|p| *p != initial_path && !p.starts_with(&inside)).collect();
	let path = match parent() {
		Some(p) => format!("{p} / {}", name.read().trim()),
		None => name.read().trim().to_string(),
	};
	let save = {
		let (editing, path, scope) = (editing.clone(), path.clone(), scope.clone());
		move |_| {
			if applied {
				ctx.edit_lens(WorkspacePart::Scope(Slice::Terms(scope.filter())));
				return close();
			}
			let (editing, to, scope) = (editing.clone(), path.clone(), scope.clone());
			spawn(async move {
				if let Editing::Own(from) = &editing
					&& *from != to && !ctx
					.keep(LibraryEdit::Rename {
						shelf: Shelf::Scopes,
						from: from.clone(),
						to: to.clone(),
					})
					.await
				{
					return;
				}
				if ctx.keep(LibraryEdit::Keep(Kept::Scope { name: to, scope })).await {
					close();
				}
			});
		}
	};
	let mut add = move |r: String| {
		if !r.is_empty() && !repos.read().contains(&r) {
			repos.write().push(r);
		}
		typed.set(String::new());
	};
	let body = rsx! {
				div { class: "flex h-6 items-center gap-2",
					Icon { glyph: Glyph::Scope, class: "size-4 text-chart-3" }
					span { class: "text-h3 text-ink", match &editing { Editing::New(_) => "New scope", _ => "Edit scope" } }
					if applied {
						span { class: "flex items-center gap-1 text-caption text-ink-soft", Icon { glyph: Glyph::Scope, class: "size-3" } "this workspace" }
					} else if team {
						span { class: "flex items-center gap-1 text-caption text-ink-soft", Icon { glyph: Glyph::Users, class: "size-3" } "team · read-only" }
					} else {
						span { class: "flex items-center gap-1 text-caption text-primary-ink", Icon { glyph: Glyph::User, class: "size-3" } "mine" }
					}
					div { class: "flex-1" }
					if !applied {
						IconBtn { glyph: Glyph::X, title: "Close", onclick: move |_| close() }
					}
				}
				if !applied {
				div { class: "flex items-end gap-3",
					label { class: "flex min-w-0 flex-1 flex-col gap-1.5",
						span { class: "text-body-s font-medium text-ink-mid", "Name" }
						input {
							class: "h-7 rounded-[var(--control-radius)] border border-border px-2 text-body text-ink outline-none focus:border-ring",
							value: name(),
							placeholder: "e.g. backend",
							autofocus: true,
							oninput: move |e: FormEvent| name.set(e.value()),
						}
					}
					div { class: "flex flex-col gap-1.5",
						span { class: "text-body-s font-medium text-ink-mid", "Inside" }
						Picker { glyph: Glyph::Scope, label: parent().unwrap_or_else(|| "nothing".into()),
							MenuItem { selected: parent().is_none(), label: "nothing", onclick: move |_| parent.set(None) }
							for p in parents {
								MenuItem { key: "{p}", selected: parent().as_ref() == Some(&p), label: p.clone(), onclick: { let p = p.clone(); move |_| parent.set(Some(p.clone())) } }
							}
						}
					}
				}
				}
				div { class: "flex flex-col gap-1.5",
					span { class: "text-body-s font-medium text-ink-mid", "Repos" }
					div { class: "flex flex-col gap-2 rounded-[var(--control-radius)] border border-border p-2",
						if !repos.read().is_empty() {
							div { class: "flex flex-wrap gap-1",
								for r in repos.read().clone() {
									span { key: "{r}", class: "inline-flex h-5 items-center gap-1 rounded-[var(--control-radius)] border border-primary-border bg-selected pr-1 pl-1.5 text-mono-s text-ink",
										"{r}"
										button { r#type: "button", class: "text-ink-soft hover:text-ink", title: "Drop {r}", onclick: { let r = r.clone(); move |_| repos.write().retain(|x| *x != r) }, Icon { glyph: Glyph::X, class: "size-3" } }
									}
								}
							}
						}
						form {
							class: "flex h-7 items-center gap-1.5 rounded-[var(--control-radius)] border border-border-subtle px-2 focus-within:border-ring",
							onsubmit: move |e: FormEvent| {
								e.prevent_default();
								let r = typed.read().trim().to_string();
								add(r);
							},
							Icon { glyph: Glyph::Search, class: "size-3.5 text-ink-soft" }
							input {
								class: "min-w-0 flex-1 bg-transparent text-mono text-ink outline-none placeholder:font-sans placeholder:text-body-s placeholder:text-ink-faint",
								value: typed(),
								placeholder: "filter, or type a pattern (owner/*, owner/site*) and Enter",
								oninput: move |e: FormEvent| typed.set(e.value()),
							}
						}
						div { class: "flex max-h-36 flex-wrap gap-1 overflow-y-auto",
							for (r , n) in offered {
								button {
									key: "{r}",
									r#type: "button",
									class: "inline-flex h-5 items-center gap-1 rounded-[var(--control-radius)] border border-border-subtle pr-1.5 pl-1 text-mono-s text-ink-mid hover:bg-hover",
									onclick: { let r = r.clone(); move |_| add(r.clone()) },
									Icon { glyph: Glyph::Plus, class: "size-3" }
									"{r}"
									span { class: "text-ink-faint", if let Some(n) = n { "{n}" } }
								}
							}
						}
					}
					span { class: "text-caption text-ink-soft", "patterns stay live as repos are added" }
				}
				div { class: "flex flex-col gap-1.5",
					span { class: "text-body-s font-medium text-ink-mid", "Terms" }
					div { class: "flex flex-col gap-2 rounded-[var(--control-radius)] border border-border p-2",
						if *terms.read() != Terms::default() {
							div { class: "flex flex-wrap gap-1",
								for (i , t) in terms.read().to_string().split_whitespace().map(str::to_string).enumerate() {
									span { key: "{i}-{t}", class: "inline-flex h-5 items-center gap-1 rounded-[var(--control-radius)] border border-primary-border bg-selected pr-1 pl-1.5 text-mono-s text-ink",
										"{t}"
										button {
											r#type: "button",
											class: "text-ink-soft hover:text-ink",
											title: "Drop {t}",
											onclick: move |_| {
												let shown = terms.peek().to_string();
												let rest: Vec<&str> = shown.split_whitespace().enumerate().filter(|(at, _)| *at != i).map(|(_, t)| t).collect();
												terms.set(rest.join(" ").parse().expect("each was a clause"));
											},
											Icon { glyph: Glyph::X, class: "size-3" }
										}
									}
								}
							}
						}
						form {
							class: if bad.read().is_some() { "flex h-7 items-center gap-1.5 rounded-[var(--control-radius)] border border-accent-error px-2" } else { "flex h-7 items-center gap-1.5 rounded-[var(--control-radius)] border border-border-subtle px-2 focus-within:border-ring" },
							onsubmit: move |e: FormEvent| {
								e.prevent_default();
								match format!("{} {}", terms.peek(), term.peek()).parse::<Terms>() {
									Ok(all) => {
										terms.set(all);
										term.set(String::new());
										bad.set(None);
									}
									Err(why) => bad.set(Some(why.to_string())),
								}
							},
							Icon { glyph: Glyph::Search, class: "size-3.5 text-ink-soft" }
							input {
								class: "min-w-0 flex-1 bg-transparent text-mono text-ink outline-none placeholder:font-sans placeholder:text-body-s placeholder:text-ink-faint",
								value: term(),
								placeholder: "a term (is:issue, t:bug) and Enter",
								oninput: move |e: FormEvent| {
									term.set(e.value());
									bad.set(None);
								},
							}
						}
					}
					span { class: if bad.read().is_some() { "text-caption text-accent-error" } else { "text-caption text-ink-soft" },
						match (bad(), covers) {
							(Some(why), _) => why,
							(None, Some(n)) => format!("every card holds them too, no free text  ·  {n} open cards"),
							(None, None) => "narrows by nothing yet".to_string(),
						}
					}
				}
				div { class: "flex items-center gap-2",
					if let Editing::Own(n) = &editing {
						Btn { style: Style::Danger, md: true, onclick: { let n = n.clone(); move |_| { let name = n.clone(); spawn(async move { if ctx.keep(LibraryEdit::Drop { shelf: Shelf::Scopes, name }).await { close(); } }); } }, "Delete" }
					}
					div { class: "flex-1" }
					Btn { style: Style::Ghost, md: true, onclick: move |_| close(), "Cancel" }
					Btn {
						style: Style::Primary,
						md: true,
						disabled: !applied && (name.read().trim().is_empty() || scope.is_empty()),
						onclick: save,
						if applied { "Apply" } else if team { "Fork to my library" } else { "Save scope" }
					}
				}
	};
	if applied {
		return rsx! {
			div { class: "flex min-w-0 flex-1 flex-col gap-4 px-3 py-2", role: "group", aria_label: "Edit the scope", {body} }
		};
	}
	rsx! {
		div { class: "fixed inset-0 z-[100] flex items-center justify-center bg-scrim p-4", onclick: move |_| close(),
			div {
				class: "flex w-[560px] max-w-full flex-col gap-4 rounded-[10px] border border-border bg-popover px-5 py-4 text-ink",
				onclick: |e: MouseEvent| e.stop_propagation(),
				onkeydown: move |e: KeyboardEvent| if e.key() == Key::Escape { close() },
				{body}
			}
		}
	}
}
