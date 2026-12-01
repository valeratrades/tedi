//! What viewers keep beside the store, brought to the shape this server reads before it serves any: the reading code
//! knows one shape. `version` in the data dir numbers the shape it holds; what a step rewrites stays in `before-{n}`,
//! which it reads from, so a step cut short is run again whole.

use std::{
	collections::{BTreeMap, BTreeSet, HashMap},
	path::{Path, PathBuf},
};

use color_eyre::eyre::{Result, WrapErr as _, bail, eyre};
use tedi_core::board::{GroupBy, Order, Query, QueryError, Scope, Shown, Slice, Terms, scope_at};

use super::{Pinned, Settings, Shares, Snapshot, items, move_scopes, put, source_repo, viewed, write_library, write_shares};
use crate::api::{Arrangement, Boxes, Boxing, Construction, Drafts, Forked, Item, Lens, Library, Owner, ShareLink, Tints, Upstream, View, Workspace};

const VERSION: u32 = 4;

type ColumnLayouts = BTreeMap<String, OldColumns>;

type Kept<T> = BTreeMap<String, (T, ColumnLayouts)>;
pub(super) async fn migrate(settings: &Settings) -> Result<()> {
	let web = tedi_task_operations::paths::data_dir("web");
	let marker = web.join("version");
	let held: u32 = match std::fs::read_to_string(&marker) {
		Ok(v) => v.trim().parse().wrap_err_with(|| format!("{} numbers no version", marker.display()))?,
		Err(e) if e.kind() == std::io::ErrorKind::NotFound => match jsons(&web)?.is_empty() && jsons(&web.join("shared"))?.is_empty() {
			true => VERSION, // nobody kept anything yet
			false => 0,
		},
		Err(e) => return Err(e.into()),
	};
	if held > VERSION {
		bail!("{} holds version {held}, kept by a later tedi; this one reads {VERSION}", web.display());
	}
	if held < 1 {
		let before = before(&web, 1)?;
		lenses(settings, &before)
			.await
			.wrap_err_with(|| format!("bringing {} to version 1; as it was: {}", web.display(), before.display()))?;
		tracing::info!("{} brought to version 1; as it was: {}", web.display(), before.display());
	}
	if held < 3 {
		let before = before(&web, 3)?;
		layouts(settings, &before)
			.await
			.wrap_err_with(|| format!("bringing {} to version 3; as it was: {}", web.display(), before.display()))?;
		tracing::info!("{} brought to version 3; as it was: {}", web.display(), before.display());
	}
	if held < 4 {
		// tokens tedi no longer keeps: each viewer's connection lists what they reach anew
		for key in jsons(&web.join("accounts"))? {
			std::fs::remove_file(web.join("accounts").join(format!("{key}.json")))?;
		}
		tracing::info!("{} brought to version 4: the accounts' keys are dropped", web.display());
	}
	let fresh = web.join("version.new");
	std::fs::write(&fresh, VERSION.to_string())?;
	std::fs::rename(&fresh, &marker)?;
	Ok(())
}

/// The names of `dir`'s `.json` files; none when there is no such dir.
fn jsons(dir: &Path) -> Result<BTreeSet<String>> {
	let entries = match std::fs::read_dir(dir) {
		Ok(entries) => entries,
		Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(BTreeSet::new()),
		Err(e) => return Err(e.into()),
	};
	let mut out = BTreeSet::new();
	for entry in entries {
		let name = entry?.file_name().into_string().map_err(|n| eyre!("{n:?} in {} is no viewer's", dir.display()))?;
		out.extend(name.strip_suffix(".json").map(str::to_string));
	}
	Ok(out)
}

/// The libraries and shares as they were before step `n`, copied aside once.
fn before(web: &Path, n: u32) -> Result<PathBuf> {
	let before = web.join(format!("before-{n}"));
	if !before.exists() {
		let fresh = web.join(format!(".before-{n}"));
		if fresh.exists() {
			std::fs::remove_dir_all(&fresh)?; // a copy cut short
		}
		for dir in ["", "shared"] {
			std::fs::create_dir_all(fresh.join(dir))?;
			for key in jsons(&web.join(dir))? {
				let file = Path::new(dir).join(format!("{key}.json"));
				std::fs::copy(web.join(&file), fresh.join(&file))?;
			}
		}
		std::fs::rename(&fresh, &before)?;
	}
	Ok(before)
}

/// Step 1: which cards and in what order goes from views to workspaces, how they are boxed from the screen to views.
async fn lenses(settings: &Settings, before: &Path) -> Result<()> {
	let libraries: Kept<OldLibrary> = kept(before, "library")?;
	let shares: Kept<Vec<OldPinned>> = kept(&before.join("shared"), "shares")?;
	let past = Past::read(settings).await?;
	let mut fresh: Vec<(String, Library)> = Vec::new();
	for (key, (old, columns)) in &libraries {
		let mut library = old.library(key, settings, &past)?;
		views_of(columns, &mut library, settings);
		fresh.push((key.clone(), library));
	}
	let pinned: Vec<(String, Shares)> = shares
		.into_iter()
		.map(|(key, (old, _))| {
			let shares = pins(&key, old, libraries.get(&key).map(|(l, _)| l), settings, &past);
			(key, shares)
		})
		.collect();
	for (key, library) in &fresh {
		write_library(key, library)?;
	}
	for (key, shares) in &pinned {
		write_shares(key, shares)?;
	}
	Ok(())
}

/// Step 3: the team's views are its layouts', and a column layout is a view of its grouping.
async fn layouts(settings: &Settings, before: &Path) -> Result<()> {
	let past = Past::read(settings).await?;
	let layout = |name: &str| {
		let running = settings.views.iter().find(|v| v.name == name).map(|v| v.group_by.clone());
		running.or_else(|| past.layout(name))
	};
	let of = |layout: Boxing| settings.views.iter().find(|v| v.group_by == layout).map(|v| v.name.clone()); // a layout's own is ahead of the rest
	let mut fresh: Vec<(String, Library)> = Vec::new();
	for (key, (mut library, columns)) in kept::<Library>(before, "library")? {
		let own: BTreeSet<String> = library.views.keys().cloned().collect();
		let drafted: BTreeMap<String, Boxing> = library.drafts.views.iter().map(|(n, v)| (n.clone(), v.group_by.clone())).collect();
		let taken = |n: &String| settings.views.iter().any(|v| v.name == *n);
		let to = |name: &str| -> String {
			match own.contains(name) {
				true => free(name, |n| taken(n) || n != name && own.contains(n)),
				false => drafted.get(name).cloned().or_else(|| layout(name)).and_then(of).unwrap_or_else(|| name.to_string()), // it is of no layout any more: opening it says so
			}
		};
		for (name, mut view) in std::mem::take(&mut library.views) {
			view.name = to(&name);
			library.views.insert(view.name.clone(), view);
		}
		for (name, mut draft) in std::mem::take(&mut library.drafts.views) {
			draft.name = to(&name);
			let kept = library.views.get(&draft.name).or_else(|| settings.views.iter().find(|v| v.name == draft.name));
			if kept.is_none_or(|kept| *kept == draft) {
				continue; // of one that is gone, or as it is kept
			}
			if let Some(other) = library.drafts.views.insert(draft.name.clone(), draft) {
				tracing::warn!("{key}: {} was drafted under two names: one draft is left behind", other.name);
			}
		}
		for workspace in library.workspaces.values_mut().chain(library.drafts.workspaces.values_mut()) {
			for layout in workspace.tiles.values_mut() {
				*layout = retitled(&key, layout, to);
			}
		}
		library.locked = library.locked.iter().map(|n| to(n)).collect();
		let moved = |item: Item| if let Item::View(name) = &item { Item::View(to(name)) } else { item };
		library.favorites = std::mem::take(&mut library.favorites).into_iter().map(moved).collect();
		library.ids = std::mem::take(&mut library.ids).into_iter().map(|(id, item)| (id, moved(item))).collect();
		for f in &mut library.forks {
			f.item = moved(f.item.clone());
			if let (Item::View(_), Owner::Team) = (&f.item, &f.upstream.owner) {
				f.upstream.version = None; // numbered when what a view hid made versions of it
				if !taken(&f.upstream.name)
					&& let Some(name) = layout(&f.upstream.name).and_then(of)
				{
					f.upstream.name = name;
				}
			}
		}
		views_of(&columns, &mut library, settings);
		unorphan(&key, &mut library, settings);
		fresh.push((key, library));
	}
	let mut pinned: Vec<(String, Shares)> = Vec::new();
	for (key, (mut shares, _)) in kept::<Shares>(&before.join("shared"), "shares")? {
		for snapshot in shares.0.iter_mut().flat_map(|p| &mut p.versions) {
			if let Construction::Workspace(workspace) = &mut snapshot.construction {
				for tiles in workspace.tiles.values_mut() {
					let to = |name: &str| match snapshot.carried.contains_key(name) {
						true => name.to_string(),
						false => layout(name).and_then(of).unwrap_or_else(|| name.to_string()), // it is of no layout any more: opening it says so
					};
					*tiles = retitled(&key, tiles, to);
				}
			}
		}
		pinned.push((key, shares));
	}
	for (key, library) in &fresh {
		write_library(key, library)?;
	}
	for (key, shares) in &pinned {
		write_shares(key, shares)?;
	}
	Ok(())
}

/// What `dir` keeps, by key, and the column layouts each kept: nothing else of it names one.
fn kept<T: serde::de::DeserializeOwned>(dir: &Path, what: &str) -> Result<Kept<T>> {
	use serde_json::Value;
	let named = |item: &Value| item.get("Columns").is_some();
	let linked = |link: &Value| link.as_str().is_some_and(|l| l.starts_with("/l/columns/"));
	let mut out = BTreeMap::new();
	for key in jsons(dir)? {
		let file = dir.join(format!("{key}.json"));
		let text = std::fs::read_to_string(&file).wrap_err_with(|| file.display().to_string())?;
		let read = || -> Result<(T, ColumnLayouts)> {
			let mut held: Value = serde_json::from_str(&text)?;
			let mut columns = BTreeMap::new();
			if let Some(library) = held.as_object_mut() {
				if let Some(kept) = library.remove("columns") {
					columns = serde_json::from_value(kept)?;
				}
				for (list, names) in [("favorites", &named as &dyn Fn(&Value) -> bool), ("forks", &|f| named(&f["item"])), ("received", &linked)] {
					if let Some(Value::Array(list)) = library.get_mut(list) {
						list.retain(|v| !names(v));
					}
				}
				if let Some(Value::Object(ids)) = library.get_mut("ids") {
					ids.retain(|_, item| !named(item));
				}
			} else if let Some(pins) = held.as_array_mut() {
				pins.retain(|pin| !named(&pin["item"]));
			}
			Ok((serde_json::from_value(held)?, columns))
		};
		out.insert(key.clone(), read().wrap_err_with(|| format!("{key}'s {what}"))?);
	}
	Ok(out)
}

fn views_of(columns: &ColumnLayouts, library: &mut Library, settings: &Settings) {
	for (name, kept) in columns {
		let name = free(name, |n| library.views.contains_key(n) || settings.views.iter().any(|v| v.name == *n));
		let group_by = Boxing::Groups(kept.by.clone());
		let view = View {
			shown: settings.views.iter().find(|v| v.group_by == group_by).map(|v| v.shown.clone()).unwrap_or_default(), // the team runs no such workflow any more
			name: name.clone(),
			group_by,
			boxes: Boxes {
				arrangement: kept.layout.clone(),
				tints: kept.tints.clone(),
				..Default::default()
			},
		};
		put(library, &Item::View(name), Construction::View(view));
	}
}

/// `layout` with each view's tab as `to` names it, once, and without those of panels there are no more.
fn retitled(who: &str, layout: &str, to: impl Fn(&str) -> String) -> String {
	use tilers::core::model::{PanelId, serial};
	let mut grid = match serial::load(layout) {
		Ok(grid) => grid,
		Err(e) => {
			tracing::warn!("{who}: a kept layout doesn't load: {e:?}"); // kept as it is: opening it says so
			return layout.to_string();
		}
	};
	let tabs = grid.cells.iter().map(|c| &c.group).chain(grid.floats.iter().map(|f| &f.group)).flat_map(|g| g.tabs.clone());
	let (mut renamed, mut gone) = (HashMap::new(), Vec::new());
	for id in tabs {
		if id.0.starts_with("builder:") || id.0.starts_with("library:columns") {
			gone.push(id);
		} else if let Some(name) = id.0.strip_prefix("view:") {
			let now = PanelId(format!("view:{}", to(name)));
			match renamed.values().any(|held| *held == now) {
				true => gone.push(id),
				false => _ = renamed.insert(id, now),
			}
		}
	}
	for id in &gone {
		grid.close(id);
	}
	let groups = grid.cells.iter_mut().map(|c| &mut c.group).chain(grid.floats.iter_mut().map(|f| &mut f.group));
	for tab in groups.flat_map(|g| &mut g.tabs) {
		if let Some(now) = renamed.get(tab) {
			*tab = now.clone();
		}
	}
	match gone.is_empty() && renamed.iter().all(|(was, now)| was == now) {
		true => layout.to_string(),
		false => serial::save(&grid),
	}
}

/// A viewer's scope nested in one the team's config no longer holds sits at the top.
fn unorphan(key: &str, library: &mut Library, settings: &Settings) {
	let there = |library: &Library, path: &str| library.scopes.contains_key(path) || scope_at(&settings.scopes, path).is_some();
	let orphan = |library: &Library| {
		let mut nested = library.scopes.keys().filter_map(|p| Some((p.clone(), p.rsplit_once(" / ")?)));
		nested.find_map(|(path, (parent, name))| (!there(library, parent)).then(|| (path.clone(), name.to_string())))
	};
	//LOOP each takes one to the top, where it is nested no more
	while let Some((path, name)) = orphan(library) {
		let to = free(&name, |n| there(library, n));
		tracing::info!("{key}: the scope {path} is {to} now");
		move_scopes(library, &path, &to);
	}
	let mut favorites = std::mem::take(&mut library.favorites);
	favorites.retain(|f| !matches!(f, Item::Scope(path) if !there(library, path)));
	library.favorites = favorites;
}

#[derive(Clone, PartialEq, serde::Deserialize)]
struct OldView {
	name: String,
	query: String,
	group_by: Boxing,
	sort: Order,
	shown: Vec<Shown>,
}
impl OldView {
	fn boxed(&self, boxes: Boxes) -> View {
		View {
			name: self.name.clone(),
			group_by: self.group_by.clone(),
			shown: self.shown.clone(),
			boxes,
		}
	}
}

#[derive(serde::Deserialize)]
struct OldColumns {
	by: GroupBy,
	#[serde(alias = "arrangement", default)]
	layout: Arrangement,
	#[serde(default)]
	tints: Tints,
}

#[derive(serde::Deserialize)]
struct OldScreen {
	tiles: Arrangement,
	#[serde(default)]
	views: BTreeMap<String, OldView>,
	columns: BTreeMap<String, BTreeMap<GroupBy, Arrangement>>,
	#[serde(default)]
	tints: BTreeMap<String, BTreeMap<GroupBy, Tints>>,
	#[serde(default)]
	locked: BTreeSet<String>,
}

#[derive(serde::Deserialize)]
struct OldLibrary {
	#[serde(default)]
	scope: Option<String>,
	#[serde(default)]
	workspace: Option<String>,
	on_screen: OldScreen,
	filters: BTreeMap<String, OldView>,
	workspaces: BTreeMap<String, Arrangement>,
	#[serde(default)]
	scopes: BTreeMap<String, Scope>,
	favorites: BTreeSet<Item>,
	#[serde(default)]
	ids: BTreeMap<String, Item>,
	#[serde(default)]
	forks: Vec<Forked>,
	#[serde(default)]
	recent: Vec<String>,
	#[serde(default)]
	autosaved: Option<jiff::Timestamp>,
	#[serde(default)]
	received: Vec<String>,
}
impl OldLibrary {
	/// The terms of the scope the screen sat in.
	fn terms(&self, who: &str, settings: &Settings, past: &Past) -> Terms {
		let Some(path) = &self.scope else {
			return Terms::default();
		};
		let own = Library {
			scopes: self.scopes.clone(),
			..Default::default()
		};
		let tree = own.scopes(&settings.scopes).unwrap_or_default(); // one lost its parent: the old board served them nothing either
		let left = || self.scopes.get(path).cloned().or_else(|| past.scope(path));
		match scope_at(&tree, path).cloned().or_else(left) {
			Some(scope) => scope.filter(),
			None => {
				tracing::warn!("{who}: the scope {path} is no longer there: the workspaces narrow by none");
				Terms::default()
			}
		}
	}

	fn library(&self, who: &str, settings: &Settings, past: &Past) -> Result<Library> {
		let screen = &self.on_screen;
		let scope = self.terms(who, settings, past);
		let shown = |name: &str| screen.views.get(name).or_else(|| self.filters.get(name)).cloned().or_else(|| past.view(name));
		let workspace = |tiles: &Arrangement| Workspace {
			tiles: tiles.clone(),
			lens: lens(who, scope.clone(), tiles, shown),
		};

		let mut workspaces: BTreeMap<String, Workspace> = self.workspaces.iter().map(|(name, tiles)| (name.clone(), workspace(tiles))).collect();
		let mut drafts = Drafts::default();
		let left = |kept: &Arrangement| {
			let mut tiles = kept.clone();
			tiles.extend(screen.tiles.clone());
			workspace(&tiles)
		};
		let open = match &self.workspace {
			Some(name) if let Some(kept) = self.workspaces.get(name) => {
				workspaces.insert(name.clone(), left(kept));
				name.clone()
			}
			Some(name) if let Some(theirs) = settings.workspaces.get(name) => {
				drafts.workspaces.insert(name.clone(), left(&theirs.tiles));
				name.clone()
			}
			_ => {
				let taken = |n: &String| workspaces.contains_key(n) || settings.workspaces.contains_key(n);
				let name = (1..).map(|n| format!("ws {n}")).find(|n| !taken(n)).expect("only so many are kept");
				workspaces.insert(name.clone(), workspace(&screen.tiles));
				name
			}
		};

		let mut scopes = self.scopes.clone();
		for view in self.filters.values() {
			match view.query.parse::<Terms>() {
				Ok(terms) if terms == Terms::default() => {}
				Ok(terms) => {
					let name = free(&view.name.replace(" / ", " - "), |n| scopes.contains_key(n) || settings.scopes.contains_key(n));
					scopes.insert(name, Scope::from(terms));
				}
				Err(QueryError::Text(_)) => {
					// a scope holds no words, a search does
					let name = free(&view.name, |n| workspaces.contains_key(n) || settings.workspaces.contains_key(n));
					let lens = Lens {
						scope: Slice::Terms(scope.clone()),
						search: view.query.parse().expect("only its words make it no terms"),
						sort: view.sort.clone(),
					};
					workspaces.insert(name, Workspace { tiles: Arrangement::new(), lens });
				}
				Err(e) => tracing::warn!("{who}: the query of {} never ran and is left behind: {e}", view.name),
			}
		}

		let boxes = |name: &str, by: &Boxing| match by {
			Boxing::Groups(by) => Boxes {
				arrangement: screen.columns.get(name).and_then(|c| c.get(by)).cloned().unwrap_or_default(), // never arranged
				tints: screen.tints.get(name).and_then(|t| t.get(by)).cloned().unwrap_or_default(),         // never tinted
				..Default::default()
			},
			Boxing::Chain => Boxes::default(), // no column was ever boxed by it
		};
		let views: BTreeMap<String, View> = self.filters.iter().map(|(name, v)| (name.clone(), v.boxed(boxes(name, &v.group_by)))).collect();
		for name in screen.views.keys().chain(screen.columns.keys()).chain(screen.tints.keys()).collect::<BTreeSet<_>>() {
			let Some(kept) = views.get(name).or_else(|| settings.views.iter().find(|v| v.name == *name)) else {
				continue; // gone since
			};
			let mut draft = match screen.views.get(name) {
				Some(edited) => edited.boxed(Boxes::default()),
				None => kept.clone(),
			};
			draft.boxes = boxes(name, &draft.group_by);
			if draft != *kept {
				drafts.views.insert(name.clone(), draft);
			}
		}

		let forks = self
			.forks
			.iter()
			.map(|f| Forked {
				item: f.item.clone(),
				upstream: match (&f.upstream.owner, f.upstream.version) {
					(Owner::Team, Some(v)) => Upstream {
						version: past.renumbered(&Item::new(f.item.shelf(), f.upstream.name.clone()), v),
						..f.upstream.clone()
					},
					_ => f.upstream.clone(),
				},
			})
			.collect();
		let received = self.received.iter().map(|l| link(l, past)).collect::<Result<_>>()?;
		Ok(Library {
			autosaved: self.autosaved.map(|at| (open.clone(), at)).into_iter().collect(),
			workspace: Some(open),
			views,
			workspaces,
			scopes,
			drafts,
			locked: screen.locked.clone(),
			favorites: self.favorites.clone(),
			ids: self.ids.clone(),
			forks,
			recent: self.recent.clone(),
			received,
			access: BTreeMap::new(), // shared with nobody before sharing was
		})
	}
}

/// What the view shown in the largest of `tiles` showing one narrowed and ordered by, in the widest band arranged;
/// else the first behind what is shown.
fn lens(who: &str, scope: Terms, tiles: &Arrangement, view: impl Fn(&str) -> Option<OldView>) -> Lens {
	let shown = tiles.values().rev().find_map(|layout| {
		shown_in(layout).unwrap_or_else(|e| {
			tracing::warn!("{who}: {e}"); // kept as it is: opening it says so
			None
		})
	});
	let fresh = Lens {
		scope: Slice::Terms(scope),
		..Default::default()
	};
	let Some(view) = shown.and_then(|name| view(&name)) else {
		return fresh; // it shows none, or one that is gone
	};
	match view.query.parse::<Query>() {
		Ok(search) => Lens { search, sort: view.sort, ..fresh },
		Err(e) => {
			tracing::warn!("{who}: the query of {} never ran and is left behind: {e}", view.name);
			Lens { sort: view.sort, ..fresh }
		}
	}
}

fn shown_in(layout: &str) -> Result<Option<String>> {
	let mut grid = tilers::core::model::serial::load(layout).map_err(|e| eyre!("a kept layout doesn't load: {e:?}"))?;
	grid.cells.sort_by_key(|c| std::cmp::Reverse(c.w * c.h));
	let up = grid.cells.iter().find_map(|c| c.group.active_panel().0.strip_prefix("view:").map(str::to_string));
	Ok(up.or(viewed(layout)?.into_iter().next()))
}

fn free(name: &str, taken: impl Fn(&String) -> bool) -> String {
	let numbered = (2..).map(|n| format!("{name} ({n})"));
	std::iter::once(name.to_string()).chain(numbered).find(|n| !taken(n)).expect("only so many are kept")
}

/// A link without its scope, to the same thing as the team's versions are numbered now.
fn link(old: &str, past: &Past) -> Result<ShareLink> {
	let (path, query) = old.split_once('?').unwrap_or((old, ""));
	let query: Vec<&str> = query.split('&').filter(|p| !p.is_empty() && !p.starts_with("scope=")).collect();
	let link = if query.is_empty() { path.to_string() } else { format!("{path}?{}", query.join("&")) };
	let mut link: ShareLink = link.parse().map_err(|e: String| eyre!(e))?;
	if link.owner == Owner::Team {
		link.version = past.renumbered(&link.item, link.version).unwrap_or(link.version); // of no commit held: it pins nothing either way
	}
	Ok(link)
}

#[derive(serde::Deserialize)]
struct OldPinned {
	item: Item,
	versions: Vec<OldSnapshot>,
}
#[derive(serde::Deserialize)]
struct OldSnapshot {
	construction: OldConstruction,
	carried: BTreeMap<String, u32>,
}
#[derive(Clone, serde::Deserialize)]
enum OldConstruction {
	View(OldView),
	Scope(Scope),
	Workspace(Arrangement),
}

fn pins(who: &str, old: Vec<OldPinned>, library: Option<&OldLibrary>, settings: &Settings, past: &Past) -> Shares {
	let scope = library.map(|l| l.terms(who, settings, past)).unwrap_or_default(); // a sharer who keeps nothing any more
	let pinned: BTreeMap<String, Vec<OldConstruction>> = old
		.iter()
		.filter_map(|p| match &p.item {
			Item::View(name) => Some((name.clone(), p.versions.iter().map(|s| s.construction.clone()).collect())),
			_ => None,
		})
		.collect();
	let construction = |s: &OldSnapshot| -> Construction {
		match s.construction.clone() {
			OldConstruction::View(view) => Construction::View(view.boxed(Boxes::default())),
			OldConstruction::Scope(scope) => Construction::Scope(scope),
			OldConstruction::Workspace(tiles) => {
				let shown = |name: &str| match s.carried.get(name) {
					Some(v) => match pinned.get(name)?.get((*v as usize).checked_sub(1)?)? {
						OldConstruction::View(view) => Some(view.clone()),
						_ => None,
					},
					None => past.view(name),
				};
				Construction::Workspace(Workspace {
					lens: lens(who, scope.clone(), &tiles, shown),
					tiles,
				})
			}
		}
	};
	let snapshot = |s: &OldSnapshot| Snapshot {
		construction: construction(s),
		carried: s.carried.clone(),
	};
	Shares(
		old.iter()
			.map(|p| Pinned {
				item: p.item.clone(),
				versions: p.versions.iter().map(snapshot).collect(),
			})
			.collect(),
	)
}

/// The team's config at each commit, oldest first.
struct Past(Vec<Commit>);
impl Past {
	async fn read(settings: &Settings) -> Result<Self> {
		let Some(source) = &settings.source else {
			return Ok(Past(Vec::new())); // unversioned: no library numbers a version of the team's
		};
		#[derive(serde::Deserialize)]
		struct File {
			board: Written,
		}
		#[derive(serde::Deserialize)]
		struct Written {
			#[serde(default)] // a commit may hold none
			views: Vec<toml::Value>,
		}
		let commits = tedi_task_operations::github::client::get()?
			.file_history(source_repo(source)?, &source.path, &source.branch)
			.await?;
		let mut out = Vec::new();
		for text in commits.into_iter().filter_map(|c| c.content) {
			let written = toml::from_str::<File>(&text)?.board;
			out.push(Commit {
				views: written.views,
				read: items(&super::team_of(&text)?),
			});
		}
		Ok(Past(out))
	}

	fn written(views: &[toml::Value], name: &str) -> Option<OldView> {
		let view = views.iter().find(|v| v.get("name").and_then(|n| n.as_str()) == Some(name))?;
		view.clone().try_into().ok() // written since views lost what they narrowed by
	}

	/// The team's, as it last narrowed.
	fn view(&self, name: &str) -> Option<OldView> {
		self.0.iter().rev().find_map(|c| Self::written(&c.views, name))
	}

	/// What the team's was of.
	fn layout(&self, name: &str) -> Option<Boxing> {
		self.0.iter().rev().find_map(|c| {
			if let Construction::View(view) = c.read.get(&Item::View(name.to_string()))? {
				Some(view.group_by.clone())
			} else {
				None
			}
		})
	}

	/// The team's, as it last was.
	fn scope(&self, path: &str) -> Option<Scope> {
		let item = Item::Scope(path.to_string());
		self.0.iter().rev().find_map(|c| {
			if let Some(Construction::Scope(scope)) = c.read.get(&item) {
				Some(scope.clone())
			} else {
				None
			}
		})
	}

	/// Version `v` of `item`, as numbered when a view's query and order made versions of it.
	fn renumbered(&self, item: &Item, v: u32) -> Option<u32> {
		let (mut old, mut new) = (0, 0);
		let (mut last_view, mut last_read, mut last) = (None, None, None::<&Construction>);
		for Commit { views, read } in &self.0 {
			let moved = match item {
				Item::View(name) => Self::written(views, name).is_some_and(|w| last_view.replace(w.clone()) != Some(w)),
				_ => read.get(item).is_some_and(|c| last_read.replace(c) != Some(c)),
			};
			old += u32::from(moved);
			new += u32::from(read.get(item).is_some_and(|c| last.replace(c) != Some(c)));
			if old == v {
				return Some(new);
			}
		}
		None
	}
}

struct Commit {
	/// As written.
	views: Vec<toml::Value>,
	/// As it reads now.
	read: BTreeMap<Item, Construction>,
}
