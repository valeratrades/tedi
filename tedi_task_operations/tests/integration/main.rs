//! Integration tests entry point, following https://matklad.github.io/2021/02/27/delete-cargo-integration-tests.html

mod common;
pub use common::*;

mod accounts;
mod assignees;
mod blocker_dependencies;
mod blocker_integrated;
mod board_edits;
mod closed_subtree;
mod conflict;
mod field_edit;
mod file_naming;
mod github_auth;
mod issue_preservation;
mod label_scheme;
mod linked_prs;
mod login;
mod pull;
mod pull_requests;
mod reset_conflict;
mod search;
mod selected;
mod sprints;
mod store_lock;
mod sync;
mod touch;
mod touch_parent;
mod view;
mod web;
mod workflow;

#[ctor::ctor(unsafe)]
fn init() {
	v_utils::install_color_eyre!();
	miette::set_hook(Box::new(|_| Box::new(miette::MietteHandlerOpts::new().terminal_links(true).build()))).expect("miette hook already set");
}
