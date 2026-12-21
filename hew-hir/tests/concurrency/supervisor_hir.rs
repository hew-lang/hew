//! HIR preserves supervisor declaration order and key bindings.

use hew_hir::{HirItem, HirSupervisorChild, HirSupervisorDecl};

use crate::support;

fn lower(source: &str) -> hew_hir::LowerOutput {
    support::checker_pipeline::lower_through_checker(source)
}

fn find_supervisor<'a>(output: &'a hew_hir::LowerOutput, name: &str) -> &'a HirSupervisorDecl {
    output
        .module
        .items
        .iter()
        .find_map(|item| match item {
            HirItem::Supervisor(s) if s.name == name => Some(s),
            _ => None,
        })
        .unwrap_or_else(|| panic!("expected supervisor `{name}` in lowered module"))
}

fn find_child<'a>(sup: &'a HirSupervisorDecl, name: &str) -> &'a HirSupervisorChild {
    sup.children
        .iter()
        .find(|c| c.name == name)
        .unwrap_or_else(|| panic!("expected child `{name}` in supervisor `{}`", sup.name))
}

/// Static-only supervisor: children get sequential indices starting at 0.
#[test]
fn static_children_get_sequential_slot_indices() {
    let output = lower(
        r"actor Cache {
    receive fn query() {}
}

actor Log {
    receive fn write() {}
}

actor Db {
    receive fn exec() {}
}

supervisor App {
    child cache: Cache;
    child log: Log;
    child db: Db;
}
",
    );
    let sup = find_supervisor(&output, "App");
    let cache = find_child(sup, "cache");
    let log = find_child(sup, "log");
    let db = find_child(sup, "db");

    assert!(!cache.is_set);
    assert_eq!(cache.slot_index, 0, "first static child is slot 0");
    assert!(!log.is_set);
    assert_eq!(log.slot_index, 1, "second static child is slot 1");
    assert!(!db.is_set);
    assert_eq!(db.slot_index, 2, "third static child is slot 2");
}

/// Set-only supervisor: the set child gets index 0 in the set space.
#[test]
fn set_child_gets_set_slot_index_zero() {
    let output = lower(
        r"actor Worker {
    receive fn ping() {}
}

supervisor Pool {
    children worker: Worker {} count: 2;
}
",
    );
    let sup = find_supervisor(&output, "Pool");
    let worker = find_child(sup, "worker");

    assert!(worker.is_set);
    assert_eq!(worker.slot_index, 0, "set child slot index is 0");
}

/// A `children worker: Worker {} count: 3` declaration lowers the arity clause into
/// `count` (the set size) and leaves `init_args` (the per-member init
/// template) untouched. The discriminator carries the count expr so the
/// checker and codegen can read it (verify-ast-carries-discriminator).
#[test]
fn count_clause_lowers_into_count() {
    let output = lower(
        r"actor Worker {
    receive fn ping() {}
}

supervisor Pool {
    children worker: Worker {} count: 3;
}
",
    );
    let sup = find_supervisor(&output, "Pool");
    let worker = find_child(sup, "worker");

    assert!(worker.is_set);
    assert!(
        worker.count.is_some(),
        "set count expr must be carried in count"
    );
    assert!(
        !worker.init_args.iter().any(|(name, _)| name == "count"),
        "the arity clause must NOT appear in the per-member init template"
    );
}

/// A set with `count:` plus a per-member init arg keeps the init arg in
/// `init_args` while the count goes to `count`.
#[test]
fn count_and_member_init_arg_are_separated() {
    let output = lower(
        r"actor Worker {
    var id: i64;
    receive fn ping() {}
}

supervisor Pool {
    children worker: Worker { id: 7 } count: 4;
}
",
    );
    let sup = find_supervisor(&output, "Pool");
    let worker = find_child(sup, "worker");

    assert!(worker.count.is_some(), "count → count");
    assert_eq!(
        worker.init_args.len(),
        1,
        "only the per-member `id` arg remains in init_args"
    );
    assert_eq!(worker.init_args[0].0, "id");
}

/// An actor field named `count` is an ordinary init field: arity lives in the
/// child's clause namespace, so the parenthesised list never reserves the
/// name. Here a static child sets `count: 0` as state, and a set of the same
/// actor would too.
#[test]
fn static_child_keeps_count_as_init_field() {
    let output = lower(
        r"actor Counter {
    var count: i64;
    receive fn tick() {}
}

supervisor App {
    child counter: Counter { count: 0 };
}
",
    );
    let sup = find_supervisor(&output, "App");
    let counter = find_child(sup, "counter");

    assert!(!counter.is_set);
    assert!(counter.count.is_none(), "static child has no count");
    assert_eq!(
        counter.init_args.len(),
        1,
        "`count` stays a per-child init field, arity clause or not"
    );
    assert_eq!(counter.init_args[0].0, "count");
}

#[test]
fn mixed_children_share_declaration_indices() {
    let output = lower(
        r"actor Cache {
    receive fn query() {}
}

actor Worker {
    receive fn ping() {}
}

supervisor App {
    child cache: Cache;
    children worker: Worker;
}
",
    );
    let sup = find_supervisor(&output, "App");
    let cache = find_child(sup, "cache");
    let worker = find_child(sup, "worker");

    assert!(!cache.is_set);
    assert_eq!(cache.slot_index, 0, "static child starts at 0");

    assert!(worker.is_set);
    assert_eq!(worker.slot_index, 1,);
}

#[test]
fn supervisor_decl_carries_checked_restart_budget_numbers() {
    let output = lower(
        r"actor Worker {
    receive fn ping() {}
}

supervisor Defaulted {
    child w: Worker;
}

supervisor Explicit {
    intensity: 3 within 2m;
    child w: Worker;
}

supervisor WholeMillis {
    intensity: 4 within 1000ms;
    child w: Worker;
}
",
    );
    let defaulted = find_supervisor(&output, "Defaulted");
    assert_eq!(
        defaulted.max_restarts,
        hew_hir::node::SupervisorBound::Fixed(10)
    );
    assert_eq!(
        defaulted.window_ns,
        hew_hir::node::SupervisorBound::Fixed(5_000_000_000)
    );

    let explicit = find_supervisor(&output, "Explicit");
    assert_eq!(
        explicit.max_restarts,
        hew_hir::node::SupervisorBound::Fixed(3)
    );
    assert_eq!(
        explicit.window_ns,
        hew_hir::node::SupervisorBound::Fixed(120_000_000_000)
    );

    let whole_millis = find_supervisor(&output, "WholeMillis");
    assert_eq!(
        whole_millis.max_restarts,
        hew_hir::node::SupervisorBound::Fixed(4)
    );
    assert_eq!(
        whole_millis.window_ns,
        hew_hir::node::SupervisorBound::Fixed(1_000_000_000)
    );
}
