use crate::common;

use hew_types::error::TypeErrorKind;

// ── Deliverable 1: Node::register tightens 2nd arg to T ────────────

/// Passing a freshly-spawned actor handle must typecheck without error.
#[test]
fn node_register_accepts_an_actor_handle() {
    let output = common::typecheck(
        r#"actor Worker {
    let n: i32;
    init() {}
}

fn main() {
    let pid = spawn Worker { n: 0 };
    let _ = Node.register("worker", pid);
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "Node::register with an actor handle should typecheck cleanly; got: {:#?}",
        output.errors
    );
}

/// An actor is the type of its handle, so no wrapper type names "any actor"
/// and the registered signature carries a free variable for the operand. The
/// call site proves the operand instead: an integer literal is refused there.
#[test]
fn node_register_rejects_integer_literal() {
    let output = common::typecheck(
        r#"
        fn main() {
            Node.register("worker", 42);
        }
    "#,
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::InvalidOperation
                && e.message.contains("expects an actor handle")),
        "Node::register with an integer should be refused as a non-handle operand; got: {:#?}",
        output.errors
    );
}

/// Discovery metadata is not an actor reference that can be registered.
#[test]
fn node_register_rejects_location() {
    let output = common::typecheck(
        r#"fn register(location: Location) {
    Node.register("worker", location);
}
"#,
    );
    assert!(
        output.errors.iter().any(|error| {
            error.kind == TypeErrorKind::InvalidOperation
                && error
                    .message
                    .contains("`Node.register` expects an actor handle")
                && error.message.contains("`Location` is not one")
        }),
        "Node::register must reject discovery metadata: {:#?}",
        output.errors
    );
}

// ── Deliverable 2: IntCmp accepts i32 operands ────────────────────────────────

/// `Node::register` reports a refused registration as a typed error.
#[test]
fn node_register_returns_a_register_result() {
    let output = common::typecheck(
        r#"actor Worker {
    let n: i32;
    init() {}
}

fn main() {
    let pid = spawn Worker { n: 0 };
    let registered: Result<(), RegisterError> = Node.register("worker", pid);
    let _ = registered;
    Node.unregister("worker");
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "Node::register should return Result<(), RegisterError>; got: {:#?}",
        output.errors
    );
}

/// `whereis<A>` names the actor type it expects and yields that handle.
#[test]
fn whereis_returns_the_named_actor_type() {
    let output = common::typecheck(
        r#"actor Worker {
    receive fn n() -> i64 { 1 }
}

fn main() {
    let found: Result<Worker, LookupError> = whereis<Worker>("worker");
    let _ = found;
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "whereis<Worker> should typecheck as Result<Worker, LookupError>; got: {:#?}",
        output.errors
    );
}

/// `whereis` yields a local actor handle, so its type argument must be one.
#[test]
fn whereis_rejects_a_non_actor_type() {
    let output = common::typecheck(
        r#"fn main() {
    let _ = whereis<i64>("worker");
}
"#,
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::InvalidOperation
                && e.message.contains("`whereis` expects an actor handle")),
        "whereis<i64> should be refused; got: {:#?}",
        output.errors
    );
}

/// An explicit i32 variable compared with an i32 literal must also be accepted.
#[test]
fn i32_compared_with_literal_typechecks() {
    let output = common::typecheck(
        r"
        fn main() {
            let x: i32 = 7;
            let ok: bool = x == 0;
        }
    ",
    );
    assert!(
        output.errors.is_empty(),
        "i32 == integer literal should typecheck cleanly; got: {:#?}",
        output.errors
    );
}
