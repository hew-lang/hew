use crate::common;

use hew_types::error::TypeErrorKind;

/// Passing a freshly-spawned actor handle must typecheck without error.
#[test]
fn node_publish_accepts_an_actor_handle() {
    let output = common::typecheck(
        r#"actor Worker {
    let n: i32;
    init() {}
}

fn main() {
    let pid = spawn Worker { n: 0 };
    let _ = Node.publish("worker", pid, visibility: .Local);
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "Node::publish with an actor handle should typecheck cleanly; got: {:#?}",
        output.errors
    );
}

/// An actor is the type of its handle, so no wrapper type names "any actor"
/// and the registered signature carries a free variable for the operand. The
/// call site proves the operand instead: an integer literal is refused there.
#[test]
fn node_publish_rejects_integer_literal() {
    let output = common::typecheck(
        r#"
        fn main() {
            Node.publish("worker", 42, visibility: .Local);
        }
    "#,
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::InvalidOperation
                && e.message.contains("expects an actor handle")),
        "Node::publish with an integer should be refused as a non-handle operand; got: {:#?}",
        output.errors
    );
}

/// Discovery metadata is not an actor reference that can be registered.
#[test]
fn node_publish_rejects_location() {
    let output = common::typecheck(
        r#"fn register(location: Location) {
    Node.publish("worker", location, visibility: .Local);
}
"#,
    );
    assert!(
        output.errors.iter().any(|error| {
            error.kind == TypeErrorKind::InvalidOperation
                && error
                    .message
                    .contains("`Node.publish` expects an actor handle")
                && error.message.contains("`Location` is not one")
        }),
        "Node::publish must reject discovery metadata: {:#?}",
        output.errors
    );
}

/// `Node::publish` reports a refused registration as a typed error.
#[test]
fn node_publish_returns_a_register_result() {
    let output = common::typecheck(
        r#"actor Worker {
    let n: i32;
    init() {}
}

fn main() {
    let pid = spawn Worker { n: 0 };
    let registered: Result<Publication<Worker>, RegisterError> = Node.publish("worker", pid, visibility: .Local);
    registered.expect("worker").close();
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "Node::publish should return Result<Publication<Worker>, RegisterError>; got: {:#?}",
        output.errors
    );
}

/// `Node.lookup<A>` names the actor type it expects and yields that handle.
#[test]
fn lookup_returns_the_named_actor_type() {
    let output = common::typecheck(
        r#"actor Worker {
    receive fn n() -> i64 { 1 }
}

fn main() {
    let found: Result<Worker, LookupError> = Node.lookup<Worker>("worker");
    let _ = found;
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "Node.lookup<Worker> should typecheck as Result<Worker, LookupError>; got: {:#?}",
        output.errors
    );
}

/// `Node.lookup` yields an actor handle, so its type argument must be one.
#[test]
fn lookup_rejects_a_non_actor_type() {
    let output = common::typecheck(
        r#"fn main() {
    let _ = Node.lookup<i64>("worker");
}
"#,
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::InvalidOperation
                && e.message.contains("`Node.lookup` expects an actor handle")),
        "Node.lookup<i64> should be refused; got: {:#?}",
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
