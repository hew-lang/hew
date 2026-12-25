//! A call takes what it consumes after its other arguments.

use super::*;

const SOURCE: &str = r#"
#[resource]
type Req { path: string; id: i64; }
impl Req {
    fn close(consume self) {}
    fn label(self) -> string { self.path }
    fn bump(var self) -> string { self.id += 1; self.path }
    fn finish(consume self) -> string { self.path }
    fn respond(consume self, body: string) { let _ = body; }
}
type Pair { left: Req; right: Req; }
fn respond(consume req: Req, body: string) { let _ = body; }
fn both(consume req: Req, other: Req) { let _ = other; }
fn hold(pair: Pair, consume req: Req) { let _ = pair; }
fn later(consume req: Req, f: fn() -> string) { let _ = f; }
type Bag { items: Vec<Req>; }
fn see(req: Req, consume bag: Bag) { println(req.id); }
fn make() -> Req { Req { path: "/", id: 1 } }
"#;

fn errors(body: &str) -> Vec<TypeError> {
    let source = format!("{SOURCE}fn main() {{ var r = make(); {body} }}");
    check_source(&source).errors
}

#[test]
fn arguments_read_a_value_the_call_takes() {
    for body in [
        "r.respond(r.path);",
        "r.respond(r.label());",
        "respond(r, r.label());",
        "respond(req: r, body: r.path);",
        "let f = respond; f(r, r.label());",
        "let p = Pair { left: r, right: make() }; respond(p.left, p.left.path); p.right.close();",
        "respond(r, { r = make(); r.label() }); r.close();",
        "let f = move || respond(r, r.label()); f();",
        "scope { fork { respond(r, r.label()); }; }",
        "respond(r, { let other = make(); other.label() });",
    ] {
        let errors = errors(body);
        assert!(errors.is_empty(), "{body}: {errors:#?}");
    }
}

#[test]
fn arguments_cannot_change_or_keep_a_value_the_call_takes() {
    for body in [
        "both(r, r);",
        "respond(r, r.bump());",
        "respond(r, r.finish());",
        "r.respond(r.bump());",
        "r.respond(r.finish());",
        "later(r, || r.label());",
        "later(r, move || r.label());",
        "let f = move || later(r, || r.label()); f();",
        "respond(r, { if r.id == 1 { r = make(); } \"\" });",
        "respond(r, { if make().id == 1 { r = make(); } r.label() });",
        "respond(r, { let read = r.label(); r = make(); read });",
        "respond(r, r.label()); r.close();",
        "r.respond(r.label()); r.close();",
    ] {
        let errors = errors(body);
        assert!(
            errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::UseAfterMove
                    && error.message.contains("use of moved value `r`")),
            "{body}: {errors:#?}"
        );
    }
}

#[test]
fn arguments_cannot_lend_from_a_value_the_call_takes() {
    for (body, kind) in [
        (
            "let p = Pair { left: r, right: make() }; hold(p, p.left);",
            TypeErrorKind::OwnMutateBorrowed,
        ),
        (
            "let b = Bag { items: [r] }; see(b.items[0], b);",
            TypeErrorKind::OwnMutateBorrowed,
        ),
        (
            "let b = Bag { items: [r] }; see(bag: b, req: b.items[0]);",
            TypeErrorKind::UseAfterMove,
        ),
    ] {
        let errors = errors(body);
        assert!(
            errors.iter().any(|error| error.kind == kind),
            "{body}: {errors:#?}"
        );
    }
}
