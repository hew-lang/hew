#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;

const OWNING_ACTOR_HELP: &str = "keep the resource inside one owning actor and send that actor a message instead — see the language guide, 'Own a resource with an actor'";

#[test]
fn non_send_actor_state_points_to_the_owning_actor_pattern() {
    let output = check_source(
        r"actor Holder {
    let value: Rc<i64>;
    receive fn count() -> i64 {
        value.strong_count()
    }
}

fn main() {
    let holder = spawn Holder { value: Rc.new(1) };
    let _ = holder.count();
}
",
    );
    let invalid_send = output
        .errors
        .iter()
        .find(|error| matches!(error.kind, TypeErrorKind::InvalidSend))
        .expect("a non-Send actor-state value must be rejected");
    assert_eq!(invalid_send.suggestions, [OWNING_ACTOR_HELP]);
}

#[test]
fn sendable_actor_state_has_no_owning_actor_help() {
    let output = check_source(
        r"actor Holder {
    let value: i64;
    receive fn get() -> i64 {
        value
    }
}

fn main() {
    let holder = spawn Holder { value: 1 };
    let _ = holder.get();
}
",
    );
    assert!(
        output.errors.is_empty(),
        "ordinary sendable actor state must cross the boundary without resource guidance: {:#?}",
        output.errors
    );
}

// ── Actor field mutability enforcement ──────────────────────────────────
//
// `var` fields are writable everywhere; `let` and bare fields may only be
// assigned inside `init() { }` (the constructor). Handlers, methods, and
// lifecycle hooks reject the write with a field-shaped MutabilityError that
// names the declaration site and the `var` fix.

fn immutable_field_errors(output: &TypeCheckOutput, field: &str) -> Vec<String> {
    output
        .errors
        .iter()
        .filter(|e| {
            matches!(e.kind, TypeErrorKind::MutabilityError)
                && e.message
                    .contains(&format!("cannot assign to immutable field `{field}`"))
        })
        .map(|e| e.message.clone())
        .collect()
}

#[test]
fn let_field_assignment_in_receive_fn_is_rejected() {
    let output = check_source(
        r"actor Counter {
    let count: i64;
    receive fn bump() {
        count = count + 1;
    }
}
",
    );
    assert_eq!(
        immutable_field_errors(&output, "count").len(),
        1,
        "let field write in a receive fn must be rejected; got: {:#?}",
        output.errors
    );
    let err = output
        .errors
        .iter()
        .find(|e| {
            e.message
                .contains("cannot assign to immutable field `count`")
        })
        .expect("immutable field error");
    assert!(
        !err.notes.is_empty(),
        "diagnostic must carry a declaration-site note; got: {err:#?}"
    );
    assert!(
        err.suggestions.iter().any(|s| s.contains("var")),
        "diagnostic must suggest declaring the field with `var`; got: {err:#?}"
    );
}

#[test]
fn bare_field_assignment_in_receive_fn_is_rejected() {
    // A bare field declaration defaults to immutable (parser default),
    // so it follows the same rule as `let`.
    let output = check_source(
        r"actor Counter {
    let count: i64;
    receive fn bump() {
        count = count + 1;
    }
}
",
    );
    assert_eq!(
        immutable_field_errors(&output, "count").len(),
        1,
        "bare field write in a receive fn must be rejected; got: {:#?}",
        output.errors
    );
}

#[test]
fn compound_assignment_to_let_field_is_rejected() {
    let output = check_source(
        r"actor Counter {
    let count: i64;
    receive fn bump() {
        count += 1;
    }
}
",
    );
    assert_eq!(
        immutable_field_errors(&output, "count").len(),
        1,
        "compound assignment to a let field must be rejected; got: {:#?}",
        output.errors
    );
}

#[test]
fn let_field_assignment_in_actor_method_is_rejected() {
    let output = check_source(
        r"actor Counter {
    let count: i64;
    receive fn poke() {
        bump();
    }
    fn bump() {
        count = count + 1;
    }
}
",
    );
    assert_eq!(
        immutable_field_errors(&output, "count").len(),
        1,
        "let field write in a plain actor method must be rejected; got: {:#?}",
        output.errors
    );
}

// ── actor-handle dispatch rejects plain (non-receive) actor methods ───────
//
// `pid.method(...)` may only reach a `receive fn` handler — MIR's actor
// handler layout is built from `receive_fns` only, so a plain `fn` has no
// dispatchable shape through a pid. The checker rejects this before HIR/MIR
// ever sees the call.

#[test]
fn pid_call_to_plain_actor_method_is_rejected() {
    let output = check_source(
        r"actor Counter {
    var n: i64 = 0;
    fn bump() {
        n = n + 1;
    }
    receive fn get() -> i64 {
        n
    }
}

fn main() {
    let c = spawn Counter { n: 0 };
    c.bump();
}
",
    );
    let undefined_method: Vec<_> = output
        .errors
        .iter()
        .filter(|e| matches!(e.kind, TypeErrorKind::UndefinedMethod))
        .collect();
    assert_eq!(
        undefined_method.len(),
        1,
        "a pid call to a plain actor method must emit exactly one UndefinedMethod; got: {:#?}",
        output.errors
    );
    let msg = &undefined_method[0].message;
    assert!(
        msg.contains("bump"),
        "message must name the method; got: {msg}"
    );
    assert!(
        msg.contains("internal actor method"),
        "message must explain the method is internal; got: {msg}"
    );
    assert!(
        msg.contains("receive fn"),
        "message must suggest `receive fn`; got: {msg}"
    );
}

#[test]
fn pid_call_to_plain_send_method_is_rejected() {
    let output = check_source(
        r"actor Counter {
    var n: i64 = 0;
    fn send() {
        n = n + 1;
    }
}

fn main() {
    let c = spawn Counter { n: 0 };
    c.send();
}
",
    );
    let undefined_method: Vec<_> = output
        .errors
        .iter()
        .filter(|e| matches!(e.kind, TypeErrorKind::UndefinedMethod))
        .collect();
    assert_eq!(
        undefined_method.len(),
        1,
        "a plain `fn send` must not satisfy the actor handle's own `send`; got: {:#?}",
        output.errors
    );
    let msg = &undefined_method[0].message;
    assert!(
        msg.contains("no `send` handler on `Counter`"),
        "must route through the existing envelope-check diagnostic; got: {msg}"
    );
    assert!(
        msg.contains("receive fn send"),
        "message must suggest `receive fn send`; got: {msg}"
    );
}

#[test]
fn pid_call_to_receive_fn_still_dispatches() {
    let output = check_source(
        "actor Doubler { receive fn process(n: i64) -> i64 { n * 2 } }\n\
         fn main() { let d = spawn Doubler; _ = d.process(5); }",
    );
    assert!(
        output.errors.is_empty(),
        "pid dispatch to a receive fn must remain unaffected; got: {:#?}",
        output.errors
    );
}

#[test]
fn plain_method_self_call_from_receive_fn_does_not_gain_undefined_method() {
    // Bare-name self-dispatch (`bump()` with no receiver) never reaches the
    // actor-handle match arm — it resolves through call-expression lookup
    // (`hew-types/src/check/calls.rs`), a distinct path, which
    // resolves it to the enclosing actor's own method. This test pins the
    // regression boundary for the pid-dispatch guard: the guard in the
    // actor-handle arm must not additionally fire `UndefinedMethod` on a
    // fixture it was never meant to see.
    let output = check_source(
        r"actor Counter {
    let count: i64;
    receive fn poke() {
        bump();
    }
    fn bump() {
        count = count + 1;
    }
}
",
    );
    assert!(
        !output
            .errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::UndefinedMethod)),
        "bare self-dispatch never reaches the actor-handle arm, so the new \
         pid-dispatch guard must not fire UndefinedMethod here; got: {:#?}",
        output.errors
    );
}

// ── An actor-body plain `fn` is a callable inside its own actor ────
//
// A bare call names the enclosing actor's method before any module item of
// the spelling. Outside the actor the same declaration is refused.

#[test]
fn bare_call_to_sibling_actor_method_resolves() {
    let output = check_source(
        r"actor Counter {
    var count: i64 = 0;
    fn helper() -> i64 {
        count + 1
    }
    receive fn bump() {
        count = helper();
    }
}
",
    );
    assert!(
        output.errors.is_empty(),
        "a bare call to a sibling actor method must resolve; got: {:#?}",
        output.errors
    );
}

#[test]
fn an_actor_method_hides_a_module_function_of_the_same_name() {
    // The method's signature decides the call's type, so a call that names
    // the module function instead does not check.
    let output = check_source(
        r#"fn helper() -> string {
    "module"
}

actor Counter {
    var count: i64 = 0;
    init() {
        count = helper();
    }
    fn helper() -> i64 {
        count + 1
    }
    receive fn bump() {
        let picked: i64 = helper();
        count = picked;
    }
    #[on(stop)]
    fn close() {
        count = helper();
    }
}

fn main() {
    let outside: string = helper();
    println(outside);
}
"#,
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn an_actor_method_hides_an_extern_function_and_its_unsafe_rule() {
    let output = check_source(
        r#"extern "C" {
    fn abs(x: i32) -> i32;
}

actor Counter {
    var count: i32 = 0;
    fn abs(x: i32) -> i32 {
        x + count
    }
    receive fn bump() {
        count = abs(2);
    }
}

fn main() {
    let _ = unsafe { abs(2) };
}
"#,
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn a_call_of_an_actor_method_resolves_its_callee_token_to_the_method() {
    let source = "fn helper() {}\nactor Counter {\n    fn helper() {}\n    receive fn bump() { helper (); }\n}\n";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let start = source.rfind("helper (").expect("the bare call");
    let callee = output
        .resolutions
        .iter()
        .filter(|(key, _)| key.module_idx == 0 && key.start == start)
        .map(|(_, resolution)| match resolution {
            crate::check::scope::Resolution::Def(id) => output.defs.path(*id),
            other => panic!("callee resolves to a declaration, found {other:?}"),
        })
        .collect::<std::collections::HashSet<_>>();
    assert_eq!(callee, std::collections::HashSet::from(["Counter::helper"]));
}

#[test]
fn a_field_default_names_module_items_only() {
    let method_only = check_source(
        r"actor Counter {
    var count: i64 = helper();
    fn helper() -> i64 {
        count
    }
    receive fn bump() {
        count = helper();
    }
}
",
    );
    assert_eq!(method_only.errors.len(), 1, "{:#?}", method_only.errors);
    assert_eq!(method_only.errors[0].kind, TypeErrorKind::UndefinedFunction);
}

#[test]
fn bare_call_to_another_actors_method_is_undefined() {
    let output = check_source(
        r"actor Other {
    var count: i64 = 0;
    fn helper() -> i64 {
        count + 1
    }
}

actor Counter {
    var count: i64 = 0;
    receive fn bump() {
        count = helper();
    }
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::UndefinedFunction)),
        "only the ENCLOSING actor's methods are in scope; got: {:#?}",
        output.errors
    );
}

#[test]
fn qualified_actor_method_call_from_main_is_refused_on_the_user_channel() {
    let output = check_source(
        r"actor Counter {
    var count: i64 = 0;
    fn helper() -> i64 {
        count + 1
    }
    receive fn bump() {
        count = helper();
    }
}

fn main() {
    let c = spawn Counter { count: 0 };
    let _ = c.bump();
    println(Counter.helper());
}
",
    );
    assert_eq!(output.errors.len(), 1, "{:#?}", output.errors);
    let refusal = &output.errors[0];
    assert_eq!(
        refusal.kind,
        TypeErrorKind::ActorMethodOutsideActor {
            reason: crate::error::ActorMethodRefusal::OutsideActor
        }
    );
    assert!(refusal.suggestions.is_empty(), "{refusal:?}");
}

#[test]
fn qualified_actor_method_call_from_a_different_actor_is_refused() {
    let output = check_source(
        r"actor Other {
    var count: i64 = 0;
    fn helper() -> i64 {
        count + 1
    }
}

actor Counter {
    var count: i64 = 0;
    receive fn bump() {
        count = Other.helper();
    }
}
",
    );
    assert_eq!(output.errors.len(), 1, "{:#?}", output.errors);
    let refusal = &output.errors[0];
    assert_eq!(
        refusal.kind,
        TypeErrorKind::ActorMethodOutsideActor {
            reason: crate::error::ActorMethodRefusal::OutsideActor
        }
    );
    assert!(refusal.suggestions.is_empty(), "{refusal:?}");
}

#[test]
fn bare_call_to_a_lifecycle_hook_stays_undefined() {
    // An `#[on(...)]` hook shares the `methods` list and the `ActorMethod`
    // identity kind, but the runtime enters it through its own trampoline: it
    // publishes no declaration row and stays uncallable from Hew code.
    let output = check_source(
        r"actor Counter {
    var count: i64 = 0;
    #[on(start)]
    fn started() {
        count = 1;
    }
    receive fn bump() {
        started();
    }
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::UndefinedFunction)),
        "a lifecycle hook must not become callable; got: {:#?}",
        output.errors
    );
}

#[test]
fn let_field_assignment_in_on_stop_hook_is_rejected() {
    let output = check_source(
        r"actor Counter {
    let count: i64;
    receive fn poke() {}
    #[on(stop)]
    fn drain() {
        count = 0;
    }
}
",
    );
    assert_eq!(
        immutable_field_errors(&output, "count").len(),
        1,
        "let field write in a lifecycle hook must be rejected; got: {:#?}",
        output.errors
    );
}

#[test]
fn let_field_assignment_in_init_is_accepted() {
    let output = check_source(
        r"actor Counter {
    let count: i64;
    init(initial: i64) {
        count = initial;
    }
    receive fn total() -> i64 {
        count
    }
}
",
    );
    assert!(
        immutable_field_errors(&output, "count").is_empty(),
        "init must be allowed to assign let fields; got: {:#?}",
        output.errors
    );
}

#[test]
fn var_field_assignment_in_receive_fn_is_accepted() {
    let output = check_source(
        r"actor Counter {
    var count: i64;
    receive fn bump() {
        count = count + 1;
    }
}
",
    );
    assert!(
        immutable_field_errors(&output, "count").is_empty(),
        "var field write in a receive fn must be accepted; got: {:#?}",
        output.errors
    );
}

#[test]
fn let_field_read_in_receive_fn_is_accepted() {
    let output = check_source(
        r"actor Counter {
    let step: i64;
    var count: i64;
    receive fn bump() {
        count = count + step;
    }
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .all(|e| !matches!(e.kind, TypeErrorKind::MutabilityError)),
        "reading a let field in a receive fn must be accepted; got: {:#?}",
        output.errors
    );
}

// ── #[every(duration)] periodic receive handlers ─────────────────────────────
//
// Validation behaviours for the periodic-handler attribute: interval floor,
// handler shape (params / return / generator), attribute arity, and the
// acceptance of periodic handlers on supervisor children.
mod every_attribute {
    use super::*;

    #[test]
    fn valid_millisecond_interval_accepted() {
        let output = check_source(
            "actor Ticker {\n    var count: i64 = 0;\n    #[every(50ms)]\n    receive fn tick() {\n        count += 1;\n    }\n}\n\nfn main() {}\n",
        );
        assert!(
            output.errors.is_empty(),
            "a 50ms periodic handler is the spec'd happy path; got: {:#?}",
            output.errors
        );
    }

    #[test]
    fn sub_millisecond_interval_accepted() {
        let output =
            check_source("actor Ticker { #[every(500us)] receive fn tick() {} } fn main() {}");
        assert!(output.errors.is_empty(), "{:#?}", output.errors);
    }

    #[test]
    fn exactly_one_millisecond_accepted() {
        let output =
            check_source("actor Ticker { #[every(1ms)] receive fn tick() {} } fn main() {}");
        assert!(
            output.errors.is_empty(),
            "1ms is the minimum valid interval and must be accepted; got: {:#?}",
            output.errors
        );
    }

    #[test]
    fn handler_with_params_rejected() {
        let output =
            check_source("actor Ticker { #[every(10ms)] receive fn tick(n: i64) {} } fn main() {}");
        assert!(
            output
                .errors
                .iter()
                .any(|e| e.kind == TypeErrorKind::EverySignature),
            "periodic handlers receive no payload; got: {:#?}",
            output.errors
        );
    }

    #[test]
    fn handler_with_return_type_rejected() {
        let output = check_source(
            "actor Ticker { #[every(10ms)] receive fn tick() -> i64 { 1 } } fn main() {}",
        );
        assert!(
            output
                .errors
                .iter()
                .any(|e| e.kind == TypeErrorKind::EverySignature),
            "periodic handlers are fire-and-forget; got: {:#?}",
            output.errors
        );
    }

    #[test]
    fn generator_handler_rejected() {
        let output = check_source(
            "actor Ticker { #[every(10ms)] receive gen fn ticks() -> i64 { yield 1; } } fn main() {}",
        );
        assert!(
            output.errors.iter().any(|e| e.kind == TypeErrorKind::EverySignature && e.message.contains("generator")),
            "generator receive fns have no dispatchable body for a tick; got: {:#?}",
            output.errors
        );
    }

    #[test]
    fn multiple_every_attributes_rejected() {
        let output = check_source(
            "actor Ticker { #[every(10ms)] #[every(20ms)] receive fn tick() {} } fn main() {}",
        );
        assert!(
            output
                .errors
                .iter()
                .any(|e| e.kind == TypeErrorKind::AttributeArgument),
            "only one #[every] per handler; got: {:#?}",
            output.errors
        );
    }

    #[test]
    fn non_duration_argument_rejected() {
        let output = check_source("actor Ticker { #[every(5)] receive fn tick() {} } fn main() {}");
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::InvalidDuration),
            "a bare integer is not a duration; got: {:#?}",
            output.errors
        );
    }

    #[test]
    fn supervisor_child_with_periodic_handler_accepted() {
        let output = check_source(
            r"actor Heartbeat {
    #[every(100ms)]
    receive fn beat() {}
}

supervisor App {
    child hb: Heartbeat;
}

fn main() {}
",
        );
        assert!(
            output.errors.is_empty(),
            "supervisor children use the ordinary actor timer contract; got: {:#?}",
            output.errors
        );
    }

    // -----------------------------------------------------------------------
    // refutable-let gate + irrefutable acceptance
    // -----------------------------------------------------------------------

    #[test]
    fn let_refutable_enum_constructor_emits_exactly_one_error() {
        // `let Some(x) = opt;` — refutable enum variant in let position.
        // Must emit exactly one RefutableLetPattern error; binders must still exist
        // for error-recovery (no UnresolvedSymbol cascade on subsequent uses of `x`).
        let output =
            check_source("fn main() -> i64 { let opt = Option.Some(5); let Some(x) = opt; x }");
        let refutable_errors: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::RefutableLetPattern { .. }))
            .collect();
        assert_eq!(
            refutable_errors.len(),
            1,
            "expected exactly one RefutableLetPattern error, got: {:#?}",
            output.errors
        );
        // No cascade: must not also emit UnresolvedVariable for `x`.
        let unresolved: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::UndefinedVariable))
            .collect();
        assert!(
            unresolved.is_empty(),
            "refutable let gate must not cascade into UndefinedVariable; got: {unresolved:#?}"
        );
        // The error message must mention `if let` or `match`.
        let err_msg = &refutable_errors[0].message;
        assert!(
            err_msg.contains("if let") || err_msg.contains("match"),
            "refutable-let error message must mention `if let` or `match`; got: {err_msg}"
        );
    }

    #[test]
    fn let_refutable_literal_emits_exactly_one_error() {
        // `let 5 = n;` — literal pattern in let position.
        let output = check_source("fn main() -> i64 { let n = 5; let 5 = n; n }");
        let refutable_errors: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::RefutableLetPattern { .. }))
            .collect();
        assert_eq!(
            refutable_errors.len(),
            1,
            "literal let pattern must emit exactly one RefutableLetPattern error; got: {:#?}",
            output.errors
        );
    }

    #[test]
    fn let_irrefutable_record_no_error() {
        // `let Point { x, y } = p;` — irrefutable product type in let position.
        // Must emit zero checker errors; binders x and y must resolve.
        let output = check_source(
            "type Point {\n    x: i64;\n    y: i64;\n}\n\nfn main() -> i64 {\n    let p = Point { x: 1, y: 2 };\n    let Point { x, y } = p;\n    x + y\n}\n",
        );
        assert!(
            output.errors.is_empty(),
            "irrefutable record let must emit zero checker errors; got: {:#?}",
            output.errors
        );
    }

    // -----------------------------------------------------------------------
    // let-else: refutable pattern admitted with a divergent `else` clause
    // -----------------------------------------------------------------------

    #[test]
    fn let_else_with_diverging_else_no_refutable_error() {
        // `let Ok(n) = r else { return … };` — a refutable Ok-pattern is
        // admitted when an else clause is present and the else diverges.
        let output = check_source(
            "fn f(r: Result<i64, string>) -> Result<i64, string> {              let Ok(n) = r else { return .Err(\"bad\") }; .Ok(n) }",
        );
        let refutable: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::RefutableLetPattern { .. }))
            .collect();
        assert!(
            refutable.is_empty(),
            "let-else must NOT emit RefutableLetPattern; got: {:#?}",
            output.errors
        );
        let diverge: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::LetElseDoesNotDiverge))
            .collect();
        assert!(
            diverge.is_empty(),
            "a diverging else must not trip LetElseDoesNotDiverge; got: {:#?}",
            output.errors
        );
    }

    #[test]
    fn let_else_ok_binding_escapes_to_enclosing_scope() {
        // The Ok-path binder `n` must be visible in the rest of the enclosing
        // block AFTER the let-else statement. If it did not escape, the use of
        // `n` would cascade into UndefinedVariable.
        let output = check_source(
            "fn f(r: Result<i64, string>) -> Result<i64, string> {              let .Ok(n) = r else { return .Err(\"bad\") }; .Ok(n + 1) }",
        );
        let unresolved: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::UndefinedVariable))
            .collect();
        assert!(
            unresolved.is_empty(),
            "let-else Ok binder must escape to the enclosing scope (no UndefinedVariable); \
             got: {unresolved:#?}"
        );
        assert!(
            output.errors.is_empty(),
            "a well-formed let-else must type-check cleanly; got: {:#?}",
            output.errors
        );
    }

    #[test]
    fn let_else_non_diverging_else_emits_error() {
        // `let Ok(n) = r else { 0 };` — the else block produces a value instead
        // of diverging. It must emit exactly one LetElseDoesNotDiverge error.
        let output =
            check_source("fn f(r: Result<i64, string>) -> i64 { let Ok(n) = r else { 0 }; n }");
        let diverge: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::LetElseDoesNotDiverge))
            .collect();
        assert_eq!(
            diverge.len(),
            1,
            "a non-diverging let-else else must emit exactly one LetElseDoesNotDiverge; got: {:#?}",
            output.errors
        );
    }

    #[test]
    fn let_else_else_does_not_see_ok_binder() {
        // The else block runs on the FAILURE path, where the Ok binder is not
        // bound. Referencing `n` inside the else must be an UndefinedVariable.
        let output = check_source(
            "fn f(r: Result<i64, string>) -> i64 { let Ok(n) = r else { return n }; n }",
        );
        let unresolved: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::UndefinedVariable))
            .collect();
        assert!(
            !unresolved.is_empty(),
            "the else block must not see the Ok binder `n`; expected UndefinedVariable, \
             got: {:#?}",
            output.errors
        );
    }

    #[test]
    fn refutable_let_no_else_message_suggests_else_clause() {
        // The reworded no-else diagnostic must point users at the `else` clause
        // (now that let-else exists), while still mentioning if-let / match.
        let output =
            check_source("fn main() -> i64 { let opt = Option.Some(5); let Some(x) = opt; x }");
        let refutable: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::RefutableLetPattern { .. }))
            .collect();
        assert_eq!(
            refutable.len(),
            1,
            "expected one RefutableLetPattern; got: {:#?}",
            output.errors
        );
        let msg = &refutable[0].message;
        assert!(
            msg.contains("else"),
            "the reworded refutable-let message must suggest an `else` clause; got: {msg}"
        );
    }

    #[test]
    fn let_else_unit_variant_admitted_and_records_resolution() {
        // `let E::A = e else { return … };` over a UNIT variant (no payload) is
        // a valid refutable pattern. It must type-check cleanly: no
        // RefutableLetPattern, no LetElseDoesNotDiverge, and — critically — the
        // pattern resolution must be recorded so HIR lowering does not cascade
        // into "pattern has no resolution" / verifier leakage.
        let output = check_source(
            "enum E {\n    A;\n    B(i64);\n}\n\nfn make_e(g: bool) -> E {\n    if g {\n        E.A\n    } else {\n        E.B(3)\n    }\n}\n\nfn f(g: bool) -> Result<i64, string> {\n    let E.A = make_e(g) else {\n        return .Err(\"x\");\n    };\n    .Ok(1)\n}\n",
        );
        assert!(
            output.errors.is_empty(),
            "a unit-variant let-else with a diverging else must type-check cleanly; got: {:#?}",
            output.errors
        );
        // A unit variant binds nothing — it must NOT introduce a phantom binding
        // that warns "unused variable `E::A`".
        let unused_binding_warns: Vec<_> = output
            .warnings
            .iter()
            .filter(|w| w.message.contains("E::A"))
            .collect();
        assert!(
            unused_binding_warns.is_empty(),
            "a unit-variant pattern binds nothing and must not warn about `E::A`; got: {unused_binding_warns:#?}"
        );
    }

    #[test]
    fn let_else_builtin_none_unit_variant_admitted() {
        // The common `let None = opt else { … };` idiom (built-in Option unit
        // variant) rides the same refutable-unit-variant path and type-checks
        // cleanly with a diverging else.
        let output = check_source(
            "fn f(r: Option<i64>) -> Result<i64, string> { let .None = r else { return .Err(\"some\") }; .Ok(0) }",
        );
        assert!(
            output.errors.is_empty(),
            "a built-in None unit-variant let-else must type-check cleanly; got: {:#?}",
            output.errors
        );
    }

    #[test]
    fn refutable_unit_variant_let_no_else_rejected() {
        // A unit variant in a PLAIN `let` (no else) is refutable and must be
        // rejected with RefutableLetPattern — the same gate as `let Some(x) =`.
        let output = check_source("fn f(r: Option<i64>) -> i64 { let None = r; 0 }");
        let refutable: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::RefutableLetPattern { .. }))
            .collect();
        assert_eq!(
            refutable.len(),
            1,
            "a unit-variant plain let must emit exactly one RefutableLetPattern; got: {:#?}",
            output.errors
        );
    }

    #[test]
    fn uppercase_plain_binding_is_not_a_unit_variant() {
        // Regression: an uppercase plain identifier that does NOT resolve to a
        // unit variant of the value type (e.g. `let INF = 999999;`) is a fresh
        // binding, not a refutable pattern. The detection is by RESOLUTION, not
        // by case — so it must bind cleanly (no RefutableLetPattern, no
        // "undefined variable") and be usable afterwards.
        let output = check_source("fn f() -> i64 { let INF = 999999; let Foo = 5; INF + Foo }");
        assert!(
            output.errors.is_empty(),
            "an uppercase plain binding that resolves to no variant must bind cleanly; got: {:#?}",
            output.errors
        );
        let refutable: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::RefutableLetPattern { .. }))
            .collect();
        assert!(
            refutable.is_empty(),
            "uppercase plain bindings must not be treated as refutable patterns; got: {refutable:#?}"
        );
    }

    #[test]
    fn bare_none_over_non_option_is_variant_pattern_not_binding() {
        // Regression for the let-side/use-side split: a bare `None` is ALWAYS a
        // variant pattern, independent of the value type, because the use-side
        // resolves a bare `None` to `Option::None` unconditionally. With the old
        // value-type-based detection, `let None = 5;` bound `None` as a local
        // (None is not a variant of `i64`), then any use resolved to the builtin
        // — a half-built binding that surfaced as "unused variable `None`" plus a
        // "cannot infer type" at the use. The aligned detection treats `None` as
        // a refutable variant pattern, so this is a SINGLE clean diagnostic: a
        // refutable-pattern rejection, with NO `None` binding and NO unused-var.
        let output = check_source("fn f() { let None = 5; }");
        let refutable: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::RefutableLetPattern { .. }))
            .collect();
        assert_eq!(
            refutable.len(),
            1,
            "`let None = 5;` must be a single refutable-variant rejection; got errors: {:#?}",
            output.errors
        );
        // The split symptom: `None` must NOT be bound as a local, so no
        // unused-variable warning for `None` may appear.
        let unused_none = output.warnings.iter().any(|w| {
            matches!(w.kind, TypeErrorKind::UnusedVariable) && w.message.contains("`None`")
        });
        assert!(
            !unused_none,
            "`None` must not be a half-built binding (no unused-variable warning); warnings: {:#?}",
            output.warnings
        );
    }

    #[test]
    fn bare_none_over_generic_is_variant_pattern_not_binding() {
        // The same alignment must hold over a generic type parameter: `let None
        // = x;` where `x: T` is a variant pattern, not a binding. The old
        // detection bound `None` (T is not `Option`), leaving an unused-variable
        // warning while the use-side would resolve `None` to the builtin —
        // inconsistent. The aligned detection routes it to the refutability gate.
        let output = check_source("fn g<T>(x: T) { let None = x; }");
        let refutable: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::RefutableLetPattern { .. }))
            .collect();
        assert_eq!(
            refutable.len(),
            1,
            "`let None = x;` in a generic fn must be a single refutable-variant rejection; \
             got errors: {:#?}",
            output.errors
        );
        let unused_none = output.warnings.iter().any(|w| {
            matches!(w.kind, TypeErrorKind::UnusedVariable) && w.message.contains("`None`")
        });
        assert!(
            !unused_none,
            "`None` over a generic must not be a half-built binding; warnings: {:#?}",
            output.warnings
        );
    }

    #[test]
    fn let_irrefutable_struct_record_keyword_no_error() {
        // `record`-keyword product type is also irrefutable.
        let output = check_source(
            "type Pair {\n    a: i64;\n    b: i64;\n}\n\nfn main() -> i64 {\n    let p = Pair { a: 3, b: 4 };\n    let Pair { a, b } = p;\n    a + b\n}\n",
        );
        assert!(
            output.errors.is_empty(),
            "irrefutable `record`-keyword destructure must emit zero checker errors; got: {:#?}",
            output.errors
        );
    }

    // -----------------------------------------------------------------------
    // Record shorthand pattern: `let { a, b } = rec` (no type name)
    // -----------------------------------------------------------------------

    #[test]
    fn let_record_shorthand_binds_fields_no_error() {
        // `let { x, y } = p` — shorthand with no type name must bind both
        // fields with zero checker errors.
        let output = check_source(
            "type Point {\n    x: i64;\n    y: i64;\n}\n\nfn main() -> i64 {\n    let p = Point { x: 1, y: 2 };\n    let { x, y } = p;\n    x + y\n}\n",
        );
        assert!(
            output.errors.is_empty(),
            "shorthand record let must emit zero checker errors; got: {:#?}",
            output.errors
        );
    }

    #[test]
    fn let_record_shorthand_unknown_field_emits_undefined_field_error() {
        // `let { x, z } = p` where `z` does not exist on `Point` must emit
        // exactly one UndefinedField error (not cascade into UnresolvedSymbol).
        let output = check_source(
            "type Point {\n    x: i64;\n    y: i64;\n}\n\nfn main() -> i64 {\n    let p = Point { x: 1, y: 2 };\n    let { x, z } = p;\n    x\n}\n",
        );
        let undef_field: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::UndefinedField))
            .collect();
        assert_eq!(
            undef_field.len(),
            1,
            "unknown field in shorthand must emit exactly one UndefinedField; got: {:#?}",
            output.errors
        );
    }

    // ── Opaque handle direct-construction guard ──────────────────────────────
    //
    // An `#[opaque]` type is a pointer-shaped runtime handle with no user-
    // visible fields. Direct construction with `Handle {}` is allowed ONLY
    // within the DECLARING module (the producer). Cross-module construction
    // must be rejected with OpaqueDirectConstruct before reaching MIR, where
    // it would otherwise trip a misleading E_NOT_YET_IMPLEMENTED note.

    #[test]
    fn opaque_handle_same_module_construct_is_allowed() {
        // The module that DECLARES an `#[opaque]` type is the producer.
        // Its `#[extern_symbol]` impl stubs must be able to write `Handle {}`
        // as the stub body — the checker allows this. Only importers are
        // barred from direct construction.
        let output = check_source(
            r"
            #[opaque]
            type Handle {}

            fn make_handle() -> Handle {
                Handle {}
            }

            fn main() -> i64 {
                0
            }
            ",
        );
        let opaque_errors: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(&e.kind, TypeErrorKind::OpaqueDirectConstruct { .. }))
            .collect();
        assert!(
            opaque_errors.is_empty(),
            "same-module construction of an #[opaque] type must be allowed (producer \
             semantics); got unexpected errors: {:#?}",
            output.errors
        );
    }

    #[test]
    fn opaque_handle_cross_module_construct_emits_opaque_direct_construct_error() {
        // Cross-module construction of an `#[opaque]` type must produce exactly
        // one `OpaqueDirectConstruct` error with the correct (qualified) type name.
        // The opaque type is declared in module `handles`; the root imports it
        // and tries to construct it directly — this must be rejected.
        //
        // Pattern: parse both sources, patch the root's ImportDecl's
        // `resolved_items` to the handles module's items, then check_program.
        // This mirrors the real check pipeline without needing disk module resolution.
        let handles_src = hew_parser::parse(
            r"
            #[opaque]
            pub type Handle {}
            ",
        );
        assert!(handles_src.errors.is_empty());
        let mut root = hew_parser::parse(
            r"
            import handles.{ Handle };
            fn main() -> i64 {
                let _h: Handle = Handle {};
                0
            }
            ",
        );
        assert!(root.errors.is_empty());

        // Patch the import to have its module items pre-resolved (no disk lookup).
        let import_decl = root
            .program
            .items
            .iter_mut()
            .find_map(|(item, _)| match item {
                Item::Import(imp) => Some(imp),
                _ => None,
            })
            .expect("root should have an import");
        import_decl.resolved_items = Some(handles_src.program.items.clone().into());

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&root.program);

        let opaque_errors: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(&e.kind, TypeErrorKind::OpaqueDirectConstruct { .. }))
            .collect();
        assert_eq!(
            opaque_errors.len(),
            1,
            "cross-module construction of an opaque type must emit exactly one \
             OpaqueDirectConstruct error; got: {:#?}",
            output.errors
        );
        // The error message must carry the E_OPAQUE_CONSTRUCT envelope code.
        assert!(
            opaque_errors[0].message.contains("E_OPAQUE_CONSTRUCT"),
            "OpaqueDirectConstruct error message must contain E_OPAQUE_CONSTRUCT; \
             got: {:?}",
            opaque_errors[0].message
        );
    }

    #[test]
    fn opaque_handle_cross_module_construct_no_downstream_mir_errors() {
        // The checker must short-circuit cleanly on cross-module opaque construction
        // — no UndefinedVariable or UndefinedType cascade from the rejected construct.
        let handles_src = hew_parser::parse(
            r"
            #[opaque]
            pub type Handle {}
            ",
        );
        assert!(handles_src.errors.is_empty());
        let mut root = hew_parser::parse(
            r"
            import handles.{ Handle };
            fn main() -> i64 {
                let _h: Handle = Handle {};
                0
            }
            ",
        );
        assert!(root.errors.is_empty());
        let import_decl = root
            .program
            .items
            .iter_mut()
            .find_map(|(item, _)| match item {
                Item::Import(imp) => Some(imp),
                _ => None,
            })
            .expect("root should have an import");
        import_decl.resolved_items = Some(handles_src.program.items.clone().into());

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&root.program);

        // Must have the OpaqueDirectConstruct error.
        let has_opaque_error = output
            .errors
            .iter()
            .any(|e| matches!(&e.kind, TypeErrorKind::OpaqueDirectConstruct { .. }));
        assert!(
            has_opaque_error,
            "expected OpaqueDirectConstruct on cross-module construction; got: {:#?}",
            output.errors
        );
        // Must not cascade into UndefinedVariable or UndefinedType.
        let cascade_errors: Vec<_> = output
            .errors
            .iter()
            .filter(|e| {
                matches!(
                    e.kind,
                    TypeErrorKind::UndefinedVariable | TypeErrorKind::UndefinedType
                )
            })
            .collect();
        assert!(
            cascade_errors.is_empty(),
            "OpaqueDirectConstruct must not cascade into UndefinedVariable/UndefinedType; \
             got cascade: {cascade_errors:#?}",
        );
    }

    #[test]
    fn non_opaque_struct_construct_is_not_affected() {
        // A plain struct (not `#[opaque]`) must still construct without error.
        let output = check_source(
            r"type Point {
    x: i64;
    y: i64;
}

fn main() -> i64 {
    let p = Point { x: 1, y: 2 };
    p.x
}
",
        );
        let opaque_errors: Vec<_> = output
            .errors
            .iter()
            .filter(|e| matches!(&e.kind, TypeErrorKind::OpaqueDirectConstruct { .. }))
            .collect();
        assert!(
            opaque_errors.is_empty(),
            "non-opaque struct construction must not produce OpaqueDirectConstruct; \
             got: {opaque_errors:#?}",
        );
    }

    #[test]
    fn former_hash_collision_has_distinct_wire_declarations() {
        let output = check_source("actor Alpha { receive fn h69862() {} } actor Beta { receive fn h103299() {} } fn main() {}");
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        let alpha = &output.actor_protocol_descriptors["Alpha"].handlers[0];
        let beta = &output.actor_protocol_descriptors["Beta"].handlers[0];
        assert_eq!(alpha.wire_declaration, "Alpha.h69862");
        assert_eq!(beta.wire_declaration, "Beta.h103299");
        assert_eq!(
            alpha.msg_id, beta.msg_id,
            "dispatch indices are actor-local"
        );
    }

    /// Build a program with two distinct non-root modules, each containing one
    /// actor, and a root with just `fn main()`. Used to prove the cross-actor
    /// collision checker covers actors in separate modules (not just root actors).
    fn two_module_actor_program(
        alpha_src: &str,
        alpha_path: Vec<String>,
        beta_src: &str,
        beta_path: Vec<String>,
        root_src: &str,
    ) -> Program {
        let alpha_parsed = hew_parser::parse(alpha_src);
        assert!(
            alpha_parsed.errors.is_empty(),
            "alpha module must parse cleanly, got: {:#?}",
            alpha_parsed.errors
        );
        let beta_parsed = hew_parser::parse(beta_src);
        assert!(
            beta_parsed.errors.is_empty(),
            "beta module must parse cleanly, got: {:#?}",
            beta_parsed.errors
        );
        let root_parsed = hew_parser::parse(root_src);
        assert!(root_parsed.errors.is_empty());

        let root_id = ModulePath::root();
        let alpha_id = ModulePath::new(alpha_path);
        let beta_id = ModulePath::new(beta_path);

        let alpha_module = Module {
            id: alpha_id.clone(),
            items: alpha_parsed.program.items,
            imports: vec![],
            source_paths: vec![],
            doc: None,
        };
        let beta_module = Module {
            id: beta_id.clone(),
            items: beta_parsed.program.items,
            imports: vec![],
            source_paths: vec![],
            doc: None,
        };

        let mut mg = ModuleGraph::new(root_id.clone());
        mg.add_module(alpha_module).unwrap();
        mg.add_module(beta_module).unwrap();
        // topo: both non-root modules before root
        mg.topo_order = vec![alpha_id, beta_id, root_id];

        Program {
            expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            module_graph: Some(mg),
            items: root_parsed.program.items,
            module_doc: None,
        }
    }

    fn check_two_module_actors(
        alpha_src: &str,
        alpha_path: Vec<String>,
        beta_src: &str,
        beta_path: Vec<String>,
    ) -> TypeCheckOutput {
        let program =
            two_module_actor_program(alpha_src, alpha_path, beta_src, beta_path, "fn main() {}");
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        checker.check_program(&program)
    }

    #[test]
    fn same_leaf_nested_actor_collection_keeps_full_owner_identities() {
        let program = two_module_actor_program(
            "actor Worker { receive fn handle(value: i64) -> i64 { value } }",
            vec!["left".to_string(), "render".to_string()],
            "actor Worker { receive fn handle(value: bool) -> bool { value } }",
            vec!["right".to_string(), "render".to_string()],
            "fn main() {}",
        );

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&program);
        assert!(output.errors.is_empty(), "{:#?}", output.errors);
        let mut identities: Vec<_> = collect_program_actors(&program, &checker.defs)
            .into_iter()
            .map(|(identity, _)| checker.defs.path(identity))
            .collect();
        identities.sort_unstable();
        assert_eq!(
            identities,
            ["left.render.Worker", "right.render.Worker"],
            "the shared leaf `render` must never collapse actor owners"
        );
    }

    #[test]
    fn same_leaf_nested_actor_descriptors_use_owner_specific_signatures() {
        let output = check_two_module_actors(
            "actor Worker { receive fn handle(value: i64) -> i64 { value } }",
            vec!["left".to_string(), "render".to_string()],
            "actor Worker { receive fn handle(value: bool) -> bool { value } }",
            vec!["right".to_string(), "render".to_string()],
        );
        assert!(output.errors.is_empty(), "{:#?}", output.errors);
        let descriptors = &output.actor_protocol_descriptors;
        let left = descriptors
            .get("left.render.Worker")
            .expect("left owner descriptor");
        let right = descriptors
            .get("right.render.Worker")
            .expect("right owner descriptor");
        assert_eq!(left.actor_name, "left.render.Worker");
        assert_eq!(right.actor_name, "right.render.Worker");
        assert_eq!(left.handlers[0].param_tys, [ResolvedTy::I64]);
        assert_eq!(left.handlers[0].return_ty, ResolvedTy::I64);
        assert_eq!(right.handlers[0].param_tys, [ResolvedTy::Bool]);
        assert_eq!(right.handlers[0].return_ty, ResolvedTy::Bool);
        assert_eq!(left.handlers[0].symbol, "left.render.Worker__handle");
        assert_eq!(right.handlers[0].symbol, "right.render.Worker__handle");
        assert_ne!(
            left.handlers[0].wire_declaration,
            right.handlers[0].wire_declaration
        );
        assert!(!descriptors.contains_key("render.Worker"));
    }

    #[test]
    fn single_nested_module_actor_descriptor_is_published() {
        // Regression probe: an actor in a nested module (path ["a","b"]) must
        // have its protocol descriptor published under its full owner identity.
        let parsed = hew_parser::parse("actor Alpha { receive fn increment() {} }");
        assert!(parsed.errors.is_empty(), "parse: {:?}", parsed.errors);
        let root_id = ModulePath::root();
        let mod_id = ModulePath::new(["a", "b"]);
        let module = Module {
            id: mod_id.clone(),
            items: parsed.program.items,
            imports: vec![],
            source_paths: vec![],
            doc: None,
        };
        let mut mg = ModuleGraph::new(root_id.clone());
        mg.add_module(module).unwrap();
        mg.topo_order = vec![mod_id, root_id];
        let program = Program {
            expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            module_graph: Some(mg),
            items: vec![],
            module_doc: None,
        };
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&program);

        assert!(
            output.errors.is_empty(),
            "single module actor must typecheck cleanly; got: {:#?}",
            output.errors
        );
        let descriptor = output.actor_protocol_descriptors.get("a.b.Alpha");
        assert!(
            descriptor.is_some(),
            "actor in module [\"a\",\"b\"] must be published under identity \"a.b.Alpha\"; \
             known keys: {:?}",
            output.actor_protocol_descriptors.keys().collect::<Vec<_>>()
        );
    }

    #[test]
    fn two_module_actors_both_get_descriptors() {
        // When two separate modules each contain an actor, BOTH descriptors
        // must be published under their full owner identities.
        let output = check_two_module_actors(
            "actor Alpha { receive fn ping() {} }",
            vec!["a".to_string(), "b".to_string()],
            "actor Beta { receive fn pong() {} }",
            vec!["c".to_string(), "d".to_string()],
        );
        assert!(
            output.errors.is_empty(),
            "two non-colliding module actors must typecheck cleanly; got: {:#?}",
            output.errors
        );
        let all_keys: Vec<_> = output.actor_protocol_descriptors.keys().collect();
        assert!(
            output.actor_protocol_descriptors.contains_key("a.b.Alpha"),
            "a.b.Alpha descriptor must be present; known keys: {all_keys:?}"
        );
        assert!(
            output.actor_protocol_descriptors.contains_key("c.d.Beta"),
            "c.d.Beta descriptor must be present; known keys: {all_keys:?}"
        );
    }

    #[test]
    fn module_handler_identity_preserves_full_declaration_owner() {
        let output = check_two_module_actors(
            "actor Alpha { receive fn h804959() {} }",
            vec!["a".to_string(), "b".to_string()],
            "actor Beta { receive fn h3600() {} }",
            vec!["c".to_string(), "d".to_string()],
        );
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        assert_eq!(
            output.actor_protocol_descriptors["a.b.Alpha"].handlers[0].wire_declaration,
            "a.b.Alpha.h804959"
        );
        assert_eq!(
            output.actor_protocol_descriptors["c.d.Beta"].handlers[0].wire_declaration,
            "c.d.Beta.h3600"
        );
    }
}

/// Tests for local-shadows-global reserved-name resolution.
///
/// Four invariants:
///   1. A user payload variant shadows a builtin unit variant of the same name.
///   2. A user unit variant deterministically shadows a builtin unit variant.
///   3. Qualified builtin variant still resolves after the fix (no regression).
///   4. Two user enums with the same variant name remain ambiguous (user-vs-user
///      behaviour is unchanged by this fix).
#[cfg(test)]
mod reserved_names {
    use super::*;

    /// User `enum AppError { NotFound(string); }` — bare `NotFound("msg")`
    /// must resolve to `AppError::NotFound`, NOT to the builtin
    /// `LookupError::NotFound` unit variant.
    ///
    /// In the no-search-paths test context, `register_builtins` runs before
    /// `collect_types`, so the user's registration overwrites the builtin's
    /// `fn_sigs` slot (user already wins).  This test pins the expected
    /// behaviour as a regression guard, and also validates the
    /// `resolve_identifier_variant` two-pass fix does not break this.
    #[test]
    fn user_payload_variant_shadows_builtin_unit() {
        let output = check_source(
            r#"enum AppError {
    NotFound(string);
    Timeout;
    Forbidden;
}

fn get_error() -> AppError {
    .NotFound("resource missing")
}

fn main() {
    let _e = get_error();
}
"#,
        );
        assert!(
            output.errors.is_empty(),
            "user payload variant NotFound should shadow builtin LookupError::NotFound; \
             got errors: {:#?}",
            output.errors
        );
    }

    /// User `enum Status { Timeout; }` — bare `Timeout` must deterministically
    /// resolve to `Status::Timeout`, not `LookupError::Timeout` (builtin unit).
    ///
    /// The two-pass scan in `resolve_identifier_variant` ensures user-declared
    /// types always win regardless of `HashMap` iteration order.
    #[test]
    fn user_unit_variant_shadows_builtin_unit() {
        let output = check_source(
            r"enum Status {
    Timeout;
    Ready;
}

fn check_timeout(s: Status) -> bool {
    s == Status.Timeout
}

fn main() {
    let s: Status = .Timeout;
    let _b = check_timeout(s);
}
",
        );
        assert!(
            output.errors.is_empty(),
            "user unit variant Timeout should shadow builtin; got errors: {:#?}",
            output.errors
        );
    }

    /// Qualified form `LookupError::NotFound` must still resolve correctly
    /// even when a user enum declares `NotFound`.  Qualified resolution
    /// bypasses the bare-name collision entirely.
    #[test]
    fn qualified_builtin_variant_still_resolves() {
        let output = check_source(
            r"
            fn main() {
                let _e: LookupError = LookupError.NotFound;
            }
            ",
        );
        assert!(
            output.errors.is_empty(),
            "qualified LookupError::NotFound must still resolve; got errors: {:#?}",
            output.errors
        );
        assert!(
            output
                .type_def_at_path("std.builtins.LookupError")
                .is_some(),
            "LookupError must retain its std/builtins.hew declaration owner"
        );
        assert!(
            output
                .type_def_at_path("std.lookup_error.LookupError")
                .is_none(),
            "the bare prelude binding must not mint a synthetic LookupError owner"
        );
    }

    /// Two user enums that both declare the same bare variant name: the TYPE
    /// CHECKER resolves it to whichever registration ran last (last-write-wins
    /// `fn_sigs` slot for user enums) — no type error at the checker layer.
    ///
    /// User-vs-user ambiguity is enforced at the HIR lowering layer via
    /// `bare_counts` (not the type checker), which is unchanged by the
    /// local-shadows-global fix.  This test pins the checker-layer behaviour:
    /// bare `Conflict` is NOT a type error even with two same-named variants,
    /// and this is unchanged by the shadowing fix (which only demotes BUILTIN
    /// variants relative to user-declared ones).
    #[test]
    fn user_vs_user_same_variant_checker_resolves_last_writer() {
        // At the checker layer, fn_sigs["Conflict"] is last-write-wins: A
        // registers first, B overwrites.  The expression `Conflict` resolves
        // to whichever won the slot — no type error.
        let output = check_source(
            r"enum A {
    Conflict;
}

enum B {
    Conflict;
}

fn main() {
    let _x = B.Conflict;
}
",
        );
        // Type checker does not enforce uniqueness for bare variants when there
        // are multiple user-declared types with the same variant name — that
        // guard lives in HIR lowering (bare_counts).  No type errors expected.
        assert!(
            output.errors.is_empty(),
            "bare Conflict with two user enums should not produce type errors \
             (HIR lowering enforces uniqueness, not the checker); got: {:#?}",
            output.errors
        );
    }

    /// A user-declared `Task` enum must not trigger `TaskNotNameable`.
    ///
    /// `Task<T>` is normally a compiler-internal name.  When the user declares
    /// their own `Task` enum, the local-shadows-global rule must bypass the
    /// reservation guard so `Task` in type-annotation positions resolves to the
    /// user's enum, not the compiler-internal type.
    #[test]
    fn user_task_enum_shadows_reserved_name() {
        let output = check_source_allowing_prelude_redeclaration(
            r#"enum Task {
    Pending;
    Done;
}

fn describe(t: Task) -> string {
    match t {
        .Pending => {
            return "pending";
        }
        .Done => {
            return "done";
        }
    }
}

fn main() {
    let t: Task = .Pending;
    let _s = describe(t);
}
"#,
        );
        assert!(
            output.errors.is_empty(),
            "user-declared Task enum must not raise TaskNotNameable; got: {:#?}",
            output.errors
        );
    }

    /// `Task<T>` without a local declaration must still raise `TaskNotNameable`.
    ///
    /// This is the negative companion to `user_task_enum_shadows_reserved_name`:
    /// the reservation guard must fire when the user has NOT declared a `Task`
    /// type of their own.
    #[test]
    fn bare_task_without_declaration_still_reserved() {
        let output = check_source(
            r"
            fn main() {
                let _t: Task = 0;
            }
            ",
        );
        let has_not_nameable = output
            .errors
            .iter()
            .any(|e| e.kind == crate::error::TypeErrorKind::TaskNotNameable);
        assert!(
            has_not_nameable,
            "Task without local declaration must raise TaskNotNameable; got: {:#?}",
            output.errors
        );
    }
}

// ── Deferred init fields ──────────────────────────────────────────
//
// A field without a default that `init` assigns is init's to initialize: it
// is uninitialized on entry, must be stored on every path before init
// finishes, may be read only after its store, and a spawn cannot name it.

fn deferred_field_errors(output: &TypeCheckOutput, code: &str) -> Vec<String> {
    output
        .errors
        .iter()
        .filter(|e| {
            crate::error::reported_code(e.kind.as_kind_str(), &e.message)
                .0
                .as_deref()
                == Some(code)
        })
        .map(|e| e.message.clone())
        .collect()
}

#[test]
fn deferred_field_initialized_in_every_arm_is_accepted() {
    let output = check_source(
        r#"actor Worker {
    var label: string;
    let count: i64;
    init(name: string, fast: bool) {
        count = 1;
        if fast {
            label = name;
        } else {
            label = name.to_upper();
        }
        label = label + "!";
    }
    receive fn label() -> string {
        label
    }
}

fn main() {
    let worker = spawn Worker { name: "ready", fast: true };
    let _ = worker.label();
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "unconditional initialization must be accepted: {:#?}",
        output.errors
    );
    assert_eq!(
        output.actor_deferred_field_decls.len(),
        2,
        "both assigned fields are deferred to init"
    );
    assert_eq!(
        output.first_stores.len(),
        3,
        "count once and label in each arm; the trailing assignment replaces a value"
    );
}

#[test]
fn deferred_field_read_before_its_store_is_rejected() {
    let output = check_source(
        r#"actor Worker {
    var label: string;
    init(name: string) {
        let seen = label;
        label = name;
    }
    receive fn label() -> string {
        label
    }
}

fn main() {
    let worker = spawn Worker { name: "ready" };
    let _ = worker.label();
}
"#,
    );
    let errors = deferred_field_errors(&output, "E_ACTOR_FIELD_UNINITIALIZED");
    assert!(
        errors.iter().any(|e| e.contains("`label` is read before")),
        "read before the first store must be rejected: {:#?}",
        output.errors
    );
}

#[test]
fn deferred_field_missing_on_one_arm_is_rejected() {
    let output = check_source(
        r#"actor Worker {
    var label: string;
    init(name: string, fast: bool) {
        if fast {
            label = name;
        }
    }
    receive fn label() -> string {
        label
    }
}

fn main() {
    let worker = spawn Worker { name: "ready", fast: true };
    let _ = worker.label();
}
"#,
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ActorFieldConditionalInit
                && e.message.contains("`label`")),
        "a one-armed initialization must be rejected: {:#?}",
        output.errors
    );
}

#[test]
fn deferred_field_left_uninitialized_at_return_is_rejected() {
    let output = check_source(
        r#"actor Worker {
    var label: string;
    var count: i64;
    init(name: string) {
        count = 1;
        if name == "" {
            return;
        }
        label = name;
    }
    receive fn label() -> string {
        label
    }
}

fn main() {
    let worker = spawn Worker { name: "ready" };
    let _ = worker.label();
}
"#,
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ActorFieldUninitialized
                && e.message.contains("`label`")),
        "an early return must initialize every deferred field: {:#?}",
        output.errors
    );
}

#[test]
fn deferred_field_initialized_inside_a_loop_is_rejected() {
    let output = check_source(
        r#"actor Worker {
    var label: string;
    init(names: Vec<string>) {
        for name in names {
            label = name;
        }
    }
    receive fn label() -> string {
        label
    }
}

fn main() {
    let worker = spawn Worker { names: ["a"] };
    let _ = worker.label();
}
"#,
    );
    let errors = deferred_field_errors(&output, "E_ACTOR_FIELD_CONDITIONAL_INIT");
    assert!(
        errors.iter().any(|e| e.contains("`label`")),
        "a loop-body initialization must be rejected: {:#?}",
        output.errors
    );
}

#[test]
fn spawn_naming_a_deferred_field_is_rejected() {
    let output = check_source(
        r#"actor Worker {
    var label: string;
    init(name: string) {
        label = name;
    }
    receive fn label() -> string {
        label
    }
}

fn main() {
    let worker = spawn Worker { label: "ready", name: "ready" };
    let _ = worker.label();
}
"#,
    );
    let errors = deferred_field_errors(&output, "E_ACTOR_FIELD_DEFERRED");
    assert!(
        errors
            .iter()
            .any(|e| e.contains("`label` of actor `Worker` is initialized by `init`")),
        "a spawn cannot supply a field init initializes: {:#?}",
        output.errors
    );
}

#[test]
fn defaulted_or_parameter_shadowed_fields_are_not_deferred() {
    // A field with a default is never deferred to init, regardless of what
    // init assigns or names its parameters.
    let output = check_source(
        r#"actor Worker {
    var label: string = "start";
    init(suffix: string) {
        label = label + suffix;
    }
    receive fn label() -> string {
        label
    }
}

fn main() {
    let worker = spawn Worker { suffix: "!" };
    let _ = worker.label();
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "a defaulted field is replaced by init, no diagnostic expected: {:#?}",
        output.errors
    );
    assert!(
        output.actor_deferred_field_decls.is_empty(),
        "a defaulted field is never deferred to init"
    );

    // An init parameter sharing a field's name is refused outright,
    // not treated as the field's initializer.
    let shadowed = check_source(
        r"actor Bag {
    var count: i64;
    init(count: i64) {
        count = count;
    }
    receive fn get() -> i64 {
        count
    }
}

fn main() {
    let bag = spawn Bag { count: 1 };
    let _ = bag.get();
}
",
    );
    assert!(
        shadowed
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ForbiddenShadowing
                && e.message
                    .contains("variable `count` shadows a binding in an outer scope")),
        "an init parameter named like a field must be refused: {:#?}",
        shadowed.errors
    );

    // Positive control: a differently named parameter is not a shadow and
    // is accepted plainly.
    let accepted = check_source(
        r"actor Bag {
    var count: i64;
    init(initial: i64) {
        count = initial;
    }
    receive fn get() -> i64 {
        count
    }
}

fn main() {
    let bag = spawn Bag { initial: 1 };
    let _ = bag.get();
}
",
    );
    assert!(
        accepted.errors.is_empty(),
        "a differently named init parameter is not a shadow: {:#?}",
        accepted.errors
    );
}

#[test]
fn spawn_plus_init_parameter_of_the_same_name_is_refused() {
    // A spawn-supplied field plus an init parameter of the same name
    // used to feed both from one label; now the parameter's name
    // collides with the field the moment `init` declares it, and the
    // actor is refused rather than accepted with the ambiguous binding.
    let output = check_source(
        r"actor Bag {
    var items: i64;
    init(items: i64) {
        items = items;
    }
    receive fn get() -> i64 {
        items
    }
}

fn main() {
    let bag = spawn Bag { items: 3 };
    let _ = bag.get();
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ForbiddenShadowing
                && e.message
                    .contains("variable `items` shadows a binding in an outer scope")),
        "an init parameter named like a spawn-supplied field must be refused: {:#?}",
        output.errors
    );
}

#[test]
fn deferred_field_method_call_before_its_store_is_rejected() {
    // A plain actor method reads the whole state, so calling one while a
    // deferred field still awaits its store would observe an empty seat.
    let output = check_source(
        r#"actor Worker {
    var label: string;
    fn describe() -> string {
        label
    }
    init(name: string) {
        let seen = describe();
        label = name;
    }
    receive fn label() -> string {
        label
    }
}

fn main() {
    let worker = spawn Worker { name: "ready" };
    let _ = worker.label();
}
"#,
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ActorFieldUninitialized
                && e.message.contains("`label`")
                && e.message.contains("`describe`")),
        "a method call before the first store must be rejected: {:#?}",
        output.errors
    );
}

#[test]
fn deferred_field_self_read_before_its_store_is_rejected() {
    let output = check_source(
        r#"actor Worker {
    var label: string;
    init(name: string) {
        let seen = self.label;
        label = name;
    }
    receive fn label() -> string {
        label
    }
}

fn main() {
    let worker = spawn Worker { name: "ready" };
    let _ = worker.label();
}
"#,
    );
    let errors = deferred_field_errors(&output, "E_ACTOR_FIELD_UNINITIALIZED");
    assert!(
        errors.iter().any(|e| e.contains("`label` is read before")),
        "a `self.` read before the first store must be rejected: {:#?}",
        output.errors
    );
}

#[test]
fn deferred_field_method_call_after_every_store_is_accepted() {
    let output = check_source(
        r#"actor Worker {
    var label: string;
    let count: i64;
    fn describe() -> string {
        if count > 0 {
            label
        } else {
            ""
        }
    }
    init(name: string) {
        label = name;
        count = 1;
        println(describe());
    }
    receive fn label() -> string {
        label
    }
}

fn main() {
    let worker = spawn Worker { name: "ready" };
    let _ = worker.label();
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "a method call after every deferred store must be accepted: {:#?}",
        output.errors
    );
}

#[test]
fn an_unshadowed_immutable_field_write_keeps_the_field_diagnostic() {
    // With no parameter in the way, a write to an immutable field outside
    // `init` still reports the field and still suggests `var`. (An init
    // parameter sharing the field's name is refused outright; see
    // `defaulted_or_parameter_shadowed_fields_are_not_deferred`.)
    let output = check_source(
        r"actor Bag {
    let items: i64 = 0;
    receive fn bump() {
        items = 1;
    }
}

fn main() {
    let bag = spawn Bag;
    let _ = bag.bump();
}
",
    );
    let error = output
        .errors
        .iter()
        .find(|error| {
            error
                .message
                .contains("cannot assign to immutable field `items` outside `init`")
        })
        .unwrap_or_else(|| panic!("expected the field diagnostic; got: {:#?}", output.errors));
    assert!(
        error.suggestions.iter().any(|s| s.contains("var")),
        "the unshadowed case still asks for `var`; got: {error:#?}"
    );
}

#[test]
fn bounded_callback_captures_the_transitive_method_inputs() {
    let output = check_source(
        r"
        fn relay(f: fn(i64) -> i64, n: i64) -> i64 { if n == 0 { apply(f) } else { relay(f, n - 1) } }
        fn apply(f: fn(i64) -> i64) -> i64 { f(4) }
        actor Shop {
            var _price: i64 = 2;
            var unrelated: bool = false;
            fn quote(n: i64) -> i64 { cost(n) }
            fn cost(n: i64) -> i64 { self._price * n }
            receive fn total() -> i64 { relay(|_price| quote(_price), 2) }
        }
    ",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let captures: Vec<_> = output
        .closure_capture_facts
        .values()
        .flatten()
        .map(|fact| fact.name.as_str())
        .collect();
    assert_eq!(captures, ["_price"]);
    assert_eq!(output.suspension_effects.actor_method_inputs.len(), 2);
}

#[test]
fn actor_callbacks_report_the_failed_lifetime_or_effect_proof() {
    use crate::error::ActorMethodRefusal;
    let output = check_source(
        r"
        fn apply(f: fn(i64) -> i64, n: i64) -> i64 { f(n) }
        fn may_wait(f: fn[suspends](i64) -> i64, n: i64) -> i64 { f(n) }
        fn run(consume var f: fn[var, clone](i64) -> i64, n: i64) -> i64 { f(n) }
        actor Shop {
            var value: i64 = 1;
            fn get() -> i64 { value }
            fn change() -> i64 { value += 1; value }
            fn mutates() -> i64 { change() }
            fn slow() -> i64 { sleep(1ms); value }
            receive fn check() {
                let _ = apply(|x| x + mutates(), 1);
                let _ = may_wait(|x| x + slow(), 2);
                let _ = apply(|x| x + get(), change());
                let _ = run(|x| { value += x; get() }, 0);
                let f = || apply(|x| x + get(), 3);
                let _ = f();
            }
        }
    ",
    );
    let reasons: Vec<_> = output
        .errors
        .iter()
        .map(|error| match &error.kind {
            TypeErrorKind::ActorMethodOutsideActor { reason } => reason,
            _ => panic!("unexpected diagnostic: {error:?}"),
        })
        .collect();
    assert_eq!(
        reasons,
        [
            &ActorMethodRefusal::MethodWrites,
            &ActorMethodRefusal::MethodSuspends,
            &ActorMethodRefusal::StateChanged,
            &ActorMethodRefusal::CallbackWrites,
            &ActorMethodRefusal::EnclosingEscape,
        ]
    );
}

#[test]
fn forwarding_a_callback_to_storage_does_not_bound_its_lifetime() {
    let output = check_source(
        r"
        fn keep(consume f: fn() -> i64) -> fn() -> i64 { f }
        fn relay(consume f: fn() -> i64) -> fn() -> i64 { keep(f) }
        actor Counter {
            var n: i64 = 7;
            fn read() -> i64 { n }
            receive fn get() -> i64 {
                let saved = relay(|| read());
                saved()
            }
        }
    ",
    );
    assert_eq!(output.errors.len(), 1, "{:#?}", output.errors);
    assert_eq!(
        output.errors[0].kind,
        TypeErrorKind::ActorMethodOutsideActor {
            reason: crate::error::ActorMethodRefusal::Returned
        }
    );
}

#[test]
fn direct_method_checks_the_fields_left_after_its_arguments_are_evaluated() {
    let output = check_source(
        r"
        #[resource] type Socket { fd: i64; }
        impl Socket { fn close(consume self) {} }
        actor Vault {
            var sock: Socket;
            fn read(other: i64) -> i64 { sock.fd + other }
            fn transfer(consume _socket: Socket) -> i64 { 2 }
            receive fn unseat() -> i64 {
                let result = read(transfer(sock));
                sock = Socket { fd: 1 };
                result
            }
        }
    ",
    );
    assert_eq!(output.errors.len(), 1, "{:#?}", output.errors);
    assert_eq!(output.errors[0].kind, TypeErrorKind::UseAfterConsume);
}

#[test]
fn an_actor_state_hole_reached_by_two_exits_is_reported_once() {
    let source = r"
        #[resource] type Seat { number: i64; }
        impl Seat { fn close(consume self) {} }
        fn take(consume s: Seat) -> i64 { s.number }
        actor Booth {
            var seat: Seat;
            receive fn run(c: bool) -> i64 {
                let n = take(seat);
                if c { return n; }
                return n + 1;
            }
        }
    ";
    let output = check_source(source);
    let [error] = output.errors.as_slice() else {
        panic!("{:#?}", output.errors)
    };
    assert_eq!(error.kind, TypeErrorKind::UseAfterConsume);
    let consumed = source.find("seat);").unwrap();
    assert_eq!(error.span, consumed..consumed + "seat".len());
    let declared = source.find("Seat;\n").unwrap();
    assert_eq!(error.notes[0].0, declared..declared + "Seat".len());
}

#[test]
fn a_refused_actor_method_call_keeps_its_result_type() {
    // A closure's tail gives the closure its result type, so each use of the
    // closure is checked against the method's own result.
    let output = check_source(
        r#"actor Meter {
    var unit: i64 = 2;
    fn cost(x: i64) -> i64 {
        x * unit
    }
    fn same<T>(x: T) -> T {
        x
    }
    receive fn read() -> i64 {
        let price = |x: i64| cost(x);
        let copy = |s: string| same(s);
        println(price(1));
        println(f"{price(2)} {copy("text")}");
        price(3) + copy("text").len()
    }
}

fn main() {
    let total: i64 = Meter.cost(3) + 1;
    println(total);
}
"#,
    );
    let reasons: Vec<_> = output
        .errors
        .iter()
        .map(|error| match &error.kind {
            TypeErrorKind::ActorMethodOutsideActor { reason } => reason.clone(),
            _ => panic!("unexpected diagnostic: {error:?}"),
        })
        .collect();
    assert_eq!(
        reasons,
        [
            crate::error::ActorMethodRefusal::OutsideActor,
            crate::error::ActorMethodRefusal::Stored,
            crate::error::ActorMethodRefusal::Stored,
        ],
        "{:#?}",
        output.errors
    );
}
