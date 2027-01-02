use super::check_source;
use crate::check::effects::{EffectBody, SuspensionEffect};

#[test]
fn generator_effects_follow_the_actual_callback_on_pull_and_release() {
    let source = r"
        gen fn run(f: fn[clone]() -> i64) -> i64 { yield f(); }
        fn pure() -> i64 { 3 }
        fn work() -> i64 { sleep(1ms); 4 }
        fn slow() { for value in run(work) { println(value); } }
        fn release_slow() { let it = run(work); }
        #[nowait]
        fn fast() { for value in run(pure) { println(value); } }
        #[nowait]
        fn release_fast() { let it = run(pure); run(pure); let _ = run(pure); }
        #[nowait]
        fn first() { let it = run(pure); let value = it.next(); }
        fn main() { fast(); slow(); first(); release_slow(); release_fast(); }
    ";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    for (name, expected) in [
        ("fast", SuspensionEffect::Never),
        ("first", SuspensionEffect::Never),
        ("release_fast", SuspensionEffect::Never),
        ("slow", SuspensionEffect::MaySuspend),
        ("release_slow", SuspensionEffect::MaySuspend),
    ] {
        let actual = output
            .suspension_effects
            .bodies
            .iter()
            .find_map(|(body, effect)| {
                matches!(body, EffectBody::Declaration(id) if output.defs.path(*id) == name)
                    .then_some(*effect)
            });
        assert_eq!(actual, Some(expected), "{name}");
    }
}

#[test]
fn generator_effects_survive_bindings_and_factory_boundaries() {
    let output = check_source(
        r"
        gen fn pair() -> i64 { yield 1; yield 2; }
        fn make() -> Generator<i64, ()> { pair() }
        fn sum(consume it: Generator<i64, ()>) -> i64 {
            var total = 0;
            for value in it { total += value; }
            total
        }
        #[nowait]
        fn fast() -> i64 {
            let factory = pair;
            sum(factory()) + sum(make()) + sum(gen { yield 4; })
        }
        fn main() { println(fast()); }
    ",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn generator_wait_rejection_identifies_the_waiting_caller() {
    let source = r"
        gen fn waiting() -> i64 { let t = fork { 3 }; yield await t; }
        gen fn plain() -> i64 { yield 1; }
        fn erase(consume g: Generator<i64, ()>) -> dyn Iterator<Item = i64> { g }
        fn main() {
            let _a = erase(plain());
            let _b = erase(waiting());
        }
    ";
    let errors = check_source(source).errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert!(
        errors[0].kind == crate::error::TypeErrorKind::DynSlotSuspends,
        "{errors:?}"
    );
    assert_eq!(&source[errors[0].span.clone()], "erase(waiting())");
}

#[test]
fn generator_send_rejection_identifies_the_concrete_instantiation() {
    let source = r"
        fn require_send<T: Send>(consume _value: T) {}
        fn wrap<T>(consume v: T) { require_send(gen { let _x = v; yield 1; }); }
        fn main() { wrap(3); wrap(Rc.new(3)); }
    ";
    let errors = check_source(source).errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert!(errors[0].message.contains("Rc<i64>"), "{errors:?}");
    assert!(
        errors[0]
            .notes
            .iter()
            .any(|(span, _, _)| &source[span.clone()] == "wrap(Rc.new(3))"),
        "{errors:?}"
    );
}

#[test]
fn generator_send_reports_one_error_for_one_erased_actor_argument() {
    let source = r#"
        actor A {
            receive fn take(g: Generator<i64, ()>) { for x in g { println(x); } }
        }
        fn forward(a: A, consume g: Generator<i64, ()>) { a.take(g).expect("take"); }
        fn main() {
            let r = Rc.new(5);
            let a = spawn A;
            forward(a, gen { yield r.get(); });
        }
    "#;
    let errors = check_source(source).errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(errors[0].kind, crate::error::TypeErrorKind::InvalidSend);
    assert_eq!(&source[errors[0].span.clone()], "g");
}

#[test]
fn generator_vector_operations_keep_all_possible_producers() {
    let source = r"
        fn require_send<T: Send>(consume _value: T) {}
        gen fn plain() -> i64 { yield 1; }
        gen fn waiting() -> i64 { let t = fork { 3 }; yield await t; }
        fn main() {
            let r = Rc.new(7);
            var values: Vec<Generator<i64, ()>> = [plain()];
            values.push(gen { yield r.get(); });
            require_send(values);
            var work: Vec<Generator<i64, ()>> = [plain()];
            work.push(waiting());
            let _cursor: dyn Iterator<Item = i64> = work.remove(0);
        }
    ";
    let errors = check_source(source).errors;
    assert_eq!(errors.len(), 2, "{errors:?}");
    assert!(
        errors.iter().any(
            |error| &source[error.span.clone()] == "require_send(values)"
                && error.kind == crate::error::TypeErrorKind::InvalidSend
        ),
        "{errors:?}"
    );
    assert!(
        errors
            .iter()
            .any(|error| &source[error.span.clone()] == "work.remove(0)"
                && error.kind == crate::error::TypeErrorKind::DynSlotSuspends),
        "{errors:?}"
    );
}

#[test]
fn generator_container_capabilities_survive_removal_and_iteration() {
    let output = check_source(include_str!(
        "../../../../../tests/core-acceptance/cases/generator-send-containers.hew"
    ));
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn written_generator_send_errors_explain_the_local_boundary() {
    for source in [
        "fn need<T: Send>(consume _g: T) {}
         fn pass(consume g: Generator<i64, ()>) { need(g); }
         fn main() { pass(gen { yield 1; }); }",
        "actor A { receive fn take(g: Generator<i64, ()>) {} }
         fn pass(a: A, consume g: Generator<i64, ()>) { let _ = a.take(g); }
         fn main() { pass(spawn A, gen { yield 1; }); }",
        "fn need<T: Send>(consume _g: T) {}
         type Holder { g: Generator<i64, ()>; }
         fn main() { need(Holder { g: gen { yield 1; } }); }",
        "fn need<T: Send>(consume _g: T) {}
         type Holder { g: Generator<i64, ()>; }
         fn main() { let h = Holder { g: gen { yield 1; } }; need(h.g); }",
        "fn need<T: Send>(consume _g: T) {}
         fn local(consume g: Generator<i64, ()>) -> Generator<i64, ()> { g }
         fn main() { need(local(gen { yield 1; })); }",
        "actor A { receive fn mk() -> Generator<i64, ()> { gen { yield 1; } } }
         fn main() { let a = spawn A; let _ = a.mk(); }",
        "actor A { let g: Generator<i64, ()>; }
         fn pass(consume g: Generator<i64, ()>) { let _a = spawn A { g: g }; }
         fn main() { pass(gen { yield 1; }); }",
        "fn pass(consume g: Generator<i64, ()>) {
             let t = fork { for x in g { println(x); } }; let _ = await t;
         }
         fn main() { pass(gen { yield 1; }); }",
    ] {
        let errors = check_source(source).errors;
        assert_eq!(errors.len(), 1, "{source} {errors:?}");
        let error = &errors[0];
        assert!(
            error
                .message
                .contains("written `Generator` type is local-only"),
            "{error:?}"
        );
        assert!(
            error
                .suggestions
                .iter()
                .any(|help| help.contains("inferred")
                    && help.contains("fn hand_off<G: Send>(consume g: G)")),
            "{error:?}"
        );
    }
}

#[test]
fn generator_send_tracks_only_operands_still_waiting_at_yield() {
    for (first, second, rejects) in [
        ("Rc.new(7)", "{ yield 1; 2 }", true),
        ("{ Rc.new(7) }", "{ yield 1; 2 }", true),
        ("Rc.new(7)", "2", false),
    ] {
        let source = format!(
            r"
            fn require_send<T: Send>(consume x: T) {{}}
            fn combine(x: Rc<i64>, n: i64) -> i64 {{ x.get() + n }}
            fn main() {{
                require_send(gen {{
                    let n = combine({first}, {second});
                    yield n;
                }});
            }}
        "
        );
        let errors = check_source(&source).errors;
        assert_eq!(errors.len(), usize::from(rejects), "{source} {errors:?}");
        if rejects {
            assert!(errors[0].message.contains("Rc<i64>"), "{errors:?}");
        }
    }
}

#[test]
fn trait_dispatch_instantiates_generator_frame_obligations() {
    let source = r"
        trait Run { fn run(self); }
        type Wrapper<T> { value: T; }
        fn require_send<T: Send>(consume x: T) {}
        impl<T> Run for Wrapper<T> {
            fn run(self) {
                let v = self.value;
                require_send(gen { let _x = v; yield 1; });
            }
        }
        fn invoke<R: Run>(r: R) { r.run(); }
        fn main() { invoke(Wrapper { value: 1 }); invoke(Wrapper { value: Rc.new(7) }); }
    ";
    let errors = check_source(source).errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert!(errors[0].message.contains("Rc<i64>"), "{errors:?}");
    assert!(
        errors[0]
            .notes
            .iter()
            .any(|(span, _, _)| source[span.clone()]
                .contains("invoke(Wrapper { value: Rc.new(7) })")),
        "{errors:?}"
    );
}

#[test]
fn generator_send_tracks_match_and_if_let_wildcard_scrutinees() {
    let prelude = r"
        fn require_send<T: Send>(consume x: T) {}
        #[resource] type Local { r: Rc<i64>; }
        impl Local { fn close(consume self) {} }
        type P { r: Rc<i64>; n: i64; }
        fn eat(consume r: Local) -> i64 { r.r.get() }
        fn mk() -> Local { Local { r: Rc.new(1) } }
        fn mk_opt_res(n: i64) -> Option<Local> {
            if n > 0 { .Some(Local { r: Rc.new(n) }) } else { .None }
        }
        fn mk_opt() -> Option<Rc<i64>> { .Some(Rc.new(1)) }
    ";
    for (body, rejects) in [
        // Wildcard in match arm keeps the unbound scrutinee part alive across yield.
        ("match (mk(), 5) { (_, n) => { yield n; } }", true),
        // Match in expression position has the same scrutinee lifetime.
        (
            "let v = match (mk(), 5) { (_, n) => { yield n; n } }; let _ = v;",
            true,
        ),
        // Taken place with wildcard in match keeps the unbound part alive across yield.
        ("let p = (mk(), 5); match p { (_, n) => { yield n; } }", true),
        // Record wildcard (`..`) in match keeps unbound fields alive across yield.
        (
            "match (P { r: Rc.new(1), n: 2 }) { P { n, .. } => { yield n; } }",
            true,
        ),
        // Wildcard in if-let keeps the unbound payload alive across yield.
        ("if let .Some(_) = mk_opt() { yield 1; }", true),
        // Expression-position if-let with else holds unbound payload in then, not else.
        (
            "let v = if let .Some(_) = mk_opt() { yield 1; 1 } else { 2 }; let _ = v;",
            true,
        ),
        (
            "let v = if let .Some(_) = mk_opt() { 1 } else { yield 1; 2 }; let _ = v;",
            false,
        ),
        // While-let wildcard keeps unbound payload alive across yield.
        ("while let .Some(_) = mk_opt() { yield 1; break; }", true),
        // A bound payload is in scope for its whole arm, so it counts at a
        // yield there even after the arm has consumed it.
        (
            "match mk_opt_res(3) { .Some(r) => { let n = eat(r); yield n; } .None => {} }",
            true,
        ),
        (
            "if let .Some(r) = mk_opt_res(3) { let n = eat(r); yield n; }",
            true,
        ),
        (
            "var i = 2; while let .Some(r) = mk_opt_res(i) { let n = eat(r); yield n; i -= 1; }",
            true,
        ),
        (
            "let o = mk_opt_res(3); match o { .Some(r) => { let n = eat(r); yield n; } .None => {} } yield 1;",
            true,
        ),
        // Consuming the payload in a block of its own arm leaves nothing
        // in scope at a later yield.
        (
            "let n = match mk_opt_res(3) { .Some(r) => eat(r), .None => 0 }; yield n;",
            false,
        ),
        // Payload-free .None arm holds nothing across yield.
        (
            "match mk_opt_res(0) { .Some(r) => { let _ = eat(r); } .None => { yield 5; } }",
            false,
        ),
        // Bound payload NOT consumed before yield is still rejected via live-binding tracking.
        (
            "match mk_opt_res(3) { .Some(r) => { yield 1; let _ = eat(r); } .None => {} }",
            true,
        ),
        // Completed match releases scrutinee before a subsequent yield.
        (
            "match mk_opt() { .Some(_) => {}, .None => {} } yield 1;",
            false,
        ),
        // Let destructuring drops discarded fields before yield.
        ("let (_, n) = (mk(), 5); yield n;", false),
        (
            "let P { n, .. } = P { r: Rc.new(1), n: 2 }; yield n;",
            false,
        ),
    ] {
        let source = format!("{prelude} fn main() {{ require_send(gen {{ {body} }}); }}");
        let errors = check_source(&source).errors;
        assert_eq!(errors.len(), usize::from(rejects), "{body}: {errors:?}");
        if rejects {
            assert_eq!(
                errors[0].kind,
                crate::error::TypeErrorKind::InvalidSend,
                "{body}: {errors:?}"
            );
        }
    }
}

/// A generator that recurses at a growing type argument has a frame that holds
/// a deeper generator at every level. Classifying that frame terminates, and
/// the call is refused like the same recursion in a plain function.
#[test]
fn generator_recursion_at_a_growing_type_is_refused_at_the_call() {
    let source = "gen fn g<T>(x: Option<T>, n: i64) -> i64 {\n\
         yield n;\n\
         if n > 0 { let y: Option<Option<T>> = .None; for v in g(y, n - 1) { yield v; } }\n\
         }\n\
         fn main() { let x: Option<i64> = .None; for v in g(x, 2) { println(v); } }\n";
    let output = check_source(source);
    let [error] = output.errors.as_slice() else {
        panic!("expected one error, got: {:#?}", output.errors);
    };
    assert_eq!(
        error.kind,
        crate::error::TypeErrorKind::SpecializationLimit,
        "{error:#?}"
    );
    assert_eq!(&source[error.span.clone()], "g(x, 2)");
}

#[test]
fn generator_send_names_the_recursive_call_that_brings_in_the_type() {
    let source = r"
        fn need<T: Send>(consume g: T) -> T { g }
        fn f<T: Clone>(consume x: T, n: i64) -> i64 {
            var t: i64 = 0;
            for v in need(gen { let held = x.clone(); yield 1; let _u = held; }) { t += v; }
            if n > 0 { t += f(Rc.new(1), n - 1); }
            t
        }
        fn main() { println(f(1, 2)); }
    ";
    let errors = check_source(source).errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
    let spans: Vec<_> = errors[0]
        .notes
        .iter()
        .map(|(span, _, _)| &source[span.clone()])
        .collect();
    assert!(spans.contains(&"f(Rc.new(1), n - 1)"), "{errors:?}");
    assert!(!spans.contains(&"f(1, 2)"), "{errors:?}");
}

#[test]
fn generator_send_names_the_coercion_that_brings_in_the_type() {
    let source = r"
        fn need<T: Send>(consume g: T) -> T { g }
        type Holder<T> { x: T; }
        trait Walk { fn walk(self, n: i64) -> i64; }
        impl<T: Clone> Walk for Holder<T> {
            fn walk(self, n: i64) -> i64 {
                let x = self.x.clone();
                var t: i64 = 0;
                for v in need(gen { let _k = x; yield 1; }) { t += v; }
                if n > 0 {
                    let next: dyn Walk = Holder { x: Rc.new(1) };
                    t += next.walk(n - 1);
                }
                t
            }
        }
        fn main() {
            let w: dyn Walk = Holder { x: 1 };
            println(w.walk(2));
        }
    ";
    let errors = check_source(source).errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert!(
        errors[0]
            .notes
            .iter()
            .any(|(span, _, _)| &source[span.clone()] == "Holder { x: Rc.new(1) }"),
        "{errors:?}"
    );
}

#[test]
fn a_refused_generator_capture_points_at_the_yield_its_value_is_alive_at() {
    for consumer in [
        "let t = fork { for v in g { println(v); } }; let _ = await t;",
        "let _ = sink.run(move || { var t: i64 = 0; for v in g { t += v; } t });",
    ] {
        let source = format!(
            r"
            actor Sink {{
                receive fn run(f: fn[once, send]() -> i64) -> i64 {{ f() }}
            }}
            gen fn counts() -> i64 {{
                let shared = Rc.new(1);
                yield shared.get();
            }}
            fn main() {{
                let sink = spawn Sink;
                let g = counts();
                {consumer}
            }}
            "
        );
        let errors = check_source(&source).errors;
        let refused: Vec<_> = errors
            .iter()
            .filter(|error| error.kind == crate::error::TypeErrorKind::InvalidSend)
            .collect();
        assert_eq!(refused.len(), 1, "{errors:?}");
        assert!(
            refused[0]
                .notes
                .iter()
                .any(|(span, _, _)| source[span.clone()].starts_with("yield shared.get()")),
            "{errors:?}"
        );
        assert!(!refused[0].suggestions.is_empty(), "{errors:?}");
    }
}

#[test]
fn a_default_method_that_erases_is_checked_for_each_impl_that_inherits_it() {
    let program = |first: &str, second: &str| {
        format!(
            r"
            fn need<T: Send>(consume g: T) -> T {{ g }}
            type Holder<T> {{ x: T; }}
            trait Walk {{ fn[suspends] walk(self) -> i64; }}
            impl<T: Clone> Walk for Holder<T> {{
                fn walk(self) -> i64 {{
                    let x = self.x.clone();
                    let _g = need(gen {{ let _k = x; yield 1; }});
                    1
                }}
            }}
            trait Maker<T: Clone> {{
                fn item(self) -> T;
                fn go(self) -> i64 {{
                    let w: dyn Walk = Holder {{ x: self.item() }};
                    w.walk()
                }}
            }}
            type A {{ }}
            type B {{ }}
            {first}
            {second}
            fn main() {{ println(A {{ }}.go() + B {{ }}.go()); }}
            "
        )
    };
    let plain = "impl Maker<i64> for A { fn item(self) -> i64 { 1 } }";
    let text = r#"impl Maker<string> for B { fn item(self) -> string { "s" } }"#;
    let local = "impl Maker<Rc<i64>> for B { fn item(self) -> Rc<i64> { Rc.new(1) } }";
    let errors = check_source(&program(plain, text)).errors;
    assert!(errors.is_empty(), "{errors:?}");
    for source in [program(plain, local), program(local, plain)] {
        let errors = check_source(&source).errors;
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert_eq!(errors[0].kind, crate::error::TypeErrorKind::InvalidSend);
        assert!(errors[0].message.contains("Rc<i64>"), "{errors:?}");
    }
}

#[test]
fn a_task_or_callback_in_a_generic_function_is_checked_for_each_instance() {
    for consumer in [
        "let t = fork { var s: i64 = 0; for v in g { s += v; } s }; await t",
        "let c = need(move || { var s: i64 = 0; for v in g { s += v; } s }); c()",
        "match sink.run(move || { var s: i64 = 0; for v in g { s += v; } s }) \
         { .Ok(v) => v, .Err(_) => 0 }",
    ] {
        let program = |argument: &str| {
            format!(
                r"
                actor Sink {{
                    receive fn run(job: fn[send, once]() -> i64) -> i64 {{ job() }}
                }}
                fn need<T: Send>(consume g: T) -> T {{ g }}
                gen fn hold<T>(x: T) -> i64 {{ let _k = x; yield 1; }}
                fn run<T>(sink: Sink, x: T) -> i64 {{
                    let g = hold(x);
                    {consumer}
                }}
                fn main() {{
                    let sink = spawn Sink;
                    println(run(sink, {argument}));
                }}
                "
            )
        };
        let errors = check_source(&program("5")).errors;
        assert!(errors.is_empty(), "{consumer}: {errors:?}");
        let errors = check_source(&program("Rc.new(1)")).errors;
        assert_eq!(errors.len(), 1, "{consumer}: {errors:?}");
        assert_eq!(errors[0].kind, crate::error::TypeErrorKind::InvalidSend);
        assert!(errors[0].message.contains("Rc<i64>"), "{errors:?}");
    }
}
