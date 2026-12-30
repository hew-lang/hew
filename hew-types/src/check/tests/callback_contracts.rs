use super::check_source;

#[test]
fn generic_nowait_checks_dispatch_independent_calls_without_an_instance() {
    for use_site in [
        "",
        "println(call(g));",
        "let f: fn(i64) -> i64 = g; println(f(1));",
        "println([1, 2].map(g).len());",
        "println(g(1));",
    ] {
        let source = format!(
            r"
            #[nowait]
            pub fn g<T>(x: T) -> T {{ sleep(1ms); x }}
            fn call(f: fn(i64) -> i64) -> i64 {{ f(1) }}
            fn main() {{ {use_site} }}
        "
        );
        let output = check_source(&source);
        assert_eq!(output.errors.len(), 1, "{source}: {:?}", output.errors);
        let error = &output.errors[0];
        assert!(
            error.message.contains("nowait")
                && error
                    .notes
                    .iter()
                    .any(|(span, _, _)| &source[span.clone()] == "sleep(1ms)"),
            "{error:?}"
        );
    }
    let output = check_source("actor A { receive fn n() -> i64 { 1 } } #[nowait] pub fn g<T>(a: A, x: T) -> T { let _ = a.n(); x } fn main() {}");
    assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
}

#[test]
fn generic_nowait_selection_uses_function_value_specializations() {
    let source = r"
        trait Source { fn read(self) -> i64; }
        type Local {}
        type Remote {}
        impl Source for Local { fn read(self) -> i64 { 1 } }
        impl Source for Remote { fn read(self) -> i64 { sleep(1ms); 2 } }
        #[nowait]
        fn total<S: Source>(s: S) -> i64 { s.read() }
        fn call(f: fn(Remote) -> i64) -> i64 { f(Remote {}) }
        fn main() { println(total(Local {})); println(call(total)); }
    ";
    let output = check_source(source);
    assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
    let error = &output.errors[0];
    assert_eq!(&source[error.span.clone()], "total");
    assert!(error
        .notes
        .iter()
        .any(|(span, _, _)| &source[span.clone()] == "s.read()"));
    let good = source.replace("println(call(total));", "");
    assert!(check_source(&good).errors.is_empty());
}

#[test]
fn closure_storage_and_defer_constrain_captured_callbacks_at_the_caller() {
    for helper in [
        "fn wrap(f: fn[clone]() -> i64) -> fn() -> i64 { move || f() + 1 }",
        "fn wrap(f: fn[clone]() -> i64) -> Vec<fn() -> i64> { [move || f()] }",
        "fn wrap(f: fn[clone]() -> i64) { let g = move || f(); defer g(); }",
    ] {
        let source = format!(
            "{helper} fn work() -> i64 {{ sleep(1ms); 2 }} fn main() {{ let _ = wrap(work); }}"
        );
        let output = check_source(&source);
        assert_eq!(output.errors.len(), 1, "{source}: {:?}", output.errors);
        let error = &output.errors[0];
        assert_eq!(&source[error.span.clone()], "work", "{error:?}");
        assert!(
            error
                .notes
                .iter()
                .any(|(span, _, _)| span.end <= helper.len()),
            "{error:?}"
        );
        assert!(!error.message.contains("write `fn[suspends]`"));
        assert!(check_source(&source.replace("sleep(1ms);", ""))
            .errors
            .is_empty());
    }
}

#[test]
fn forked_parameter_invocation_constrains_both_spellings() {
    for form in ["fork f()", "fork { f() }"] {
        let source = format!("fn helper(f: fn[clone, send]() -> i64) -> i64 {{ let t = {form}; await t }} fn work() -> i64 {{ sleep(1ms); 1 }} fn main() {{ println(helper(work)); }}");
        let output = check_source(&source);
        assert_eq!(output.errors.len(), 1, "{source}: {:?}", output.errors);
        let error = &output.errors[0];
        assert_eq!(&source[error.span.clone()], "work");
        assert!(!error.notes.is_empty());
    }
}

#[test]
fn stored_suspending_callable_can_be_forked_directly_and_via_helper() {
    for form in [
        "for call in calls.into_iter() { let t = fork call(); total += await t; }",
        "for call in calls.into_iter() { let t = fork run(call); total += await t; }",
    ] {
        let source = format!(
            "fn run(consume call: fn[send, suspends]() -> i64) -> i64 {{ call() }} \
             fn helper(consume calls: Vec<fn[send, suspends]() -> i64>) -> i64 {{ var total = 0; {form} total }} \
             fn work() -> i64 {{ sleep(1ms); 1 }} \
             fn main() {{ let xs: Vec<fn[send, suspends]() -> i64> = [work]; println(helper(xs)); }}"
        );
        let output = check_source(&source);
        assert!(
            output.errors.is_empty(),
            "stored fn[send, suspends] callables should be forkable ({form}): {:?}",
            output.errors
        );
    }
}

#[test]
fn higher_order_storage_bounds_the_implementation_and_keeps_arguments_transparent() {
    let source = r"
        fn invoke(f: fn(i64) -> i64, x: i64) -> i64 { f(x) }
        fn pure(x: i64) -> i64 { x + 1 }
        type B { f: fn(fn(i64) -> i64, i64) -> i64; }
        fn main() { let b = B { f: invoke }; defer println(b.f(pure, 1)); }
    ";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let checked = source
        .replace("fn main()", "#[nowait] fn main()")
        .replace("defer ", "");
    let output = check_source(&checked);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let waiting = checked.replace("x + 1", "sleep(1ms); x + 1");
    let output = check_source(&waiting);
    assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
    assert!(output.errors[0].message.contains("nowait"));
    let bad = source.replace("{ f(x) }", "{ sleep(1ms); f(x) }");
    assert_eq!(check_source(&bad).errors.len(), 1);
}

#[test]
fn joined_values_report_the_failing_branch_once() {
    let source = "fn h(f: fn[nowait]() -> i64) -> i64 { f() } fn pure() -> i64 { 1 } fn work() -> i64 { sleep(1ms); 2 } fn main() { let c = true; println(h(if c { work } else { pure })); }";
    let output = check_source(source);
    assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
    assert_eq!(&source[output.errors[0].span.clone()], "work");
    let source="fn main() { let r = Rc.new(1); let n = 1; let g: fn[send]() -> i64 = match n { 1 => move || r.get(), _ => || 0 }; let t = fork g(); println(await t); }";
    let output = check_source(source);
    assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
    assert!(output.errors[0].message.contains("capture `r`"));
}

#[test]
fn no_wait_diagnostics_name_the_contract_and_preserve_written_effects() {
    let output = check_source("#[nowait] gen fn g() -> i64 { sleep(1ms); yield 1; } fn main() {}");
    assert!(
        output.errors[0].message.contains("generator"),
        "{:?}",
        output.errors
    );
    let output=check_source("#[nowait] gen fn g(f: fn() -> i64) -> i64 { yield f(); } fn main() { for x in g(|| { sleep(1ms); 3 }) { println(x); } }");
    assert!(
        !output.errors[0].message.contains("fn[nowait]"),
        "{:?}",
        output.errors
    );
    let output=check_source("fn clean(f: fn[nowait]() -> i64) -> i64 { f() } fn main() { let k: fn(fn[suspends]() -> i64) -> i64 = clean; }");
    assert!(
        output.errors[0].message.contains("fn[suspends]"),
        "{:?}",
        output.errors
    );
}

#[test]
fn trait_defaults_keep_their_body_effect_at_dynamic_and_static_calls() {
    let source = r"
        trait Reader { fn read(self) -> i64 { sleep(1ms); 7 } }
        type Device {}
        impl Reader for Device {}
        #[nowait]
        fn inspect(r: dyn Reader) -> i64 { r.read() }
        fn main() { let r: dyn Reader = Device {}; println(inspect(r)); }
    ";
    let errors = check_source(source).errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert!(
        errors[0].kind == crate::error::TypeErrorKind::DynSlotSuspends,
        "{errors:?}"
    );
    for valid in [
        source.replace("sleep(1ms);", ""),
        source
            .replace("fn read", "fn[suspends] read")
            .replace("#[nowait]", ""),
        source.replace("for Device {}", "for Device { fn read(self) -> i64 { 8 } }"),
    ] {
        let errors = check_source(&valid).errors;
        assert!(errors.is_empty(), "{errors:?}");
    }
    let direct = source.replace("dyn Reader", "Device");
    let errors = check_source(&direct).errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert!(errors[0].message.contains("#[nowait]"), "{errors:?}");
}

#[test]
fn trait_dispatch_selects_the_instantiated_callable_obligation() {
    let source = r"
        trait Run { fn run(self); }
        type Wrapper<T> { value: T; }
        type Other {}
        fn slow() { sleep(1ms); }
        impl<T> Run for Wrapper<T> {
            fn run(self) { let f: fn() = slow; f(); }
        }
        impl Run for Other { fn run(self) {} }
        fn invoke<R: Run>(r: R) { r.run(); }
        fn main() { invoke(Other {}); invoke(Wrapper { value: 1 }); }
    ";
    let errors = check_source(source).errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert!(errors[0].message.contains("slow"), "{errors:?}");
    assert_eq!(
        &source[errors[0].span.clone()],
        "invoke(Wrapper { value: 1 })"
    );
}

#[test]
fn nowait_checks_the_receive_body_including_generator_turns() {
    for handler in [
        "fn read() -> i64 { work(); 7 }",
        "gen fn read() -> i64 { work(); yield 7; }",
    ] {
        for body in ["", "sleep(1ms);"] {
            let source = format!(
                "fn work() {{ {body} }} actor A {{ #[nowait] receive {handler} }} fn main() {{}}"
            );
            let errors = check_source(&source).errors;
            assert_eq!(errors.len(), usize::from(!body.is_empty()), "{errors:?}");
            if !body.is_empty() {
                assert!(errors[0].message.contains("#[nowait]"), "{errors:?}");
            }
        }
    }
}

#[test]
fn trait_default_resolves_sibling_calls_on_the_selected_receiver() {
    let source = r"
        trait Reader {
            fn read(self) -> i64 { self.inner() }
            fn[suspends] inner(self) -> i64;
        }
        type Slow {}
        impl Reader for Slow { fn inner(self) -> i64 { sleep(1ms); 3 } }
        type Fast {}
        impl Reader for Fast { fn inner(self) -> i64 { 4 } }
        fn main() {
            let _fast: dyn Reader = Fast {};
            let _slow: dyn Reader = Slow {};
        }
    ";
    let errors = check_source(source).errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert!(
        errors[0].kind == crate::error::TypeErrorKind::DynSlotSuspends,
        "{errors:?}"
    );
    assert_eq!(&source[errors[0].span.clone()], "Slow {}");
}
