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
        errors[0].message.contains("E_DYN_SLOT_SUSPENDS"),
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
fn generator_send_reports_one_missing_frame_for_one_erased_actor_argument() {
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
                && error.message.contains("E_DYN_SLOT_SUSPENDS")),
        "{errors:?}"
    );
}

#[test]
fn generator_container_capabilities_survive_removal_and_iteration() {
    let output = check_source(include_str!(
        "../../../../tests/core-acceptance/cases/generator-send-containers.hew"
    ));
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}
