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
