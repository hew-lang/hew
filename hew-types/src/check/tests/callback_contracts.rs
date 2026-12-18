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
