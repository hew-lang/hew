//! An `impl Trait for Type` takes the methods it leaves out from the type.
#[allow(
    clippy::wildcard_imports,
    reason = "test submodules share the checker's namespace"
)]
use super::*;

fn check(source: &str) -> TypeCheckOutput {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program)
}

fn accept(source: &str) {
    let output = check(source);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

/// The one error of `source`, which has `kind`.
fn refuse(source: &str, code: &str) -> TypeError {
    let output = check(source);
    let [error] = output.errors.as_slice() else {
        panic!("expected one error: {:#?}", output.errors);
    };
    assert_eq!(error.kind.as_kind_str(), code, "{error:#?}");
    error.clone()
}

const LABELLED: &str = "trait Labelled { fn label(self) -> string; }
type Card { n: i64; }
impl Card { fn label(self) -> string { \"card\" } }
fn show<T: Labelled>(x: T) -> string { x.label() }
fn hold(x: dyn Labelled) -> string { x.label() }
";

#[test]
fn a_method_of_the_right_name_is_not_enough() {
    for main in [
        "fn main() { show(Card { n: 1 }); }",
        "fn main() { hold(Card { n: 1 }); }",
    ] {
        let output = check(&format!("{LABELLED}{main}"));
        let [error] = output.errors.as_slice() else {
            panic!("{:#?}", output.errors);
        };
        assert!(
            error.suggestions[0].contains("write `impl Labelled for Card {}`"),
            "{error:#?}"
        );
        let [fix] = error.fixes.as_slice() else {
            panic!("{error:#?}");
        };
        assert_eq!(fix.edits[0].new_text, "\n\nimpl Labelled for Card {}");
        let end = LABELLED.find("n: i64; }").unwrap() + "n: i64; }".len();
        assert_eq!(fix.edits[0].span.start, end);
    }
}

#[test]
fn an_empty_impl_uses_the_types_own_method() {
    accept(&format!(
        "{LABELLED}impl Labelled for Card {{}}
        fn main() {{ show(Card {{ n: 1 }}); hold(Card {{ n: 1 }}); Labelled.label(Card {{ n: 1 }}); }}"
    ));
}

#[test]
fn own_methods_declared_after_the_impl_count() {
    accept(
        "trait Scale { fn scale(self, factor: i64) -> i64; fn name(self) -> string; }
        impl Scale for Brick { fn name(self) -> string { \"brick\" } }
        type Brick {}
        impl Brick { fn scale(self, factor: i64) -> i64 { factor } }
        fn resize<T: Scale>(t: T) -> i64 { t.scale(2) }
        fn main() { resize(Brick {}); }",
    );
}

#[test]
fn associated_types_and_generic_methods_take_own_methods() {
    accept(
        "trait Convert { type Out; fn convert<U: Clone>(self, other: U) -> Self.Out; }
        type Card<T> { item: T; }
        impl<T> Card<T> { fn convert<V: Clone>(self, other: V) -> i64 { 1 } }
        impl<T> Convert for Card<T> { type Out = i64; }
        fn run<C: Convert>(c: C) -> C.Out { c.convert(true) }
        fn main() { let _n: i64 = run(Card { item: 1 }); }",
    );
}

#[test]
fn an_own_method_that_differs_is_refused_at_the_impl() {
    for (own, difference) in [
        ("fn area(self) -> string { \"\" }", "returns `string`"),
        (
            "fn area(self, scale: i64) -> i64 { scale }",
            "has 1 parameter(s)",
        ),
        ("fn area(consume self) -> i64 { 1 }", "takes `consume self`"),
        ("fn area<T>(self) -> i64 { 1 }", "has 1 type parameter(s)"),
    ] {
        let error = refuse(
            &format!(
                "trait Area {{ fn area(self) -> i64; }}
                type Square {{ side: i64; }}
                impl Square {{ {own} }}
                impl Area for Square {{}}
                fn main() {{}}"
            ),
            "E_TRAIT_IMPL_SIGNATURE",
        );
        assert!(error.message.contains(difference), "{error:#?}");
    }
}

#[test]
fn an_own_method_needs_no_more_than_the_impl_promises() {
    let program = |bound: &str| {
        format!(
            "trait Show {{ fn show(self) -> string; }}
            type Box<T> {{ item: T; }}
            impl<T: Display> Box<T> {{ fn show(self) -> string {{ f\"{{self.item}}\" }} }}
            impl<T{bound}> Show for Box<T> {{}}
            fn main() {{}}"
        )
    };
    accept(&program(": Display"));
    let error = refuse(&program(""), "E_TRAIT_IMPL_SIGNATURE");
    assert!(error.message.contains("does not always meet"), "{error:#?}");
}

#[test]
fn what_no_own_method_supplies_is_missing() {
    let error = refuse(
        "trait Named { fn label(self) -> string; fn code(self) -> i64; }
        type Widget {}
        impl Widget { fn label(self) -> string { \"w\" } }
        impl Named for Widget {}
        fn main() {}",
        "E_TRAIT_IMPL_MISSING_METHOD",
    );
    assert!(error.message.ends_with("missing required method(s): code"));
}

#[test]
fn another_traits_method_does_not_fill_a_slot() {
    refuse(
        "trait A { fn name(self) -> string; }
        trait B { fn name(self) -> string; }
        type Card {}
        impl A for Card { fn name(self) -> string { \"a\" } }
        impl B for Card {}
        fn main() {}",
        "E_TRAIT_IMPL_MISSING_METHOD",
    );
}

#[test]
fn a_built_in_method_needs_a_written_one() {
    let error = refuse(
        "trait Sized { fn len(self) -> i64; }
        impl Sized for Vec<i64> {}
        fn main() {}",
        "E_TRAIT_IMPL_MISSING_METHOD",
    );
    assert!(error.suggestions[0].contains("is built in"), "{error:#?}");
}

#[test]
fn advice_lists_the_impls_and_what_goes_in_them() {
    let error = refuse(
        "trait Item { type Key; fn key(self) -> i64; }
        trait Entry: Item { fn twice(self) -> i64; fn size(self) -> i64 { 1 } }
        type Doc {}
        impl Doc { fn twice(self) -> string { \"\" } }
        fn use_it<T: Entry>(t: T) {}
        fn main() { use_it(Doc {}); }",
        "E_TRAIT_BOUND",
    );
    assert_eq!(
        error.suggestions,
        [
            "`Doc.twice` returns `string`, but `Entry` declares `i64`",
            "write `impl Entry for Doc` with `twice`",
            "write `impl Item for Doc` with `type Key` and `key`",
        ]
    );
    assert!(error.fixes.is_empty());
}

#[test]
fn a_supertrait_needs_its_own_impl() {
    let program = |impls: &str| {
        format!(
            "trait Printable {{ fn print(self); }}
            trait Pretty: Printable {{ fn pretty(self); }}
            type Doc {{}}
            impl Doc {{ fn print(self) {{}} fn pretty(self) {{}} }}
            {impls}
            fn use_it<T: Pretty>(t: T) {{ t.print(); }}
            fn main() {{ use_it(Doc {{}}); }}"
        )
    };
    accept(&program("impl Printable for Doc {} impl Pretty for Doc {}"));
    let error = refuse(&program(""), "E_TRAIT_BOUND");
    assert_eq!(error.fixes[0].edits.len(), 2, "{error:#?}");
    assert!(!check(&program("impl Pretty for Doc {}")).errors.is_empty());
}

#[test]
fn a_trait_without_methods_is_advised_but_not_written() {
    let error = refuse(
        "trait Audited {}
        type Doc {}
        fn use_it<T: Audited>(t: T) {}
        fn main() { use_it(Doc {}); }",
        "E_TRAIT_BOUND",
    );
    assert_eq!(error.suggestions, ["write `impl Audited for Doc {}`"]);
    assert!(error.fixes.is_empty());
}
