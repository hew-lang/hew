use super::{check_source, root_values, TypeErrorKind};

#[test]
fn inherited_associated_bound_preserves_trait_arguments_and_item_equality() {
    let output = check_source(
        r#"
        trait Cursor<Tag> {
            type Item;
            fn next(var self, tag: Tag) -> Option<Self.Item>;
        }
        trait Collection<Tag> {
            type Item;
            type Cursor: Cursor<Tag, Item = Self.Item>;
            fn cursor(self) -> Self.Cursor;
        }
        fn quantity<C>(input: C) -> i64
        where C: Collection<string, Item = (string, i64)> {
            var cursor = input.cursor();
            match cursor.next("inventory") {
                .Some(item) => { let (name, quantity) = item; quantity }
                .None => 0,
            }
        }
        "#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn associated_bound_rejects_a_cursor_with_different_item_equality() {
    let output = check_source(
        r"
        trait Cursor {
            type Item;
            fn next(var self) -> Option<Self.Item>;
        }
        trait Collection {
            type Item;
            type Cursor: Cursor<Item = Self.Item>;
            fn cursor(self) -> Self.Cursor;
        }
        type TextCursor {}
        impl Cursor for TextCursor {
            type Item = string;
            fn next(var self) -> Option<string> { .None }
        }
        type Numbers {}
        impl Collection for Numbers {
            type Item = i64;
            type Cursor = TextCursor;
            fn cursor(self) -> TextCursor { TextCursor {} }
        }
        ",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::BoundsNotSatisfied),
        "{:?}",
        output.errors
    );
}

#[test]
fn inherited_associated_bound_rejects_a_different_trait_argument() {
    let output = check_source(
        r"
        trait Cursor<Tag> {
            fn next(var self, tag: Tag) -> i64;
        }
        trait Collection<Tag> {
            type Cursor: Cursor<Tag>;
            fn cursor(self) -> Self.Cursor;
        }
        fn quantity<C>(input: C) -> i64 where C: Collection<string> {
            var cursor = input.cursor();
            cursor.next(3)
        }
        ",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| matches!(error.kind, TypeErrorKind::Mismatch { .. })),
        "{:?}",
        output.errors
    );
}

#[test]
fn self_referential_associated_equality_remains_a_finite_template() {
    let output = check_source(
        r"
        fn advance<I>(input: I) where I: Iterator<Item = I.Item> {
            var cursor = input;
            cursor.next();
        }
        ",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn inherited_item_equality_normalizes_before_any_cursor_method_call() {
    let output = check_source(
        r"
        fn same_item<I>(value: I.Item) -> <I.IntoIter as Iterator>.Item
        where I: IntoIterator { value }
    ",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn associated_equality_does_not_weaken_callable_capabilities() {
    let output = check_source(
        r"
        trait CallableSource { type Item; }
        type AffineSource {}
        impl CallableSource for AffineSource {
            type Item = fn() -> i64;
        }
        fn requires_clone<I>(input: I)
        where I: CallableSource<Item = fn[clone]() -> i64> {}
        fn main() { requires_clone(AffineSource {}); }
    ",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::BoundsNotSatisfied),
        "{:?}",
        output.errors
    );
}

#[test]
fn conditional_impl_proofs_require_finite_evidence() {
    for (next, accepted) in [("Vec<Leaf>", true), ("Vec<LinkNode>", false)] {
        let source = format!(
            r"
            trait Link {{ type Next; }}
            trait Ready {{ fn ready(self) -> i64; }}
            type Terminal {{}}
            impl Ready for Terminal {{ fn ready(self) -> i64 {{ 1 }} }}
            type Leaf {{}}
            impl Link for Leaf {{ type Next = Terminal; }}
            type LinkNode {{}}
            impl Link for LinkNode {{ type Next = {next}; }}
            impl<T: Link> Ready for Vec<T> where T.Next: Ready {{
                fn ready(self) -> i64 {{ 1 }}
            }}
            fn demand<R: Ready>(rows: R) {{}}
            fn main() {{ let rows: Vec<LinkNode> = []; demand(rows); }}
            "
        );
        let output = check_source(&source);
        if accepted {
            assert!(output.errors.is_empty(), "{:?}", output.errors);
        } else {
            assert!(
                output
                    .errors
                    .iter()
                    .any(|error| error.kind == TypeErrorKind::BoundsNotSatisfied),
                "{:?}",
                output.errors
            );
        }
    }
}

#[test]
fn own_methods_keep_their_receivers_conditions() {
    for (item, accepted) in [("string", true), ("i64", false)] {
        let source = format!(
            r"
            trait Cursor {{ type Item; }}
            trait Label {{ fn label(self) -> i64; }}
            type Current {{}}
            impl Cursor for Current {{ type Item = {item}; }}
            type Inventory<T> {{ cursor: T; }}
            impl<T: Cursor<Item = string>> Inventory<T> {{
                fn label(self) -> i64 {{ 1 }}
            }}
            impl<T: Cursor<Item = string>> Label for Inventory<T> {{}}
            fn demand<R: Label>(rows: R) {{}}
            fn main() {{ demand(Inventory {{ cursor: Current {{}} }}); }}
            "
        );
        let output = check_source(&source);
        if accepted {
            assert!(output.errors.is_empty(), "{:?}", output.errors);
        } else {
            assert!(
                output
                    .errors
                    .iter()
                    .any(|error| error.kind == TypeErrorKind::BoundsNotSatisfied),
                "{:?}",
                output.errors
            );
        }
    }
}

#[test]
fn conditional_own_method_requires_finite_evidence() {
    let output = check_source(
        r"
        trait Link { type Next; }
        trait Ready { fn ready(self) -> i64; }
        type LinkNode {}
        impl Link for LinkNode { type Next = Inventory<LinkNode>; }
        type Inventory<T> { cursor: T; }
        impl<T: Link> Inventory<T> where T.Next: Ready {
            fn ready(self) -> i64 { 1 }
        }
        impl<T: Link> Ready for Inventory<T> where T.Next: Ready {}
        fn demand<R: Ready>(rows: R) {}
        fn main() { demand(Inventory { cursor: LinkNode {} }); }
        ",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::BoundsNotSatisfied),
        "{:?}",
        output.errors
    );
}

#[test]
fn strictly_growing_trait_obligations_report_a_finite_limit() {
    let output = check_source(
        r"
        trait Link { type Next; }
        trait Ready { fn ready(self) -> i64; }
        impl<U> Link for Vec<U> { type Next = Vec<Vec<Vec<U>>>; }
        impl<T: Link> Ready for Vec<T> where T.Next: Ready {
            fn ready(self) -> i64 { 1 }
        }
        fn demand<R: Ready>(rows: R) {}
        fn main() { let rows: Vec<Vec<i64>> = []; demand(rows); }
        ",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::SpecializationLimit
                && error.message.contains("nested trait proofs")),
        "{:?}",
        output.errors
    );
}

#[test]
fn unsupported_where_subjects_are_diagnosed_at_checker_boundary() {
    for subject in ["Inventory<T>", "i64", "(T, i64)", "Missing"] {
        let source = format!(
            r"
            trait Label {{ fn label(self) -> i64; }}
            type Inventory<T> {{ value: T; }}
            impl<T> Inventory<T> where {subject}: Label {{
                fn first(self) -> Inventory<T> {{ self }}
            }}
            "
        );
        let output = check_source(&source);
        if subject == "Missing" {
            assert!(
                output
                    .errors
                    .iter()
                    .any(|error| error.kind == TypeErrorKind::UndefinedType),
                "{:?}",
                output.errors
            );
            assert!(
                !output
                    .errors
                    .iter()
                    .any(|error| error.kind == TypeErrorKind::WhereSubject),
                "{:?}",
                output.errors
            );
        } else {
            assert!(
                output
                    .errors
                    .iter()
                    .any(|error| error.kind == TypeErrorKind::WhereSubject
                        && error.message.contains(subject)),
                "{:?}",
                output.errors
            );
        }
    }
}

#[test]
fn alias_display_impl_keeps_its_authored_receiver_identity() {
    let output = check_source(
        r#"type Measurements<T> { value: T; }
type Readings<T> = Measurements<T>;
impl<T> Display for Readings<T> {
    fn fmt(self) -> string { "readings" }
}
fn main() {
    let readings: Readings<i64> = Measurements { value: 7 };
    let measurements = Measurements { value: 8 };
    println(f"{readings:?}");
    println(f"{measurements:?}");
}
"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert_eq!(
        root_values(&output.interpolation_display_types).count(),
        1,
        "only the alias has an authored Display implementation: {:?}",
        output.interpolation_display_types
    );
    assert_eq!(
        root_values(&output.interpolation_display_types)
            .next()
            .unwrap()
            .user_facing()
            .to_string(),
        "Readings<i64>"
    );
}

#[test]
fn alias_without_an_impl_inherits_its_targets_display_impl() {
    let output = check_source(
        r#"type Measurements<T> { value: T; }
type Readings<T> = Measurements<T>;
impl<T> Display for Measurements<T> {
    fn fmt(self) -> string { "measurements" }
}
fn main() {
    let readings: Readings<i64> = Measurements { value: 7 };
    println(f"{readings:?}");
}
"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert_eq!(root_values(&output.interpolation_display_types).count(), 1);
}

#[test]
fn alias_display_impl_requires_its_full_condition() {
    for (item, selected) in [("ReadyItem", true), ("PlainItem", false)] {
        let source = format!(
            r#"
trait Ready {{ fn ready(self) -> i64; }}
type ReadyItem {{}}
impl Ready for ReadyItem {{ fn ready(self) -> i64 {{ 42 }} }}
type PlainItem {{}}
type Measurements<T> {{ value: T; }}
type Readings<T> = Measurements<T>;
impl<T: Ready> Display for Readings<T> {{
    fn fmt(self) -> string {{ "readings" }}
}}
fn main() {{
    let readings: Readings<{item}> = Measurements {{ value: {item} {{}} }};
    println(f"{{readings:?}}");
}}
"#
        );
        let output = check_source(&source);
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        assert_eq!(
            root_values(&output.interpolation_display_types)
                .next()
                .is_some(),
            selected,
            "conditional alias Display selection for {item}: {:?}",
            output.interpolation_display_types
        );
    }
}

#[test]
fn alias_impl_conditions_preserve_alias_owned_obligations() {
    for (item, selected) in [("ReadyAlias", true), ("PlainItem", false)] {
        let source = format!(
            r#"
trait Ready {{ fn ready(self) -> i64; }}
type PlainItem {{}}
type ReadyAlias = PlainItem;
impl Ready for ReadyAlias {{ fn ready(self) -> i64 {{ 42 }} }}
type Measurements<T> {{ value: T; }}
type Readings<T> = Measurements<T>;
impl<T: Ready> Display for Readings<T> {{
    fn fmt(self) -> string {{ "readings" }}
}}
fn main() {{
    let readings: Readings<{item}> = Measurements {{ value: PlainItem {{}} }};
    println(f"{{readings:?}}");
}}
"#
        );
        let output = check_source(&source);
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        assert_eq!(
            root_values(&output.interpolation_display_types)
                .next()
                .is_some(),
            selected,
            "alias-owned obligation for {item}: {:?}",
            output.interpolation_display_types
        );
    }
}

#[test]
fn alias_impl_conditions_keep_aliases_beside_concrete_receiver_patterns() {
    for (pattern, count) in [("i64", "IntAlias"), ("IntAlias", "SecondIntAlias")] {
        for (item, selected) in [("ReadyAlias", true), ("PlainItem", false)] {
            let source = format!(
                r#"
trait Ready {{ fn ready(self) -> i64; }}
type PlainItem {{}}
type ReadyAlias = PlainItem;
impl Ready for ReadyAlias {{ fn ready(self) -> i64 {{ 42 }} }}
type IntAlias = i64;
type SecondIntAlias = IntAlias;
type Measurements<T, U> {{ value: T; count: U; }}
type Readings<T, U> = Measurements<T, U>;
impl<T: Ready> Display for Readings<T, {pattern}> {{
    fn fmt(self) -> string {{ "readings" }}
}}
fn main() {{
    let readings: Readings<{item}, {count}> = Measurements {{ value: PlainItem {{}}, count: 2 }};
    println(f"{{readings:?}}");
}}
"#
            );
            let output = check_source(&source);
            assert!(output.errors.is_empty(), "{:?}", output.errors);
            assert_eq!(
                root_values(&output.interpolation_display_types)
                    .next()
                    .is_some(),
                selected,
                "mixed receiver alias obligation for {item}, {pattern}/{count}: {:?}",
                output.interpolation_display_types
            );
        }
    }
}
