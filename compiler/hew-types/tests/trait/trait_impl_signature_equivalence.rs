//! Pin the local-authority property that an `impl Trait for X` block's method
//! signatures must structurally match the trait's declared method signatures
//! after substituting `Self` for `X`, projecting `Self::Assoc` through the
//! impl's `type Assoc = ...` alias, and renaming method-level type params
//! positionally.
//!
//! Without this check, a wrong impl signature surfaces one stage downstream
//! as a confusing "type does not satisfy trait" at a call site (typically a
//! `for x in ...` desugar) instead of locally where the user wrote the
//! divergent signature. These tests lock the reverse: the diagnostic fires at
//! the impl method's span, citing the divergence kind (arity / parameter /
//! return-type / receiver shape).

#![allow(
    clippy::missing_panics_doc,
    reason = "integration-test panics on assertion failure are intentional"
)]

use crate::common;

use common::{typecheck_embedded_builtins_isolated, typecheck_isolated};
use hew_types::error::TypeErrorKind;

/// Trait prelude shared by the negative tests. Mirrors `std/builtins.hew`'s
/// `Iterator` shape so the lockedness is anchored to the real surface.
const ITER_TRAIT_PRELUDE: &str = r"
pub trait Iterator {
    type Item;

    fn next(self) -> Option<Self.Item>;
}
";

fn has_trait_impl_sig_mismatch(output: &hew_types::TypeCheckOutput, detail: &str) -> bool {
    output
        .errors
        .iter()
        .any(|e| matches!(&e.kind, TypeErrorKind::TraitImplSignatureMismatch { detail: d, .. } if *d == detail))
}

#[test]
fn impl_with_correct_signature_typechecks_clean() {
    let src = format!(
        "{ITER_TRAIT_PRELUDE}

pub type Counter {{
    n: i64;
    limit: i64;
}}

impl Iterator for Counter {{
    type Item = i64;
    fn next(self) -> Option<i64> {{
        if self.n >= self.limit {{ .None }} else {{ .Some(self.n) }}
    }}
}}
"
    );
    let output = typecheck_embedded_builtins_isolated(&src);
    assert!(
        output.errors.is_empty(),
        "correct signature must not emit TraitImplSignatureMismatch; got: {:#?}",
        output.errors
    );
}

#[test]
fn impl_projects_direct_dotted_associated_return_type() {
    let src = r"pub trait Source {
    type Item;
    fn item(self) -> Self.Item;
}

pub type Counter {
    n: i64;
}

impl Source for Counter {
    type Item = i64;
    fn item(self) -> i64 {
        self.n
    }
}
";
    let output = typecheck_isolated(src);
    assert!(
        output.errors.is_empty(),
        "direct `Self.Item` must project through the impl binding; got: {:#?}",
        output.errors
    );
}

#[test]
fn primitive_impl_targets_project_dotted_associated_types() {
    let src = r"
pub trait Container {
    type Item;
    fn item(self) -> Self.Item;
}

impl Container for i64 {
    type Item = i64;
    fn item(self) -> i64 { self }
}

impl Container for bool {
    type Item = bool;
    fn item(self) -> bool { self }
}

impl Container for string {
    type Item = string;
    fn item(self) -> string { self }
}
";
    let output = typecheck_isolated(src);
    assert!(
        output.errors.is_empty(),
        "flat primitive impl targets must project through their constructor binding; got: {:#?}",
        output.errors
    );
}

#[test]
fn impl_projects_associated_type_inside_tuple() {
    let src = r"pub trait Pairing {
    type Item;
    fn pair(self) -> (Self.Item, bool);
}

pub type Counter {
    n: i64;
}

impl Pairing for Counter {
    type Item = i64;
    fn pair(self) -> (i64, bool) {
        (self.n, true)
    }
}
";
    let output = typecheck_isolated(src);
    assert!(
        output.errors.is_empty(),
        "tuple children must retain associated-type projection; got: {:#?}",
        output.errors
    );
}

#[test]
fn generic_applied_impl_projects_deeper_generic_composition() {
    let src = r"pub trait Container {
    type Item;
    fn items(self) -> Vec<Option<Self.Item>>;
}

pub type Boxed<T> {
    value: T;
}

impl<T> Container for Boxed<T> {
    type Item = T;
    fn items(self) -> Vec<Option<T>> {
        [.Some(self.value)]
    }
}
";
    let output = typecheck_isolated(src);
    assert!(
        output.errors.is_empty(),
        "a generic-applied impl target must project through Vec<Option<Self.Item>>; got: {:#?}",
        output.errors
    );
}

#[test]
fn nested_generic_associated_type_mismatch_is_rejected() {
    let src = r"pub trait Container {
    type Item;
    fn item(self) -> Option<Self.Item>;
}

pub type Counter {
    n: i64;
}

impl Container for Counter {
    type Item = i64;
    fn item(self) -> Option<string> {
        .None
    }
}
";
    let output = typecheck_isolated(src);
    assert!(
        has_trait_impl_sig_mismatch(&output, "return type"),
        "Option<string> must not match required Option<Self.Item> when Item = i64; got: {:#?}",
        output.errors
    );
}

#[test]
fn impl_projects_dotted_generic_binding_in_associated_parameter() {
    let src = r"
pub trait Message {
    type Body;
}

pub trait Sender {
    type Body;
    fn send(self, body: Self.Body);
}

pub type LocalSender<T> {}

impl<T: Message> Sender for LocalSender<T> {
    type Body = T.Body;
    fn send(self, body: Self.Body) {}
}
";
    let output = typecheck_isolated(src);
    assert!(
        output.errors.is_empty(),
        "dotted generic and Self projections must share canonical carriers; got: {:#?}",
        output.errors
    );
}

#[test]
fn impl_with_wrong_return_type_rejected_at_impl_site() {
    let src = format!(
        "{ITER_TRAIT_PRELUDE}

pub type Counter {{
    n: i64;
    limit: i64;
}}

impl Iterator for Counter {{
    type Item = i64;
    fn next(self) -> i64 {{
        self.n
    }}
}}
"
    );
    let output = typecheck_embedded_builtins_isolated(&src);
    assert!(
        has_trait_impl_sig_mismatch(&output, "return type"),
        "wrong return type must surface TraitImplSignatureMismatch with `return type` detail; \
         got: {:#?}",
        output.errors
    );
    let cited = output.errors.iter().any(|e| {
        e.message.contains("Counter.next")
            && e.message.contains("Iterator")
            && e.message.contains("i64")
    });
    assert!(
        cited,
        "diagnostic must name the offending impl method and trait; got: {:#?}",
        output.errors
    );
}

#[test]
fn impl_with_wrong_receiver_rejected_at_impl_site() {
    // Receiver type is wrong — `(it: i64)` instead of an impl-target-shaped
    // receiver. The first param is not a receiver (`Param::is_receiver`) so the impl post-skip
    // arity is 1, vs trait post-skip arity 0, surfacing as an arity mismatch.
    let src = format!(
        "{ITER_TRAIT_PRELUDE}

pub type Counter {{
    n: i64;
    limit: i64;
}}

impl Iterator for Counter {{
    type Item = i64;
    fn next(it: i64) -> Option<i64> {{
        .None
    }}
}}
"
    );
    let output = typecheck_embedded_builtins_isolated(&src);
    assert!(
        has_trait_impl_sig_mismatch(&output, "arity"),
        "wrong receiver shape must surface TraitImplSignatureMismatch with `arity` detail; \
         got: {:#?}",
        output.errors
    );
}

#[test]
fn impl_with_extra_parameter_rejected_at_impl_site() {
    let src = format!(
        "{ITER_TRAIT_PRELUDE}

pub type Counter {{
    n: i64;
    limit: i64;
}}

impl Iterator for Counter {{
    type Item = i64;
    fn next(self, extra: i64) -> Option<i64> {{
        .None
    }}
}}
"
    );
    let output = typecheck_embedded_builtins_isolated(&src);
    assert!(
        has_trait_impl_sig_mismatch(&output, "arity"),
        "extra parameter must surface TraitImplSignatureMismatch with `arity` detail; \
         got: {:#?}",
        output.errors
    );
}

#[test]
fn impl_with_wrong_parameter_type_rejected_at_impl_site() {
    // A non-self-receiver trait method whose impl supplies a wrong parameter
    // type at a non-receiver position. Uses a two-parameter trait so it has an
    // additional argument beyond the receiver.
    let src = r"pub trait Lookup {
    type Output;
    fn at(self, key: i32) -> Self.Output;
}

pub type Bag {
    val: i64;
}

impl Lookup for Bag {
    type Output = i64;
    fn at(self, key: string) -> i64 {
        0
    }
}
";
    let output = typecheck_isolated(src);
    assert!(
        has_trait_impl_sig_mismatch(&output, "parameter"),
        "wrong parameter type must surface TraitImplSignatureMismatch with `parameter` detail; \
         got: {:#?}",
        output.errors
    );
}

#[test]
fn impl_with_renamed_method_type_param_is_accepted() {
    // Trait declares a method with type param `T`. Impl declares the same
    // method with a different type-param spelling `U`. After positional
    // renaming the signatures match — must not be rejected.
    //
    // NB: v0.5 does not yet expose user-defined generic trait methods in a
    // shape that exercises this on its own (Iterator's only method is
    // monomorphic). This test pins the legitimacy of method-level type-param
    // renaming on a synthetic trait so the renaming policy is locked
    // independent of trait-method-generic surface evolution.
    let src = r"pub trait Lift {
    fn lift<T>(self, x: T) -> T;
}

pub type Box {
    inner: i64;
}

impl Lift for Box {
    fn lift<U>(self, x: U) -> U {
        x
    }
}
";
    let output = typecheck_isolated(src);
    let sig_mismatch_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| matches!(e.kind, TypeErrorKind::TraitImplSignatureMismatch { .. }))
        .collect();
    assert!(
        sig_mismatch_errors.is_empty(),
        "renamed method-level type param must be accepted; got mismatch errors: {sig_mismatch_errors:#?}",
    );
}

#[test]
fn inherited_impl_signatures_use_applied_supertrait_arguments() {
    let source =
        include_str!("../../../../tests/core-acceptance/cases/inherited-trait-signatures.hew");
    let output = typecheck_isolated(source);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn inherited_impl_signature_rejects_primary_trait_argument_order() {
    for (signature, detail) in [
        (
            "fn echo(self, marker: string, consume value: i64) -> i64 { value }",
            "parameter",
        ),
        (
            "fn echo(self, marker: i64, consume value: string) -> i64 { 0 }",
            "return type",
        ),
    ] {
        let source = format!(
            "trait Echo<A, B> {{ fn echo(self, marker: A, consume value: B) -> B; }}
             trait Flip<X, Y>: Echo<Y, X> {{}}
             type Fixed {{}}
             impl Echo<i64, string> for Fixed {{
                 fn echo(self, marker: i64, consume value: string) -> string {{ value }}
             }}
             impl Flip<string, i64> for Fixed {{ {signature} }}"
        );
        let output = typecheck_isolated(&source);
        assert!(
            has_trait_impl_sig_mismatch(&output, detail),
            "{detail}: {:#?}",
            output.errors
        );
    }
}

#[test]
fn inherited_impl_signature_keeps_missing_supertrait_diagnostic_independent() {
    let output = typecheck_isolated(
        "trait Echo<A, B> { fn echo(self, marker: A, consume value: B) -> B; }
         trait Flip<X, Y>: Echo<Y, X> {}
         type Fixed {}
         impl Flip<string, i64> for Fixed {
             fn echo(self, marker: i64, consume value: string) -> string { value }
         }",
    );
    assert!(
        output.errors.iter().any(|error| {
            error.kind == TypeErrorKind::BoundsNotSatisfied
                && error.message.contains("supertrait `Echo`")
        }),
        "{:#?}",
        output.errors
    );
    assert!(
        output
            .errors
            .iter()
            .all(|error| !matches!(error.kind, TypeErrorKind::TraitImplSignatureMismatch { .. })),
        "{:#?}",
        output.errors
    );
}

#[test]
fn inherited_impl_signature_checks_every_applied_ancestor() {
    let declarations = "trait Value<T> { fn value(self) -> T; }
        trait Numbers: Value<i64> {}
        trait Words: Value<string> {}
        trait Both: Numbers + Words {}
        type Fixed {}
        impl Value<i64> for Fixed { fn value(self) -> i64 { 7 } }
        impl Value<string> for Fixed { fn value(self) -> string { \"seven\" } }
        impl Numbers for Fixed {}
        impl Words for Fixed {}";
    let control = typecheck_isolated(&format!("{declarations} impl Both for Fixed {{}}"));
    assert!(control.errors.is_empty(), "{:#?}", control.errors);
    for method in [
        "fn value(self) -> i64 { 7 }",
        "fn value(self) -> string { \"seven\" }",
    ] {
        let output = typecheck_isolated(&format!(
            "{declarations} impl Both for Fixed {{ {method} }}"
        ));
        assert!(
            has_trait_impl_sig_mismatch(&output, "return type"),
            "{:#?}",
            output.errors
        );
    }
}

#[test]
fn index_shorthand_infers_get_and_at_signature_arguments() {
    let output = typecheck_embedded_builtins_isolated(
        "type Grid { value: i64; }
         impl Index for Grid {
             type Output = i64;
             fn get(self, index: i64) -> Option<i64> { .Some(self.value + index) }
             fn at(self, index: i64) -> i64 { self.value + index }
         }",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn builtin_clone_requires_one_borrowed_receiver_and_a_matching_result() {
    for method in [
        "fn clone(consume self) -> Count { Count { n: self.n } }",
        "fn clone(var self) -> Count { Count { n: self.n } }",
        "fn clone(self) -> i64 { self.n }",
        "fn clone(self, extra: i64) -> Count { Count { n: extra } }",
    ] {
        let output = common::typecheck(&format!(
            "type Count {{ n: i64; }} impl Clone for Count {{ {method} }} fn main() {{}}"
        ));
        assert!(
            output.errors.iter().any(|error| matches!(
                &error.kind,
                TypeErrorKind::TraitImplSignatureMismatch { trait_name, method_name, .. }
                    if trait_name == "Clone" && method_name == "clone"
            )),
            "{method}: {:?}",
            output.errors
        );
    }
}
