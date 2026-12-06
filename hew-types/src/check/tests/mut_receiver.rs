#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;
use crate::LangItem;

#[test]
fn var_self_methods_accept_mutable_field_places_and_reject_immutable_roots() {
    let declarations = r"trait Bump {
    fn bump(var self) -> i64;
}

type Counter {
    value: i64;
}

impl Bump for Counter {
    fn bump(var self) -> i64 {
        self.value += 1;
        self.value
    }
}

type Inner<T> {
    counter: T;
}

type Outer<T> {
    inner: Inner<T>;
}
";
    for (binding, mutable) in [("var", true), ("let", false)] {
        for (ty, value, receiver) in [
            (
                "Outer<Counter>",
                "Outer { inner: Inner { counter: Counter { value: 0 } } }",
                "owner.inner.counter",
            ),
            ("(Counter, i64)", "(Counter { value: 0 }, 7)", "owner.0"),
        ] {
            let output = check_source(&format!(
                "{declarations} fn main() -> i64 {{ {binding} owner: {ty} = {value}; {receiver}.bump() }}"
            ));
            if mutable {
                assert!(output.errors.is_empty(), "{receiver}: {:?}", output.errors);
                assert!(!output
                    .warnings
                    .iter()
                    .any(|warning| warning.message.contains("never reassigned")));
            } else {
                assert!(
                    output
                        .errors
                        .iter()
                        .any(|error| error.kind == TypeErrorKind::MutabilityError
                            && error.message.contains("`owner` is not declared with `var`")),
                    "{:?}",
                    output.errors
                );
            }
        }
        let output = check_source(&format!(
            "{declarations} fn bump<T: Bump>(source: Outer<T>) -> i64 {{ {binding} owner = source; owner.inner.counter.bump() }}"
        ));
        if mutable {
            assert!(output.errors.is_empty(), "{:?}", output.errors);
        } else {
            assert!(
                output
                    .errors
                    .iter()
                    .any(|error| error.kind == TypeErrorKind::MutabilityError
                        && error
                            .message
                            .contains("statically dispatched on type parameter")
                        && error.message.contains("`owner` is not declared with `var`")),
                "{:?}",
                output.errors
            );
        }
    }
    let output = check_source(&format!(
        "{declarations} fn main() -> i64 {{ Counter {{ value: 0 }}.bump() }}"
    ));
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::MutabilityError
                && error
                    .message
                    .contains("this expression is not declared with `var`")),
        "{:?}",
        output.errors
    );
}

// ---------------------------------------------------------------------------
// Q297 Stage 1 — receiver-mutability flag plumbing.
//
// These tests replace the descoped accept fixtures
// `iter_next_mut_receiver.hew` (S1-V2) and `iter_var_receiver_drop_once.hew`
// (S1-V5). Check the receiver flag through the dispatch table, where calls
// obtain the selected method declaration.

#[test]
fn q297_user_iterator_impl_records_mut_receiver_on_selected_declaration() {
    let output = check_source(
        r"type Counter {
    val: i32;
}

impl Iterator for Counter {
    type Item = i32;
    fn next(var self) -> Option<i32> {
        .Some(self.val)
    }
}
",
    );
    assert!(
        output.errors.is_empty(),
        "expected clean typecheck, got: {:?}",
        output.errors,
    );
    let receiver = Ty::named_head(output.visible_type_head("Counter").unwrap(), vec![]);
    let sig = output
        .dispatched_method_sig(&receiver, hew_parser::ast::Symbol::intern("next"))
        .expect("dispatch must select the Counter iterator method");
    assert!(sig.requires_mutable_receiver);
}

#[test]
fn q297_immut_self_method_records_no_mut_receiver_flag() {
    // Negative control: a plain `self` receiver must NOT carry the flag.
    let output = check_source(
        r"type Counter {
    val: i32;
}

impl Counter {
    fn peek(self) -> i32 {
        self.val
    }
}
",
    );
    assert!(
        output.errors.is_empty(),
        "expected clean typecheck, got: {:?}",
        output.errors,
    );
    let sig = output
        .sigs()
        .test_entry("Counter::peek")
        .expect("Counter::peek must be registered");
    assert!(
        !sig.requires_mutable_receiver,
        "plain `self` receiver must not set requires_mutable_receiver",
    );
}

#[test]
fn q297_trait_var_self_vs_impl_self_rejects_with_receiver_mutability_detail() {
    // Trait declares `var self`; impl uses plain `self`. Q004's
    // receiver-mutability axis (added in Stage 1) must reject this.
    let output = check_source(
        r"trait Bump {
    fn step(var self) -> i64;
}

type Box {
    n: i64;
}

impl Bump for Box {
    fn step(self) -> i64 {
        self.n
    }
}
",
    );
    let mismatch = output.errors.iter().find(|e| {
        matches!(
            &e.kind,
            TypeErrorKind::TraitImplSignatureMismatch { detail, .. }
                if *detail == "receiver mutability"
        )
    });
    assert!(
        mismatch.is_some(),
        "expected TraitImplSignatureMismatch(receiver mutability), got: {:?}",
        output.errors,
    );
}

#[test]
fn q297_let_bound_receiver_rejects_var_self_method_call() {
    // Caller-side gate: a `let`-bound (immutable) receiver cannot dispatch
    // through a method that requires `var self`. Use a trait-impl shape —
    // Stage 1 keeps the long-standing rejection of `var self` on inherent
    // impls; the relaxation only applies to trait impls where the trait
    // contract gives the mutation observable meaning.
    let output = check_source(
        r"trait Bump {
    fn step(var self) -> i64;
}

type Counter {
    val: i64;
}

impl Bump for Counter {
    fn step(var self) -> i64 {
        self.val = self.val + 1;
        self.val
    }
}

fn main() {
    let c = Counter { val: 0 };
    c.step();
}
",
    );
    let mutability = output.errors.iter().find(|e| {
        matches!(e.kind, TypeErrorKind::MutabilityError)
            && e.message.contains("requires a mutable binding receiver")
    });
    assert!(
        mutability.is_some(),
        "expected MutabilityError on let-bound receiver, got: {:?}",
        output.errors,
    );
}

#[test]
fn q297_var_bound_receiver_accepts_var_self_method_call() {
    // Positive control for the caller-side gate: a `var`-bound receiver
    // must dispatch cleanly through the same `var self` trait method.
    let output = check_source(
        r"trait Bump {
    fn step(var self) -> i64;
}

type Counter {
    val: i64;
}

impl Bump for Counter {
    fn step(var self) -> i64 {
        self.val = self.val + 1;
        self.val
    }
}

fn main() {
    var c = Counter { val: 0 };
    c.step();
}
",
    );
    assert!(
        output.errors.is_empty(),
        "var-bound receiver must accept var-self trait-method call, got: {:?}",
        output.errors,
    );
}

#[test]
fn concrete_specialised_builtin_var_self_preserves_vec_dispatch_authority() {
    // A receiver binding reconstructed from `current_self_type` must retain
    // the builtin discriminator on parameterised builtins. Without
    // `BuiltinType::Vec`, `self[0] = 99` type-checks as a generic Index
    // operation but publishes no resolved `Vec::set` call for HIR/MIR.
    let output = check_source(
        r"
        trait Bump {
            fn bump(var self);
        }

        impl Bump for Vec<i64> {
            fn bump(var self) {
                self[0] = 99;
            }
        }
        ",
    );
    assert!(
        output.errors.is_empty(),
        "expected clean typecheck, got: {:?}",
        output.errors,
    );
    assert!(
        output
            .resolved_calls
            .values()
            .any(|call| call.method_target.family == MethodTargetFamily::Vec(VecMethod::Set)),
        "Vec index assignment inside the specialised var-self impl must publish \
         a checker-authoritative Vec::set call; got: {:?}",
        output.resolved_calls,
    );
}

#[test]
fn user_generic_builtin_shadow_var_self_preserves_source_identity() {
    let output = check_source_allowing_prelude_redeclaration(
        r"type Option<T> {
    value: T;
}

trait Bump {
    fn bump(var self);
}

impl Bump for Option<i64> {
    fn bump(var self) {
        self.value = 99;
    }
}
",
    );
    assert!(
        output.errors.is_empty(),
        "expected clean typecheck, got: {:?}",
        output.errors,
    );
    let option_types: Vec<&Ty> = root_values(&output.expr_types)
        .filter(|ty| matches!(ty, Ty::Named { head: name_head, .. } if name_head.spelling() == "Option"))
        .collect();
    assert!(
        !option_types.is_empty()
            && option_types.iter().all(|ty| {
                !matches!(
                    *ty,
                    Ty::Named {
                        head: crate::TypeHead::Builtin(BuiltinType::Option),
                        ..
                    }
                )
            }),
        "a source-defined Option<T> must never be tagged as builtin Option in \
         the impl body; got: {:?}",
        output.expr_types,
    );
}

#[test]
fn w3042_static_trait_dispatch_let_bound_receiver_rejects_var_self_method() {
    // W3.042 S2-S4: receiver-mutability gate on the generic-bound
    // StaticTraitDispatch sub-arm. A `let`-bound generic-typed receiver
    // dispatched through a trait method that declares `var self` must
    // emit a MutabilityError that names the dispatch kind so the
    // diagnostic is distinguishable from the (Ty::Named, _) variant.
    let output = check_source(
        r"trait Bump {
    fn step(var self) -> i64;
}

type Counter {
    val: i64;
}

impl Bump for Counter {
    fn step(var self) -> i64 {
        self.val = self.val + 1;
        self.val
    }
}

fn pump<I: Bump>(it: I) -> i64 {
    it.step()
}

fn main() {
    var c = Counter { val: 0 };
    pump(c);
}
",
    );
    let mutability = output.errors.iter().find(|e| {
        matches!(e.kind, TypeErrorKind::MutabilityError)
            && e.message
                .contains("statically dispatched on type parameter")
            && e.message.contains("requires a mutable binding receiver")
    });
    assert!(
        mutability.is_some(),
        "expected StaticTraitDispatch MutabilityError on let-bound generic receiver, got: {:?}",
        output.errors,
    );
}

#[test]
fn w3042_static_trait_dispatch_var_bound_receiver_accepts_var_self_method() {
    // Positive control: a `var`-bound generic-typed receiver dispatched
    // through the same `var self` trait method must type-check clean.
    let output = check_source(
        r"trait Bump {
    fn step(var self) -> i64;
}

type Counter {
    val: i64;
}

impl Bump for Counter {
    fn step(var self) -> i64 {
        self.val = self.val + 1;
        self.val
    }
}

fn pump<I: Bump>(var it: I) -> i64 {
    it.step()
}

fn main() {
    var c = Counter { val: 0 };
    pump(c);
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .all(|e| !matches!(e.kind, TypeErrorKind::MutabilityError)),
        "var-bound generic receiver must accept var-self trait-method call, got: {:?}",
        output.errors,
    );
}

#[test]
fn w3042_dyn_trait_let_bound_receiver_rejects_var_self_method() {
    // W3.042 S2-S4: receiver-mutability gate on the Ty::TraitObject /
    // DynMethodCall arm. A `let`-bound `Box<dyn Trait>` receiver
    // dispatched through a trait method that declares `var self` must
    // emit a MutabilityError that names `dyn <Trait>` so the diagnostic
    // is distinguishable from the (Ty::Named, _) and StaticTraitDispatch
    // variants.
    let output = check_source(
        r"trait Bump {
    fn step(var self) -> i64;
}

type Counter {
    val: i64;
}

impl Bump for Counter {
    fn step(var self) -> i64 {
        self.val = self.val + 1;
        self.val
    }
}

fn invoke(b: dyn Bump) -> i64 {
    b.step()
}

fn main() {
    invoke(Counter { val: 0 });
}
",
    );
    let mutability = output.errors.iter().find(|e| {
        matches!(e.kind, TypeErrorKind::MutabilityError)
            && e.message.contains("dyn Bump")
            && e.message.contains("requires a mutable binding receiver")
    });
    assert!(
        mutability.is_some(),
        "expected DynMethodCall MutabilityError on let-bound dyn receiver, got: {:?}",
        output.errors,
    );
}

#[test]
fn q297_stdlib_iterator_next_and_vec_iter_carry_mut_receiver_flag() {
    let output = check_source("");
    let receiver = Ty::named_head(crate::KnownDecl::VecIter.head(), vec![Ty::I32]);
    let next_sig = output
        .dispatched_method_sig(&receiver, hew_parser::ast::Symbol::intern("next"))
        .expect("dispatch must select the VecIter iterator method");
    assert!(next_sig.requires_mutable_receiver);
}

#[test]
fn builtin_iterator_lang_item_publishes_exact_next_identity() {
    let output = check_source("");
    let binding = output
        .lang_items
        .get(LangItem::IteratorNext.key())
        .expect("the prelude Iterator::next must publish its lang-item identity");
    assert_eq!(binding.trait_name, "Iterator");
    assert_eq!(binding.method_name.as_deref(), Some("next"));
    assert_eq!(
        output.defs.path(binding.trait_id.unwrap()),
        "std.builtins.Iterator"
    );
    assert_eq!(
        binding.method_id.map(|id| output.defs.path(id)),
        Some("std.builtins.Iterator::next")
    );
}
