//! Checker-side coverage for the `T → dyn Trait` coercion side-table.
//!
//! At every accepted coercion site the checker records a
//! [`hew_types::DynCoercion`] entry in
//! [`hew_types::TypeCheckOutput::dyn_trait_coercions`] naming the trait, the
//! resolved concrete `Self` type, and the per-method impl resolution that the
//! downstream LLVM vtable emitter will consume.  Object safety is enforced
//! here at the coercion site:
//!
//! * Generic methods on the trait → `TraitNotObjectSafe { reason: "generic method", .. }`.
//! * `Self`-returning methods on the trait → `TraitNotObjectSafe { reason: "Self-returning method", .. }`.
//!
//! These tests pin both the positive metadata shape and the negative
//! object-safety rejections.  They run against an isolated checker so the
//! stdlib `Display` blanket impls (`std/builtins.hew`) do not interact.

use crate::common;

use common::{typecheck, typecheck_isolated};
use hew_types::error::TypeErrorKind;
use hew_types::DynCoercion;
use hew_types::Ty;

/// `i64 → dyn Display` records a `DynCoercion` whose `concrete_type` is the
/// canonical integer kind and whose target's layout has the one `fmt` slot.
#[test]
fn int_to_dyn_display_records_coercion_entry() {
    let output = typecheck(
        r"
        fn use_display(value: dyn Display) {}

        fn main() {
            use_display(42);
        }
        ",
    );
    assert!(
        output.errors.is_empty(),
        "expected clean check, got: {:#?}",
        output.errors
    );
    assert_eq!(
        output.dyn_trait_coercions.len(),
        1,
        "expected exactly one dyn-trait coercion entry, got: {:#?}",
        output.dyn_trait_coercions
    );
    let entry = output
        .dyn_trait_coercions
        .values()
        .next()
        .expect("entry exists");
    assert_eq!(entry.concrete_type, Ty::I64);
    let layout = &output.trait_object_layouts[&entry.target];
    assert_eq!(
        layout
            .slots
            .iter()
            .map(|slot| output.defs.name(slot.method).to_string())
            .collect::<Vec<_>>(),
        ["fmt"]
    );
}

/// Two distinct concrete types coerced to `dyn Display` produce two
/// independent side-table entries over one target layout.
#[test]
fn two_concrete_types_to_dyn_display_produce_distinct_entries() {
    let output = typecheck(
        r"
        fn use_display(value: dyn Display) {}

        fn main() {
            use_display(42);
            use_display(true);
        }
        ",
    );
    assert!(
        output.errors.is_empty(),
        "expected clean check, got: {:#?}",
        output.errors
    );
    assert_eq!(
        output.dyn_trait_coercions.len(),
        2,
        "expected exactly two coercion entries, got: {:#?}",
        output.dyn_trait_coercions
    );

    let mut by_concrete: Vec<&DynCoercion> = output.dyn_trait_coercions.values().collect();
    by_concrete
        .sort_by(|a, b| format!("{:?}", a.concrete_type).cmp(&format!("{:?}", b.concrete_type)));

    let bool_entry = by_concrete
        .iter()
        .find(|e| e.concrete_type == Ty::Bool)
        .expect("bool entry");
    let int_entry = by_concrete
        .iter()
        .find(|e| e.concrete_type == Ty::I64)
        .expect("i64 entry");

    assert_eq!(bool_entry.target, int_entry.target);
}

/// A trait with a generic method, used in `dyn` position, is rejected with
/// `TraitNotObjectSafe` and produces no side-table entry.  The diagnostic
/// names the offending method.
#[test]
fn generic_method_breaks_object_safety_in_dyn_position() {
    let output = typecheck_isolated(
        r#"trait WithGenericMethod {
    fn foo<U>(self, u: U) -> i64;
}

type Widget {
    name: string;
}

impl WithGenericMethod for Widget {
    fn foo<U>(self, u: U) -> i64 {
        0
    }
}

fn use_dyn(value: dyn WithGenericMethod) {}

fn main() {
    let w = Widget { name: "x" };
    use_dyn(w);
}
"#,
    );
    let rejects: Vec<_> = output
        .errors
        .iter()
        .filter(|e| {
            matches!(
                &e.kind,
                TypeErrorKind::TraitNotObjectSafe {
                    reason: "generic method",
                    method_name,
                    ..
                } if method_name == "foo"
            )
        })
        .collect();
    assert!(
        !rejects.is_empty(),
        "expected TraitNotObjectSafe(generic method, foo); got: {:#?}",
        output.errors
    );
    assert!(
        output.dyn_trait_coercions.is_empty(),
        "no side-table entry should be recorded for an unsafe trait, got: {:#?}",
        output.dyn_trait_coercions
    );
}

/// A trait with a `Self`-returning method, used in `dyn` position, is
/// rejected with `TraitNotObjectSafe`.  The diagnostic names the offending
/// method and the reason field is `"Self-returning method"`.
#[test]
fn self_return_breaks_object_safety_in_dyn_position() {
    let output = typecheck_isolated(
        r#"trait Cloneable {
    fn cloned(self) -> Self;
}

type Widget {
    name: string;
}

impl Cloneable for Widget {
    fn cloned(self) -> Widget {
        Widget { name: self.name }
    }
}

fn use_dyn(value: dyn Cloneable) {}

fn main() {
    let w = Widget { name: "x" };
    use_dyn(w);
}
"#,
    );
    let rejects: Vec<_> = output
        .errors
        .iter()
        .filter(|e| {
            matches!(
                &e.kind,
                TypeErrorKind::TraitNotObjectSafe {
                    reason: "Self-returning method",
                    method_name,
                    ..
                } if method_name == "cloned"
            )
        })
        .collect();
    assert!(
        !rejects.is_empty(),
        "expected TraitNotObjectSafe(Self-returning method, cloned); got: {:#?}",
        output.errors
    );
    assert!(
        output.dyn_trait_coercions.is_empty(),
        "no side-table entry should be recorded for an unsafe trait, got: {:#?}",
        output.dyn_trait_coercions
    );
}

#[test]
fn dyn_iterator_with_item_binding_object_safe() {
    let output = typecheck_isolated(
        r"trait ItemSource {
    type Item;
    fn next(self) -> Option<Self.Item>;
}

type Counter {
    value: i32;
}

impl ItemSource for Counter {
    type Item = i32;
    fn next(self) -> Option<i32> {
        .Some(self.value)
    }
}

fn use_iter(iter: dyn ItemSource<Item = i32>) -> Option<i32> {
    iter.next()
}

fn main() {
    use_iter(Counter { value: 1 });
}
",
    );
    assert!(
        output.errors.is_empty(),
        "expected projected dyn ItemSource to type-check, got: {:#?}",
        output.errors
    );
    let entry = output
        .dyn_trait_coercions
        .values()
        .next()
        .expect("coercion entry");
    let layout = &output.trait_object_layouts[&entry.target];
    assert_eq!(layout.slots.len(), 1);
    assert_eq!(layout.slots[0].signature.return_type, Ty::option(Ty::I32));
}

#[test]
fn dyn_iterator_without_binding_rejected() {
    let output = typecheck_isolated(
        r"trait ItemSource {
    type Item;
    fn next(self) -> Option<Self.Item>;
}

type Counter {
    value: i32;
}

impl ItemSource for Counter {
    type Item = i32;
    fn next(self) -> Option<i32> {
        .Some(self.value)
    }
}

fn use_iter(iter: dyn ItemSource) {}

fn main() {
    use_iter(Counter { value: 1 });
}
",
    );
    let missing_binding_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| {
            matches!(
                &e.kind,
                TypeErrorKind::MissingAssocTypeBinding { trait_name, missing }
                    if trait_name == "ItemSource" && missing == &vec!["Item".to_string()]
            ) && e.message.contains("Item")
        })
        .collect();
    assert!(
        !missing_binding_errors.is_empty(),
        "expected missing Item binding diagnostic, got: {:#?}",
        output.errors
    );
    assert_eq!(
        missing_binding_errors.len(),
        1,
        "missing associated-type binding should be reported once, got: {:#?}",
        output.errors
    );
    assert!(output.dyn_trait_coercions.is_empty());
}

#[test]
fn dyn_iterator_failed_projection_is_diagnostic() {
    let output = typecheck_isolated(
        r"trait ItemSource {
    type Item;
    fn next(self) -> Option<Self.Item>;
}

type Counter {
    value: i32;
}

impl ItemSource for Counter {
    fn next(self) -> Option<i32> {
        .Some(self.value)
    }
}

fn use_iter(iter: dyn ItemSource<Item = i32>) {}

fn main() {
    use_iter(Counter { value: 1 });
}
",
    );
    assert!(
        output.errors.iter().any(|e| matches!(
            &e.kind,
            TypeErrorKind::AssocTypeProjectionFailed {
                type_name,
                trait_name,
                assoc_name,
            } if type_name == "Counter" && trait_name == "ItemSource" && assoc_name == "Item"
        ) && e.message.contains("<Counter as ItemSource>.Item")),
        "expected failed projection diagnostic for Counter/ItemSource/Item, got: {:#?}",
        output.errors
    );
    assert!(output.dyn_trait_coercions.is_empty());
}

#[test]
fn dyn_distinct_bindings_get_distinct_vtables() {
    let output = typecheck_isolated(
        r#"trait ItemSource {
    type Item;
    fn next(self) -> Option<Self.Item>;
}

type IntCounter {
    value: i32;
}

type StringCounter {
    value: string;
}

impl ItemSource for IntCounter {
    type Item = i32;
    fn next(self) -> Option<i32> {
        .Some(self.value)
    }
}

impl ItemSource for StringCounter {
    type Item = string;
    fn next(self) -> Option<string> {
        .Some(self.value)
    }
}

fn use_int(iter: dyn ItemSource<Item = i32>) {}

fn use_string(iter: dyn ItemSource<Item = string>) {}

fn main() {
    use_int(IntCounter { value: 1 });
    use_string(StringCounter { value: "x" });
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "expected clean check, got: {:#?}",
        output.errors
    );
    let returns: Vec<_> = output
        .dyn_trait_coercions
        .values()
        .map(|entry| {
            output.trait_object_layouts[&entry.target].slots[0]
                .signature
                .return_type
                .clone()
        })
        .collect();
    assert_eq!(returns.len(), 2, "expected two erasures: {returns:#?}");
    assert!(returns.contains(&Ty::option(Ty::I32)));
    assert!(returns.contains(&Ty::option(Ty::String)));
}

#[test]
fn dyn_trait_method_signature_substituted() {
    let output = typecheck_isolated(
        r"trait ItemSource {
    type Item;
    fn next(self) -> Option<Self.Item>;
}

type Counter {
    value: i32;
}

impl ItemSource for Counter {
    type Item = i32;
    fn next(self) -> Option<i32> {
        .Some(self.value)
    }
}

fn use_iter(iter: dyn ItemSource<Item = i32>) -> Option<i32> {
    iter.next()
}

fn main() {
    use_iter(Counter { value: 1 });
}
",
    );
    assert!(
        output.errors.is_empty(),
        "expected method dispatch to see Option<i32>, got: {:#?}",
        output.errors
    );
    let entry = output
        .dyn_trait_coercions
        .values()
        .next()
        .and_then(|coercion| output.trait_object_layouts[&coercion.target].slots.first())
        .expect("layout slot");
    assert_eq!(entry.signature.return_type, Ty::option(Ty::I32));
    assert!(
        !matches!(entry.signature.return_type, Ty::AssocType { .. }),
        "signature leaked abstract associated type: {entry:#?}"
    );
}

/// A bare `impl T { fn name(self) -> string }` that structurally matches a
/// trait `Named { fn name(self) -> string }` (no explicit `impl Named for T`)
/// publishes a structural witness naming the inherent declaration, which
/// fills the `dyn Named` slot.
#[test]
fn structural_impl_publishes_its_witness_for_dyn_named() {
    let output = typecheck_isolated(
        r#"trait Named {
    fn name(self) -> string;
}

type Widget {
    label: string;
}

impl Widget {
    fn name(self) -> string {
        self.label
    }
}

fn use_named(value: dyn Named) {}

fn main() {
    let w = Widget { label: "x" };
    use_named(w);
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "expected clean check, got: {:#?}",
        output.errors
    );
    assert_eq!(
        output.dyn_trait_coercions.len(),
        1,
        "expected one coercion entry, got: {:#?}",
        output.dyn_trait_coercions
    );
    let entry = output
        .dyn_trait_coercions
        .values()
        .next()
        .expect("entry exists");
    assert_eq!(
        entry.concrete_type,
        Ty::named_in(&output.defs, "Widget", vec![])
    );
    let inherent = output
        .impl_method_declaration_ids
        .get("Widget::name")
        .copied();
    assert!(
        inherent.is_some(),
        "the inherent impl must publish a declaration identity: {:#?}",
        output.impl_method_declaration_ids
    );
    let slot = &output.trait_object_layouts[&entry.target].slots[0];
    assert_eq!(
        output
            .structural_witnesses
            .iter()
            .find(|witness| witness.method == slot.method)
            .map(|witness| witness.inherent),
        inherent,
        "a structurally filled slot must name the inherent declaration a direct \
         `Widget.name(..)` call targets, not a second identity"
    );
}

/// A type that provides none of the trait's methods is still refused at the
/// coercion site, and records no side-table entry.  The structural filler only
/// resolves a slot the structural match already admitted.
#[test]
fn type_without_the_method_is_refused_for_dyn_named() {
    let output = typecheck_isolated(
        r#"trait Named {
    fn name(self) -> string;
}

type Widget {
    label: string;
}

fn use_named(value: dyn Named) {}

fn main() {
    let w = Widget { label: "x" };
    use_named(w);
}
"#,
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::Mismatch { .. })),
        "expected a coercion refusal, got: {:#?}",
        output.errors
    );
    assert!(
        output.dyn_trait_coercions.is_empty(),
        "no side-table entry should be recorded for an unsatisfied trait, got: {:#?}",
        output.dyn_trait_coercions
    );
}

// ─── `dyn Trait`-annotated local bindings ────────────────────────────────────
//
// A `let`/`var` annotated `dyn Trait` stores a two-word fat pointer, exactly
// as a `dyn Trait` parameter does. The checker must carry the trait-object
// type on the binding: recording the initializer's concrete type instead made
// every later checker-derived fact (method resolution, assignment, `clone`)
// describe the concrete layout while the storage held a fat pointer, which put
// raw memory into a value channel.

/// `let d: dyn Named = Widget { .. }` binds `d` at the annotated trait-object
/// type, not at `Widget`. Probed through a deliberate mismatch so the reported
/// `found` type is the binding's own type.
#[test]
fn dyn_annotated_let_binds_the_trait_object_type() {
    let output = typecheck(
        r#"trait Named {
    fn name(self) -> string;
}

type Widget {
    label: string;
}

impl Named for Widget {
    fn name(self) -> string {
        self.label
    }
}

fn main() {
    let d: dyn Named = Widget { label: "x" };
    let n: i64 = d;
}
"#,
    );
    let mismatch = output
        .errors
        .iter()
        .find(|e| matches!(e.kind, TypeErrorKind::Mismatch { .. }))
        .unwrap_or_else(|| panic!("expected a mismatch error, got: {:#?}", output.errors));
    assert!(
        mismatch.message.contains("found `dyn Named`"),
        "binding must carry the annotated trait-object type; got: {}",
        mismatch.message
    );
}

/// A `var` annotated `dyn Named` accepts a second, DIFFERENT concrete type.
/// Binding the initializer's concrete type rejected `d = Other { .. }` as a
/// `Widget`/`Other` mismatch, silently narrowing the declared type.
#[test]
fn dyn_annotated_var_accepts_a_second_concrete_impl() {
    let output = typecheck(
        r#"trait Named {
    fn name(self) -> string;
}

type Widget {
    label: string;
}

impl Named for Widget {
    fn name(self) -> string {
        self.label
    }
}

type Gadget {
    label: string;
}

impl Named for Gadget {
    fn name(self) -> string {
        self.label
    }
}

fn show(v: dyn Named) {
    println(v.name());
}

fn main() {
    var d: dyn Named = Widget { label: "a" };
    d = Gadget { label: "b" };
    show(d);
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "reassigning a `dyn Named` var to another impl must check cleanly, got: {:#?}",
        output.errors
    );
}

/// A method declared by the bound is dispatched through the vtable on a
/// `dyn`-annotated local, exactly as on a `dyn` parameter — the checker must
/// record a `dyn_trait_method_calls` entry rather than resolving the concrete
/// impl function directly (which has no coherent direct-call ABI against
/// fat-pointer storage).
#[test]
fn dyn_annotated_let_dispatches_through_the_vtable() {
    let output = typecheck(
        r#"trait Named {
    fn name(self) -> string;
}

type Widget {
    label: string;
}

impl Named for Widget {
    fn name(self) -> string {
        self.label
    }
}

fn main() {
    let d: dyn Named = Widget { label: "x" };
    println(d.name());
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "expected clean check, got: {:#?}",
        output.errors
    );
    assert_eq!(
        output.dyn_trait_method_calls.len(),
        1,
        "`d.name()` on a dyn-annotated local must resolve to vtable dispatch, got: {:#?}",
        output.dyn_trait_method_calls
    );
}

#[test]
fn clone_on_a_plain_trait_object_names_the_shared_form() {
    let output = typecheck(
        r#"trait Named {
    fn name(self) -> string;
}

type Widget {
    label: string;
}

impl Named for Widget {
    fn name(self) -> string {
        self.label
    }
}

fn main() {
    let d: dyn Named = Widget { label: "x" };
    let copy = clone d;
}
"#,
    );
    let err = output
        .errors
        .iter()
        .find(|e| matches!(e.kind, TypeErrorKind::NotCloneable))
        .unwrap_or_else(|| panic!("expected a rejection, got: {:#?}", output.errors));
    assert!(
        err.message.contains("dyn (Named + Clone)"),
        "{}",
        err.message
    );
}

#[test]
fn dyn_return_joins_record_each_concrete_arm_coercion() {
    let output = typecheck_isolated(
        r#"trait Named {
    fn name(self) -> string;
}

type Dog {
    tag: string;
}

impl Dog {
    fn name(self) -> string {
        self.tag
    }
}

type Cat {
    tag: string;
    lives: i64;
}

impl Cat {
    fn name(self) -> string {
        self.tag
    }
}

fn choose_if(kind: i64) -> dyn Named {
    if kind == 0 {
        Dog { tag: "rex" }
    } else {
        Cat { tag: "tom", lives: 9 }
    }
}

fn choose_match(kind: i64) -> dyn Named {
    match kind {
        0 => Dog { tag: "spot" },
        1 => Cat { tag: "milo", lives: 8 },
        _ => Dog { tag: "luna" },
    }
}
"#,
    );

    assert!(
        output.errors.is_empty(),
        "dyn-return joins must check without an ownership-graph error: {:#?}",
        output.errors
    );
    let dog_sites = output
        .dyn_trait_coercions
        .values()
        .filter(
            |coercion| matches!(&coercion.concrete_type, Ty::Named { head, .. } if head.spelling() == "Dog"),
        )
        .count();
    let cat_sites = output
        .dyn_trait_coercions
        .values()
        .filter(
            |coercion| matches!(&coercion.concrete_type, Ty::Named { head, .. } if head.spelling() == "Cat"),
        )
        .count();
    assert!(dog_sites >= 3, "every Dog arm must record a coercion site");
    assert!(cat_sites >= 2, "every Cat arm must record a coercion site");
}

#[test]
fn nested_and_early_dyn_return_paths_never_reach_graph_errors() {
    let output = typecheck_isolated(
        r#"trait Named {
    fn name(self) -> string;
}

type Dog {
    tag: string;
}

impl Dog {
    fn name(self) -> string {
        self.tag
    }
}

type Cat {
    tag: string;
    lives: i64;
}

impl Cat {
    fn name(self) -> string {
        self.tag
    }
}

fn nested(a: bool, b: bool) -> dyn Named {
    if a {
        if b {
            Dog { tag: "rex" }
        } else {
            Cat { tag: "tom", lives: 9 }
        }
    } else {
        Dog { tag: "spot" }
    }
}

fn early(cat: bool) -> dyn Named {
    if cat {
        return Cat { tag: "milo", lives: 8 };
    }
    Dog { tag: "luna" }
}
"#,
    );

    assert!(
        output.errors.is_empty(),
        "nested and early dyn returns must check cleanly: {:#?}",
        output.errors
    );
}

#[test]
fn shared_dyn_counter_supports_copies_and_snapshots() {
    let output = typecheck(
        r"
        trait Counter {
            fn value(self) -> i64;
            fn increment(var self);
        }
        type Count { n: i64; }
        impl Counter for Count {
            fn value(self) -> i64 { self.n }
            fn increment(var self) { self.n = self.n + 1; }
        }
        fn main() {
            let first: dyn (Counter + Clone) = Count { n: 1 };
            var second = first.clone();
            second.increment();
            second.increment();
            assert(first.value() == 1);
            assert(second.value() == 3);
            var items: Vec<dyn (Clone + Counter)> = Vec.new();
            items.push(first);
            let _first = items.get(0);
            let snapshot = items.clone();
            for item in snapshot.iter() { assert(item.value() == 1); }
            let _readings = items.map(|item| item.value());
        }
        ",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    assert!(output.borrowed_element_option_reads.is_empty());
    let coercion = output.dyn_trait_coercions.values().next().unwrap();
    let layout = &output.trait_object_layouts[&coercion.target];
    assert!(layout.shared);
    assert_eq!(layout.slots.len(), 2);
}

#[test]
fn shared_dyn_requires_a_concrete_copy_operation() {
    let output = typecheck(
        r"
        trait Counter { fn value(self) -> i64; }
        #[resource]
        type Handle { n: i64; }
        impl Handle { fn close(consume self) {} }
        impl Counter for Handle { fn value(self) -> i64 { self.n } }
        fn main() {
            let _plain: dyn Counter = Handle { n: 1 };
            let _shared: dyn (Counter + Clone) = Handle { n: 2 };
        }
        ",
    );
    assert_eq!(output.dyn_trait_coercions.len(), 1, "{:?}", output.errors);
    let coercion = output.dyn_trait_coercions.values().next().unwrap();
    assert!(!output.trait_object_layouts[&coercion.target].shared);
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.message.contains("dyn (Counter + Clone)")
                && e.message.contains("Handle")
                && e.message.contains("does not implement `Clone`")),
        "{:?}",
        output.errors
    );
}

#[test]
fn declared_trait_named_clone_adds_a_slot_without_sharing() {
    let output = typecheck(
        r"
        trait Clone { fn snapshot(self) -> i64; }
        type Count { n: i64; }
        impl Clone for Count { fn snapshot(self) -> i64 { self.n } }
        fn main() {
            let counter: dyn Clone = Count { n: 1 };
            let _n = counter.snapshot();
        }
        ",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let coercion = output.dyn_trait_coercions.values().next().unwrap();
    let layout = &output.trait_object_layouts[&coercion.target];
    assert!(!layout.shared);
    assert_eq!(layout.slots.len(), 1);
}

#[test]
fn assignment_of_a_plain_object_transfers_its_owner() {
    let output = typecheck(
        r"
        trait Counter { fn value(self) -> i64; }
        type Count { n: i64; }
        impl Counter for Count { fn value(self) -> i64 { self.n } }
        fn main() {
            let original: dyn Counter = Count { n: 1 };
            let moved = original;
            let _valid = moved.value();
            let _invalid = original.value();
        }
        ",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::UseAfterMove
                && e.suggestions
                    .iter()
                    .any(|msg| msg.contains("dyn (Counter + Clone)"))),
        "{:?}",
        output.errors
    );
}

#[test]
fn a_shadowed_clone_predicate_never_suggests_a_duplicate_bound() {
    let output = typecheck(
        r"
        trait Clone { fn snapshot(self) -> i64; }
        trait Counter { fn read(self) -> i64; }
        type Count { n: i64; }
        impl Count {
            fn snapshot(self) -> i64 { self.n }
            fn read(self) -> i64 { self.n }
        }
        fn main() {
            let first: dyn (Counter + Clone) = Count { n: 1 };
            let _copy = first.clone();
            let second = first;
            println(first.read() + second.read());
        }
        ",
    );
    for kind in [TypeErrorKind::UseAfterMove, TypeErrorKind::NotCloneable] {
        let error = output
            .errors
            .iter()
            .find(|error| error.kind == kind)
            .unwrap_or_else(|| panic!("missing {kind:?}: {:?}", output.errors));
        assert!(
            error.message.contains("built-in `Clone`")
                || error
                    .suggestions
                    .iter()
                    .any(|msg| msg.contains("built-in `Clone`")),
            "{error:?}"
        );
    }
}

#[test]
fn mutable_bindings_do_not_grant_write_access_to_plain_dyn_loans() {
    let output = typecheck(
        r"
        trait Counter { fn bump(var self); }
        type Holder { item: dyn Counter; }
        fn parameter(c: dyn Counter) {
            let alias = c;
            var local = alias;
            local.bump();
        }
        fn slots(values: Vec<dyn Counter>, holders: Vec<Holder>) {
            var direct = values[0];
            direct.bump();
            var nested = holders[0];
            nested.item.bump();
            var selected = if values.len() > 1 { holders[0] } else { holders[1] };
            selected.item.bump();
            var projection = holders[0].item;
            projection.bump();
            if let .Some(first) = values.get(0) {
                var loan = first;
                loan.bump();
            }
        }
        ",
    );
    for name in [
        "local",
        "direct",
        "nested",
        "selected",
        "projection",
        "loan",
    ] {
        assert!(
            output
                .errors
                .iter()
                .any(|e| e.kind == TypeErrorKind::OwnMutateBorrowed && e.message.contains(name)),
            "{name}: {:?}",
            output.errors
        );
    }
}

#[test]
fn owned_and_shared_dyn_bindings_keep_write_access() {
    let output = typecheck(
        r"
        trait Counter { fn bump(var self); }
        type Holder { item: dyn Counter; }
        fn update(consume var owned: Holder, borrowed: dyn Counter,
                  consume fresh: dyn Counter, values: Vec<dyn (Counter + Clone)>) {
            owned.item.bump();
            var local = borrowed;
            local = fresh;
            local.bump();
            var copy = values[0];
            copy.bump();
        }
        ",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn actor_messages_move_plain_send_boxes_and_retain_shared_ones() {
    let output = typecheck(
        r"
        trait Counter { fn read(self) -> i64; }
        type Count { n: i64; }
        impl Count { fn read(self) -> i64 { self.n } }
        actor Worker {
            receive fn take(c: dyn (Counter + Send)) -> i64 { c.read() }
            receive fn copy(c: dyn (Counter + Clone + Send)) -> i64 { c.read() }
        }
        fn main() {
            let worker = spawn Worker;
            let plain: dyn (Counter + Send) = Count { n: 1 };
            let shared: dyn (Counter + Clone + Send) = Count { n: 2 };
            let _first = worker.take(plain);
            let _second = worker.copy(shared);
            println(shared.read());
            println(plain.read());
            stop(worker);
        }
        ",
    );
    assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
    assert_eq!(output.errors[0].kind, TypeErrorKind::UseAfterMove);
    assert!(output.errors[0].message.contains("plain"));
}
