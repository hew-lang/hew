//! Checker-level tests for the `#[resource]` close contract, `resource_close`
//! authority (`NominalId -> DefId`), and `#[linear]` consuming-method rule.

use crate::common;

use common::typecheck as typecheck_inline;
use hew_parser::ast::Item;
use hew_types::check::MethodCallRewrite;
use hew_types::error::TypeErrorKind;
use hew_types::{NominalId, ResolvedTy, SpanKey};

#[test]
fn resource_inherent_close_publishes_authority_and_discharges() {
    let output = typecheck_inline(
        r"#[resource]
pub type Conn {
    id: i64;
}

impl Conn {
    fn close(consume self) {}
}

fn main() {
    let c = Conn { id: 1 };
    c.close();
}
",
    );
    assert!(
        output.errors.is_empty(),
        "expected a clean typecheck for a valid `#[resource]` close(); got: {:?}",
        output.errors,
    );
    let conn_decl = output.defs.lookup_path("Conn").expect("Conn declaration");
    let close_decl = output
        .resource_close
        .get(&NominalId::of_declaration(conn_decl))
        .copied()
        .expect("Conn must be indexed in resource_close");
    assert_eq!(output.defs.name(close_decl).as_str(), "close");
    assert_eq!(
        output
            .fn_sigs
            .get(&close_decl)
            .and_then(|sig| sig.impl_method.as_ref())
            .and_then(|origin| origin.receiver),
        Some(conn_decl),
    );
    assert!(
        output
            .method_call_discharges_receiver
            .iter()
            .any(|key| key.module_idx == 0),
        "expected `c.close()` recorded in method_call_discharges_receiver; got {:?}",
        output.method_call_discharges_receiver,
    );
    assert!(
        output.method_call_rewrites.iter().any(|(key, rewrite)| {
            key.module_idx == 0
                && matches!(
                    rewrite,
                    MethodCallRewrite::RewriteToFunction {
                        consumes_receiver: true,
                        ..
                    }
                )
        }),
        "expected `c.close()` rewrite to set consumes_receiver: true; got {:?}",
        output.method_call_rewrites,
    );
}

#[test]
fn ordinary_borrowing_close_does_not_acquire_or_discharge_receiver() {
    let output = typecheck_inline(
        r"pub type Plain {
    id: i64;
}

impl Plain {
    fn close(self) {}
}

fn main() {
    let p = Plain { id: 1 };
    p.close();
    p.close();
}
",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert!(
        !output
            .method_call_discharges_receiver
            .iter()
            .any(|key| key.module_idx == 0),
        "a non-`#[resource]` inherent close() must not discharge its receiver; got {:?}",
        output.method_call_discharges_receiver,
    );
    assert!(
        !output.method_call_rewrites.iter().any(|(key, rewrite)| {
            key.module_idx == 0
                && matches!(
                    rewrite,
                    MethodCallRewrite::RewriteToFunction {
                        consumes_receiver: true,
                        ..
                    }
                )
        }),
        "a non-`#[resource]` borrowing close() must not mark consumes_receiver; got {:?}",
        output.method_call_rewrites,
    );
}

#[test]
fn resource_close_non_unit_return_is_rejected_by_checker() {
    let output = typecheck_inline(
        r"#[resource]
type Conn {
    fd: i64;
}

impl Conn {
    fn close(consume self) -> i64 {
        self.fd
    }
}

fn main() {
    let c = Conn { fd: 3 };
    println(c.close());
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ResourceCloseMustReturnUnit),
        "expected ResourceCloseMustReturnUnit from checker; got: {:?}",
        output.errors,
    );
    let conn_decl = output.defs.lookup_path("Conn").expect("Conn declaration");
    assert!(
        !output
            .resource_close
            .contains_key(&NominalId::of_declaration(conn_decl)),
        "invalid non-unit close must not be admitted into resource_close",
    );
}

#[test]
fn resource_trait_close_only_is_rejected_and_records_no_discharge() {
    let output = typecheck_inline(
        r"trait Shut {
    fn close(self) -> i64;
}

#[resource]
type Conn {
    fd: i64;
}

impl Shut for Conn {
    fn close(self) -> i64 {
        self.fd
    }
}

fn main() {
    let c = Conn { fd: 3 };
    println(c.close());
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ResourceMissingClose),
        "expected ResourceMissingClose from checker; got: {:?}",
        output.errors,
    );
    let conn_decl = output.defs.lookup_path("Conn").expect("Conn declaration");
    assert!(
        !output
            .resource_close
            .contains_key(&NominalId::of_declaration(conn_decl)),
        "trait close must not populate resource_close",
    );
    assert!(
        !output
            .method_call_discharges_receiver
            .iter()
            .any(|key| key.module_idx == 0),
        "trait close call must not record a resource discharge; got: {:?}",
        output.method_call_discharges_receiver,
    );
}

#[test]
fn resource_close_borrowing_self_is_rejected_by_checker() {
    let output = typecheck_inline(
        r"#[resource]
type Tok {
    id: i64;
}

impl Tok {
    fn close(self) {}
}

fn main() {
    let t = Tok { id: 1 };
    println(t.id);
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ResourceCloseMustConsume),
        "expected ResourceCloseMustConsume from checker; got: {:?}",
        output.errors,
    );
    let tok_decl = output.defs.lookup_path("Tok").expect("Tok declaration");
    assert!(
        !output
            .resource_close
            .contains_key(&NominalId::of_declaration(tok_decl)),
        "borrowing close must not be admitted into resource_close",
    );
}

#[test]
fn resource_close_must_cover_the_generic_receiver() {
    for (params, implementation, covers_nominal) in [
        ("T", "<T> Bag<T>", true),
        ("T", "Bag<i64>", false),
        ("T, U", "<T, U> Bag<U, T>", true),
        ("T, U", "<T> Bag<T, T>", false),
        ("T, U", "<T> Bag<T, i64>", false),
    ] {
        let output = typecheck_inline(&format!(
            "#[resource] type Bag<{params}> {{ value: T; }}
             impl {implementation} {{ fn close(consume self) {{}} }}"
        ));
        let decl = output
            .defs
            .lookup_path("Bag")
            .expect("resource declaration");
        assert_eq!(
            output
                .resource_close
                .contains_key(&NominalId::of_declaration(decl)),
            covers_nominal,
            "{implementation}: {:?}",
            output.errors
        );
        if covers_nominal {
            assert!(
                output.errors.is_empty(),
                "{implementation}: {:?}",
                output.errors
            );
        } else {
            assert!(
                output.errors.iter().any(|error| {
                    error.kind == TypeErrorKind::ResourceMissingClose
                        && error.message.contains("covers all of its type parameters")
                }),
                "{implementation}: {:?}",
                output.errors
            );
        }
    }
}

#[test]
fn resource_close_bounds_must_follow_from_the_declaration() {
    for (declaration, implementation, method_where, accepted) in [
        ("<T>", "<U: Marker> Bag<U>", "", false),
        ("<T: Marker>", "<U: Marker> Bag<U>", "", true),
        ("<T>", "<U> Bag<U>", "", true),
        ("<T>", "<U> Bag<U> where U: Marker", "", false),
        (
            "<T> where T: Marker",
            "<U> Bag<U> where U: Marker",
            "",
            true,
        ),
        ("<T>", "<U> Bag<U>", "where U: Marker", false),
        (
            "<T: Stronger>",
            "<U: Stronger> Bag<U>",
            "where U: Marker",
            true,
        ),
        (
            "<T: Family>",
            "<U: Family> Bag<U>",
            "where U.Item: Marker",
            false,
        ),
        (
            "<T: Family> where T.Item: Marker",
            "<U: Family> Bag<U> where U.Item: Marker",
            "where U.Item: Marker",
            true,
        ),
        (
            "<T: MarkedFamily>",
            "<U: MarkedFamily> Bag<U>",
            "where U.Item: Marker",
            true,
        ),
        (
            "<T: Tagged<i64, Item = bool>>",
            "<U: Tagged<string, Item = bool>> Bag<U>",
            "",
            false,
        ),
        (
            "<T: Tagged<i64, Item = bool>>",
            "<U: Tagged<i64, Item = string>> Bag<U>",
            "",
            false,
        ),
        (
            "<T: Tagged<string, Item = string> + Tagged<i64>>",
            "<U: Tagged<string, Item = string> + Tagged<i64>> Bag<U>",
            "where U: Tagged<i64, Item = string>",
            false,
        ),
        (
            "<T: Tagged<U, Item = bool>, U>",
            "<A, B: Tagged<A, Item = bool>> Bag<B, A>",
            "",
            true,
        ),
    ] {
        let source = format!(
            "trait Marker {{}}
             trait Stronger: Marker {{}}
             trait Family {{ type Item; }}
             trait MarkedFamily {{ type Item: Marker; }}
             trait Tagged<Tag> {{ type Item; }}
             #[resource] type Bag{declaration} {{ value: T; }}
             impl {implementation} {{ fn close(consume self) {method_where} {{}} }}"
        );
        let output = typecheck_inline(&source);
        let decl = output
            .defs
            .lookup_path("Bag")
            .expect("resource declaration");
        assert_eq!(
            output
                .resource_close
                .contains_key(&NominalId::of_declaration(decl)),
            accepted,
            "{source}: {:?}",
            output.errors
        );
        if accepted {
            assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
        } else {
            assert!(
                output
                    .errors
                    .iter()
                    .any(|error| error.kind == TypeErrorKind::ResourceMissingClose),
                "{source}: {:?}",
                output.errors
            );
        }
    }
}

#[test]
fn resource_close_uses_the_declaring_trait_application() {
    for (declaration, requirement, accepted) in [
        (
            "Child<i64> + Tagged<string, Item = string>",
            "Child<i64, Item = string>",
            false,
        ),
        (
            "FixedChild + Tagged<string, Item = string>",
            "FixedChild<Item = string>",
            false,
        ),
        (
            "Child<i64> + Tagged<i64, Item = bool> + Tagged<string, Item = string>",
            "Child<i64, Item = bool>",
            true,
        ),
        (
            "Child<i64, Item = bool> + Tagged<string, Item = string>",
            "Tagged<i64, Item = bool>",
            true,
        ),
    ] {
        let source = format!(
            "trait Tagged<Tag> {{ type Item; }}
             trait Child<Tag>: Tagged<Tag> {{}}
             trait FixedChild: Child<i64> {{}}
             #[resource] type Bag<T: {declaration}> {{ value: T; }}
             impl<T: {declaration}> Bag<T> {{
                 fn close(consume self) where T: {requirement} {{}}
             }}"
        );
        let output = typecheck_inline(&source);
        let decl = output
            .defs
            .lookup_path("Bag")
            .expect("resource declaration");
        assert_eq!(
            output
                .resource_close
                .contains_key(&NominalId::of_declaration(decl)),
            accepted,
            "{source}: {:?}",
            output.errors,
        );
        if accepted {
            assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
        } else {
            assert_eq!(output.errors.len(), 1, "{source}: {:?}", output.errors);
            assert_eq!(output.errors[0].kind, TypeErrorKind::ResourceMissingClose);
        }
    }
}

#[test]
fn resource_close_projects_the_concrete_declaring_trait_application() {
    let source = r"trait Tagged<Tag> { type Item; }
trait Child<Tag>: Tagged<Tag> {}
type Reading {}
impl Tagged<string> for Reading { type Item = string; }
impl Tagged<i64> for Reading { type Item = bool; }
impl Child<i64> for Reading {}
trait Family { type Member; }
#[resource] type Bag<T: Family<Member = Reading>> { value: T; }
impl<T: Family<Member = Reading>> Bag<T> {
    fn close(consume self) where T.Member: Child<i64, Item = string> {}
}";
    for (source, accepted) in [
        (source.to_owned(), false),
        (
            source.replace("Child<i64, Item = string>", "Child<i64, Item = bool>"),
            true,
        ),
    ] {
        let output = typecheck_inline(&source);
        let decl = output
            .defs
            .lookup_path("Bag")
            .expect("resource declaration");
        assert_eq!(
            output
                .resource_close
                .contains_key(&NominalId::of_declaration(decl)),
            accepted,
            "{source}: {:?}",
            output.errors,
        );
        if accepted {
            assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
        } else {
            assert_eq!(output.errors.len(), 1, "{source}: {:?}", output.errors);
            assert_eq!(output.errors[0].kind, TypeErrorKind::ResourceMissingClose);
        }
    }
}

#[test]
fn resource_close_specializes_projection_subjects_with_the_declared_application() {
    let source = r"trait Tagged<Tag> { type Item; }
trait Child<Tag>: Tagged<Tag> {}
type Reading {}
type Unrelated {}
type Selected {}
impl Tagged<string> for Reading { type Item = Unrelated; }
impl Tagged<i64> for Reading { type Item = Selected; }
impl Child<string> for Reading {}
impl Child<i64> for Reading {}
trait Marker {}
impl Marker for Selected {}
trait Ready {}
type Wrapper<Tag, T> { value: T; }
impl<Tag, T: Child<Tag>> Ready for Wrapper<Tag, T> where T.Item: Marker {}
trait Family { type Member; }
#[resource] type Bag<T: Family<Member = Wrapper<i64, Reading>>> { value: T; }
impl<T: Family<Member = Wrapper<i64, Reading>>> Bag<T> {
    fn close(consume self) where T.Member: Ready {}
}";
    for (source, accepted) in [
        (source.to_owned(), true),
        (
            source.replace("Wrapper<i64, Reading>", "Wrapper<string, Reading>"),
            false,
        ),
    ] {
        let output = typecheck_inline(&source);
        let decl = output
            .defs
            .lookup_path("Bag")
            .expect("resource declaration");
        assert_eq!(
            output
                .resource_close
                .contains_key(&NominalId::of_declaration(decl)),
            accepted,
            "{source}: {:?}",
            output.errors,
        );
        if accepted {
            assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
        } else {
            assert_eq!(output.errors.len(), 1, "{source}: {:?}", output.errors);
            assert_eq!(output.errors[0].kind, TypeErrorKind::ResourceMissingClose);
        }
    }
}

#[test]
fn resource_close_accepts_reflexive_associated_equality() {
    let source = r"trait Tagged<Tag> { type Item; }
#[resource]
type Bag<T: Tagged<i64>> { value: T; }
impl<T: Tagged<i64, Item = T.Item>> Bag<T> {
    fn close(consume self) {}
}
fn finish<T: Tagged<i64>>(consume bag: Bag<T>) {
    bag.close();
}
fn relay<T: Tagged<i64>>(consume bag: Bag<T>) {
    finish(bag);
}";
    let output = typecheck_inline(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let decl = output
        .defs
        .lookup_path("Bag")
        .expect("resource declaration");
    assert!(output
        .resource_close
        .contains_key(&NominalId::of_declaration(decl)));
    for call in ["bag.close()", "finish(bag)"] {
        let start = source.find(call).expect("generic call site");
        let key = SpanKey::in_module(&(start..start + call.len()), 0);
        let args = &output.call_type_args[&key];
        assert_eq!(args.len(), 2, "receiver and item at `{call}`");
        assert!(
            args.iter().all(|ty| ResolvedTy::from_ty(ty).is_ok()),
            "unresolved type arguments for `{call}`: {args:?}"
        );
    }
}

#[test]
fn imported_resource_close_uses_declared_bounds() {
    for (declaration, accepted) in [
        ("<S: Service, C: Codec<i64, Encoded = string>>", true),
        ("<S, C>", false),
    ] {
        let module = common::parse_program(&format!(
            "pub trait Service {{}}
             pub trait Codec<T> {{ type Encoded; }}
             #[resource] pub type Delivery{declaration} {{ service: S; codec: C; }}
             impl<B: Codec<i64, Encoded = string>, A: Service> Delivery<A, B> {{
                 pub fn close(consume self) {{}}
             }}"
        ));
        let mut root = common::parse_program("import support.component;");
        let [(Item::Import(import), _)] = root.items.as_mut_slice() else {
            panic!("expected a single import");
        };
        import.resolved_items = Some(module.items.into());

        let output = common::isolated_checker().check_program(&root);
        let decl = output
            .defs
            .lookup_path("support.component.Delivery")
            .expect("imported resource declaration");
        assert_eq!(
            output
                .resource_close
                .contains_key(&NominalId::of_declaration(decl)),
            accepted,
            "{declaration}: {:?}",
            output.errors
        );
        if accepted {
            assert!(output.errors.is_empty(), "{:?}", output.errors);
        } else {
            assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
            assert_eq!(output.errors[0].kind, TypeErrorKind::ResourceMissingClose);
        }
    }
}

#[test]
fn generic_opaque_resource_is_rejected_by_checker() {
    let output = typecheck_inline(
        r"#[resource]
#[opaque]
type GenericHandle<T> {}

impl<T> GenericHandle<T> {
    fn close(consume self) {}
}

fn main() {}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ResourceGenericUnsupported),
        "expected ResourceGenericUnsupported from checker; got: {:?}",
        output.errors,
    );
}

fn abandon_errors(source: &str) -> Vec<TypeErrorKind> {
    typecheck_inline(source)
        .errors
        .into_iter()
        .map(|error| error.kind)
        .filter(|kind| {
            matches!(
                kind,
                TypeErrorKind::LinearMissingAbandon
                    | TypeErrorKind::LinearDuplicateAbandon
                    | TypeErrorKind::AbandonSignature
                    | TypeErrorKind::AbandonNotLinear
            )
        })
        .collect()
}

#[test]
fn linear_type_requires_one_abandonment_action() {
    assert_eq!(
        abandon_errors(
            "#[linear]\ntype Ticket { id: i64; }\nimpl Ticket {\n    fn redeem(consume self) {}\n}\nfn main() {}\n"
        ),
        vec![TypeErrorKind::LinearMissingAbandon]
    );
    assert_eq!(
        abandon_errors(
            "#[linear]\ntype Ticket { id: i64; }\nimpl Ticket {\n    #[on(abandon)]\n    fn a(consume self) {}\n    #[on(abandon)]\n    fn b(consume self) {}\n}\nfn main() {}\n"
        ),
        vec![TypeErrorKind::LinearDuplicateAbandon]
    );
    assert!(abandon_errors(
        "#[linear]\ntype Ticket { id: i64; }\nimpl Ticket {\n    #[on(abandon)]\n    fn void(consume self) {}\n}\nfn main() {}\n"
    )
    .is_empty());
}

#[test]
fn abandonment_action_has_one_shape() {
    for method in [
        "fn void(consume self, reason: i64) {}",
        "fn void(self) {}",
        "fn void(consume self) -> i64 { 0 }",
    ] {
        assert_eq!(
            abandon_errors(&format!(
                "#[linear]\ntype Ticket {{ id: i64; }}\nimpl Ticket {{\n    #[on(abandon)]\n    {method}\n}}\nfn main() {{}}\n"
            )),
            vec![TypeErrorKind::AbandonSignature],
            "{method}"
        );
    }
}

#[test]
fn abandonment_action_belongs_to_a_linear_type() {
    assert_eq!(
        abandon_errors(
            "type Plain { id: i64; }\nimpl Plain {\n    #[on(abandon)]\n    fn void(consume self) {}\n}\nfn main() {}\n"
        ),
        vec![TypeErrorKind::AbandonNotLinear]
    );
}

#[test]
fn cleanup_rejects_a_wait_through_a_helper_at_the_method() {
    let output = typecheck_inline(
        r"#[resource] type File<T> { value: T; }
impl<T> File<T> { fn close(consume self) { drain(); } }
#[linear] type Tx {}
impl Tx { #[on(abandon)] fn close(consume self) { drain(); } }
#[opaque] type Fd {}
impl Fd { fn close(consume self) { drain(); } }
type Plain {}
impl Plain { fn close(self) { drain(); } }
fn drain() { sleep(1ms); }
fn main() {}",
    );
    assert_eq!(output.errors.len(), 3, "{:#?}", output.errors);
    for error in &output.errors {
        assert_eq!(error.kind, TypeErrorKind::ResourceCloseSuspends);
        assert!(error.message.contains("drain(...)"), "{error:?}");
    }
}

#[test]
fn only_an_inherent_impl_can_supply_cleanup() {
    let output = typecheck_inline(
        r"trait Shut { fn close(self); }
#[resource] type File<T> { value: T; }
impl<T> File<T> { fn close(consume self) {} }
impl<T> Shut for File<T> { fn close(self) {} }
#[linear] type Tx {}
impl Tx { #[on(abandon)] fn discard(consume self) {} }
impl Shut for Tx { fn close(self) {} }
#[opaque] type Fd {}
impl Shut for Fd { fn close(self) {} }
type Plain {}
impl Shut for Plain { fn close(self) {} }
fn main() {}",
    );
    assert_eq!(output.errors.len(), 3, "{:#?}", output.errors);
    for error in &output.errors {
        assert_eq!(error.kind, TypeErrorKind::ResourceTraitClose);
    }
}

#[test]
fn abandonment_rejects_a_wait_even_when_the_action_has_another_name() {
    let output = typecheck_inline(
        r"#[linear] type Tx {}
impl Tx {
    #[on(abandon)]
    fn rollback(consume self) { drain(); }
    fn finish(consume self) { drain(); }
}
fn drain() { sleep(1ms); }
fn main() {}",
    );
    assert_eq!(output.errors.len(), 1, "{:#?}", output.errors);
    let error = &output.errors[0];
    assert_eq!(error.kind, TypeErrorKind::ResourceCloseSuspends);
    assert!(error.message.contains("rollback"), "{error:?}");
    assert!(error.message.contains("drain(...)"), "{error:?}");
}
