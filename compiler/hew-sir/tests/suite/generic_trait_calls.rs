//! Static trait calls retain checked method arguments until impl selection.

use hew_hir::{lower_program_host_target, HirItem, ResolutionCtx};
use hew_sir::{lower_module, verify_module, CallableInstance, SemTerminator, SirLoweringStatus};
use hew_types::{module_registry::ModuleRegistry, CallTarget, Checker, ResolvedTy};
use proptest::prelude::*;

fn checked_hir(source: &str) -> (hew_hir::HirModule, hew_types::TypeCheckOutput) {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let checked = Checker::new(ModuleRegistry::new(Vec::new())).check_program(&parsed.program);
    assert!(checked.errors.is_empty(), "{:?}", checked.errors);
    let lowered = lower_program_host_target(&parsed.program, &checked, &ResolutionCtx);
    assert!(lowered.diagnostics.is_empty(), "{:?}", lowered.diagnostics);
    (lowered.module, checked)
}

#[test]
fn generic_trait_method_instances_preserve_owned_values() {
    let (hir, checked) = checked_hir(include_str!(
        "../../../../tests/core-acceptance/cases/generic-trait-method-values.hew"
    ));
    let lowered = lower_module(&hir, &checked);
    assert!(
        lowered
            .callable_statuses
            .iter()
            .all(|(_, status)| !matches!(status, SirLoweringStatus::Failed { .. })),
        "{:?}",
        lowered.callable_statuses
    );
    let errors = verify_module(&lowered.module);
    assert!(
        errors.is_empty(),
        "{errors:?}\n{}",
        hew_sir::dump_sir(&lowered.module)
    );
}

#[test]
fn projected_impl_and_method_binders_use_the_checked_body_schema() {
    let source = format!(
        "{}\n{}",
        include_str!(
            "../../../../tests/core-acceptance/cases/projection_bound_support/replies.hew"
        ),
        r#"trait Exchange {
    fn keep<V>(self, consume value: V) -> V;
    fn respond<V: Message>(self, value: V) -> V.Reply;
}

type Pair<L, R> {
    left: L;
    right: R;
}

impl<T: Message, U> Exchange for Pair<Vec<U>, T> where T.Reply: ReplyCode {
    fn keep<V>(self, consume value: V) -> V {
        assert(self.right.reply().reply_code() == 42);
        value
    }
    fn respond<V: Message>(self, value: V) -> V.Reply {
        value.reply()
    }
}

fn exchange<E: Exchange>(value: E) {
    assert(value.keep("owned".to_upper()) == "OWNED");
    assert(code(value.respond(Ping {})) == 42);
}

fn main() {
    assert(code(Pending { message: Ping {} }) == 42);
    exchange(Pair { left: [7], right: Ping {} });
}
"#
    );
    let (hir, checked) = checked_hir(&source);
    let lowered = lower_module(&hir, &checked);
    assert!(
        lowered
            .callable_statuses
            .iter()
            .all(|(_, status)| !matches!(status, SirLoweringStatus::Failed { .. })),
        "{:?}",
        lowered.callable_statuses
    );
    let errors = verify_module(&lowered.module);
    assert!(
        errors.is_empty(),
        "{errors:?}\n{}",
        hew_sir::dump_sir(&lowered.module)
    );
}

#[test]
fn generic_impl_default_uses_registered_receiver_binders() {
    let (hir, checked) = checked_hir(
        r#"trait Keep {
    fn keep<V>(self, consume value: V) -> V { value }
}

type Pair<L, R> { left: L; right: R; }
impl<A, B> Keep for Pair<B, A> {}
fn keep<K: Keep>(value: K) -> string { value.keep("owned".to_upper()) }
fn main() {
    let pair = Pair { left: 7, right: true };
    assert(keep(pair) == "OWNED");
    assert(pair.keep("direct".to_upper()) == "DIRECT");
}
"#,
    );
    let lowered = lower_module(&hir, &checked);
    assert!(
        lowered
            .callable_statuses
            .iter()
            .all(|(_, status)| !matches!(status, SirLoweringStatus::Failed { .. })),
        "{:?}",
        lowered.callable_statuses
    );
    assert!(verify_module(&lowered.module).is_empty());
}

#[test]
fn impl_binders_can_come_from_applied_trait_arguments() {
    let (hir, checked) = checked_hir(
        r#"trait Echo<T> {
    fn echo(self, consume value: T) -> T;
}
type Fixed {}
impl<T> Echo<T> for Fixed {
    fn echo(self, consume value: T) -> T { value }
}
fn echo<E: Echo<string>>(value: E) -> string { value.echo("bound".to_upper()) }
fn main() { assert(echo(Fixed {}) == "BOUND"); }
"#,
    );
    let lowered = lower_module(&hir, &checked);
    assert!(
        lowered
            .callable_statuses
            .iter()
            .all(|(_, status)| !matches!(status, SirLoweringStatus::Failed { .. })),
        "{:?}",
        lowered.callable_statuses
    );
    assert!(verify_module(&lowered.module).is_empty());
}

#[test]
fn an_empty_impl_calls_the_own_method_of_its_exact_type() {
    let (hir, checked) = checked_hir(
        r"trait Ready { fn ready(self) -> i64; }
type Wrap<T> { value: T; }
impl Wrap<i64> { fn ready(self) -> i64 { 42 } }
impl Wrap<bool> { fn ready(self) -> i64 { 9 } }
impl Ready for Wrap<i64> {}
impl Ready for Wrap<bool> {}
fn ready<R: Ready>(value: R) -> i64 { value.ready() }
fn main() -> i64 { ready(Wrap { value: 7 }) + ready(Wrap { value: true }) }
",
    );
    let lowered = lower_module(&hir, &checked);
    assert!(
        lowered
            .callable_statuses
            .iter()
            .all(|(_, status)| !matches!(status, SirLoweringStatus::Failed { .. })),
        "{:?}",
        lowered.callable_statuses
    );
    assert!(verify_module(&lowered.module).is_empty());
}

#[test]
fn generic_trait_method_requires_its_checked_instantiation() {
    let source = r"trait Identity {
    fn keep<U>(self, consume value: U) -> U;
}

type Holder {
    value: i64;
}

impl Identity for Holder {
    fn keep<U>(self, consume value: U) -> U {
        value
    }
}

fn via<T: Identity>(item: T) -> i64 {
    item.keep(42)
}

fn main() -> i64 {
    via(Holder { value: 0 })
}
";
    let (hir, checked) = checked_hir(source);
    let valid = lower_module(&hir, &checked);
    assert!(
        valid
            .callable_statuses
            .iter()
            .all(|(_, status)| !matches!(status, SirLoweringStatus::Failed { .. })),
        "{:?}",
        valid.callable_statuses
    );
    assert!(verify_module(&valid.module).is_empty());

    let site = hir
        .items
        .iter()
        .find_map(|item| match item {
            HirItem::Function(function) if function.name == "via" => {
                Some(function.body.tail.as_ref().expect("bound call").site)
            }
            _ => None,
        })
        .expect("generic caller");

    // The argument value and result still identify i64, but downstream stages
    // must not reconstruct a missing or malformed checker instantiation.
    for replacement in [None, Some(vec![ResolvedTy::I64, ResolvedTy::String])] {
        let mut broken = hir.clone();
        if let Some(arguments) = replacement {
            broken.call_site_type_args.insert(site, arguments);
        } else {
            assert!(broken.call_site_type_args.remove(&site).is_some());
        }
        let lowered = lower_module(&broken, &checked);
        assert!(
            lowered.callable_statuses.iter().any(|(_, status)| matches!(
                status,
                SirLoweringStatus::Failed { reason, .. }
                    if reason.to_string().contains("requires 1 checker-resolved method type argument(s)")
            )),
            "{:?}",
            lowered.callable_statuses
        );
    }
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(16))]
    #[test]
    fn partial_impl_order_preserves_selection(order in Just(vec![0, 1, 2]).prop_shuffle()) {
        let rows = [
            r#"impl Show for Pair<i64, bool> { fn show(self) -> string { "int-first" } }"#,
            r#"impl<T: Copy> Show for Pair<string, T> { fn show(self) -> string { "str-first" } }"#,
            r#"impl<T: Clone> Show for Pair<bool, T> { fn show(self) -> string { "bool-first" } }"#,
        ];
        let mut source = String::from(concat!(
            "trait Show { fn show(self) -> string; }\n",
            "type Pair<A, B> { first: A; second: B; }\n",
        ));
        for row in order {
            source.push_str(rows[row]);
            source.push('\n');
        }
        source.push_str(r#"
fn via<T: Show>(value: T) -> string { value.show() }
fn int_first(value: Pair<i64, bool>) -> string { value.show() }
fn str_first(value: Pair<string, i64>) -> string { value.show() }
fn bool_first(value: Pair<bool, i64>) -> string { value.show() }

fn main() {
    let i = Pair { first: 7, second: true };
    let s = Pair { first: "left", second: 9 };
    let b = Pair { first: true, second: 11 };
    println(int_first(i));
    println(str_first(s));
    println(bool_first(b));
    println(via(i));
    println(via(s));
    println(via(b));
}
"#);
        let (hir, checked) = checked_hir(&source);
        let lowered = lower_module(&hir, &checked);
        let module = &lowered.module;
        let errors = verify_module(module);
        prop_assert!(errors.is_empty(), "{errors:?}");
        let trait_id = checked.defs.lookup_path("Show").expect("trait");
        let method = checked.defs.lookup_path("Show::show").expect("trait slot");
        let via = checked.defs.lookup_path("via").expect("generic caller");
        for (caller, expected_args) in [
            ("int_first", vec![]),
            ("str_first", vec![ResolvedTy::I64]),
            ("bool_first", vec![ResolvedTy::I64]),
        ] {
            let direct = hir.items.iter().find_map(|item| match item {
                HirItem::Function(function) if function.name == caller => Some(function),
                _ => None,
            }).expect("direct caller");
            let receiver = &direct.params[0].ty;
            let selection = checked.type_fact_context
                .select_trait_method(trait_id, method, receiver, &[])
                .expect("one applicable implementation");
            prop_assert_eq!(&selection.impl_arguments, &expected_args);
            let target = CallTarget::ImplMethod(selection.declaration);
            let call = direct.body.tail.as_ref().expect("direct call");
            let span = &hir.checked_sites[&call.site];
            let Some(hew_types::MethodCallRewrite::RewriteToFunction { target: checked_target, .. }) =
                checked.method_call_rewrites.get(span)
            else {
                return Err(TestCaseError::fail("expected a selected checker method"));
            };
            prop_assert_eq!(checked_target, &target);
            let hew_hir::HirExprKind::Call { target: hir_target, .. } = &call.kind else {
                return Err(TestCaseError::fail("expected direct HIR call"));
            };
            prop_assert_eq!(hir_target, &target);

            let instance = module.callables.iter().find(|callable| {
                callable.declaration == via && matches!(&callable.instance,
                    CallableInstance::Generic(key) if key.type_args == [receiver.clone()])
            }).expect("concrete generic caller");
            let function = module.functions.iter().find(|function| function.callable == instance.id)
                .expect("generic caller lowered successfully");
            let callee = function.blocks.iter().find_map(|block| match &block.terminator {
                SemTerminator::Call { callee, .. } => Some(&module.callables[callee.0 as usize]),
                _ => None,
            }).expect("selected SIR call");
            prop_assert_eq!(callee.declaration, selection.declaration);
            match &callee.instance {
                CallableInstance::Monomorphic => prop_assert!(expected_args.is_empty()),
                CallableInstance::Generic(key) => prop_assert_eq!(&key.type_args, &expected_args),
                _ => return Err(TestCaseError::fail("unexpected impl callable kind")),
            }
        }
    }
}

#[test]
fn applied_trait_default_bodies_keep_their_impl_identity() {
    let (hir, checked) = checked_hir(
        r"trait Tag<T> { fn tag(self) -> i64 { 7 } }
type Token {}
impl Tag<i64> for Token {}
impl Tag<bool> for Token {}
fn with_int<T: Tag<i64>>(token: T) -> i64 { token.tag() }
fn with_bool<T: Tag<bool>>(token: T) -> i64 { token.tag() }
fn main() { println(with_int(Token {})); println(with_bool(Token {})); }
",
    );
    let trait_id = checked.defs.lookup_path("Tag").expect("trait");
    let method_id = checked.defs.lookup_path("Tag::tag").expect("slot");
    let receiver = ResolvedTy::from_ty(&hew_types::Ty::named_in(&checked.defs, "Token", vec![]))
        .expect("concrete receiver");
    let [int, boolean] = [ResolvedTy::I64, ResolvedTy::Bool].map(|argument| {
        checked
            .type_fact_context
            .select_trait_method(trait_id, method_id, &receiver, &[argument])
            .expect("one applied default")
            .declaration
    });
    assert_ne!(int, boolean);
    let lowered = lower_module(&hir, &checked);
    assert!(verify_module(&lowered.module).is_empty());
    assert!(
        lowered
            .callable_statuses
            .iter()
            .all(|(_, status)| !matches!(status, SirLoweringStatus::Failed { .. })),
        "{:?}",
        lowered.callable_statuses
    );
    for declaration in [int, boolean] {
        assert!(lowered
            .module
            .functions
            .iter()
            .any(|function| function.declaration == declaration));
    }
}
