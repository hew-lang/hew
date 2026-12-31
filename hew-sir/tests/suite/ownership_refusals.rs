//! Source ownership refusals belong to concrete SIR bodies.

use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_sir::{LoweredModule, SirOwnershipError, SirSourceRefusal};
use hew_types::{module_registry::ModuleRegistry, Checker};

const TOKEN: &str = r"
    #[resource]
    type Token { id: i64; }
    impl Token { fn close(consume self) {} }
    fn use_token(consume token: Token) -> i64 { token.id }
";

fn lower(source: &str) -> LoweredModule {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:#?}", parsed.errors);
    let facts = Checker::new(ModuleRegistry::new(Vec::new())).check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "{source}\n{:#?}", facts.errors);
    let hir = lower_program_host_target(&parsed.program, &facts, &ResolutionCtx);
    assert!(hir.diagnostics.is_empty(), "{:#?}", hir.diagnostics);
    hew_sir::lower_module_with_roots(&hir.module, &facts, &[]).expect("entry root")
}

fn refusals(lowered: &LoweredModule) -> Vec<SirSourceRefusal> {
    lowered
        .callable_statuses
        .iter()
        .filter_map(|(_, status)| SirSourceRefusal::of_status(status))
        .chain(lowered.unreached_refusals.iter().cloned())
        .collect()
}

fn expect_refusal(source: &str, kind: SirOwnershipError, location: &str) {
    let lowered = lower(source);
    let refusals = refusals(&lowered);
    let [refusal] = refusals.as_slice() else {
        panic!(
            "{source}\nexpected one refusal, got {refusals:#?}\n{}",
            hew_sir::dump_lowering(&lowered)
        );
    };
    assert_eq!(refusal.kind, kind, "{source}\n{refusal:#?}");
    let span = refusal.span.clone().expect("one labelled source span");
    assert!(
        source[span].contains(location),
        "{source}\n{location} must be part of {refusal:#?}"
    );
    assert!(refusal.step.is_none(), "{refusal:#?}");
}

#[test]
fn unreachable_match_if_let_and_for_cannot_consume_loaned_payloads() {
    for body in [
        "fn inspect(opt: Option<Token>) { let _ = match opt { .Some(item) => use_token(item), .None => 0 }; }",
        "type Boxed { opt: Option<Token>; }
         fn inspect(boxed: Boxed) { if let .Some(item) = boxed.opt { use_token(item); } }",
        "fn inspect(items: Vec<Option<Token>>) {
            for opt in items { let _ = match opt { .Some(item) => use_token(item), .None => 0 }; }
         }",
    ] {
        expect_refusal(
            &format!("{TOKEN} {body} fn main() {{}}"),
            SirOwnershipError::ConsumeBorrowed,
            "item",
        );
    }
}

#[test]
fn direct_and_forwarded_affine_instances_are_refused_only_when_demanded() {
    let declarations = format!(
        "{TOKEN}
         fn extract<T>(item: T) -> T {{ item }}
         fn forward<T>(item: T) -> T {{ extract(item) }}"
    );
    for entry in ["fn main() {}", "fn main() { println(forward(42)); }"] {
        let lowered = lower(&format!("{declarations} {entry}"));
        assert!(refusals(&lowered).is_empty(), "{:#?}", refusals(&lowered));
        assert!(hew_sir::verify_module(&lowered.module).is_empty());
    }
    for target in ["extract", "forward"] {
        let source = format!(
            "{declarations} fn main() {{ let item = {target}(Token {{ id: 7 }}); item.close(); }}"
        );
        expect_refusal(&source, SirOwnershipError::ConsumeBorrowed, "item");
    }
}

#[test]
fn reads_and_aliases_preserve_the_owner_before_a_transfer_or_capture() {
    for ownership in ["", "consume "] {
        for reads in 0..=2 {
            for capture in [false, true] {
                let use_item = if capture {
                    "let captured = move || item.id; println(captured());"
                } else {
                    "println(use_token(item));"
                };
                let source = format!(
                    "{TOKEN} fn inspect({ownership}value: Token) {{
                        let item = value; {} {use_item}
                    }}
                    fn main() {{ inspect(Token {{ id: 7 }}); }}",
                    "println(item.id); ".repeat(reads)
                );
                if ownership.is_empty() {
                    expect_refusal(&source, SirOwnershipError::ConsumeBorrowed, "item");
                } else {
                    let lowered = lower(&source);
                    assert!(
                        refusals(&lowered).is_empty(),
                        "{source}\n{}",
                        hew_sir::dump_lowering(&lowered)
                    );
                    assert!(
                        hew_sir::verify_module(&lowered.module).is_empty(),
                        "{source}\n{:#?}",
                        hew_sir::verify_module(&lowered.module)
                    );
                }
            }
        }
    }
}

#[test]
fn a_marked_aggregate_cannot_give_up_one_live_field() {
    for operation in ["let moved = bundle.item;", "use_token(bundle.item);"] {
        let source = format!(
            "{TOKEN} #[resource] type Bundle {{ item: Token; }}
             impl Bundle {{ fn close(consume self) {{}} }}
             fn inspect(consume bundle: Bundle) {{ {operation} }}
             fn main() {{}}"
        );
        expect_refusal(&source, SirOwnershipError::PartialConsume, "bundle.item");
    }
}

#[test]
fn field_accessors_take_only_from_owned_receivers() {
    for body in ["self.item", "let alias = self.item; alias"] {
        let source = format!(
            "{TOKEN} type Bundle {{ item: Token; }}
             impl Bundle {{ fn into_item(self) -> Token {{ {body} }} }}
             fn main() {{}}"
        );
        expect_refusal(&source, SirOwnershipError::ConsumeBorrowed, "self.item");
    }
    let source = format!(
        "{TOKEN} type Bundle {{ item: Token; }}
         impl Bundle {{ fn into_item(consume self) -> Token {{ self.item }} }}
         fn main() {{ let bundle = Bundle {{ item: Token {{ id: 7 }} }}; println(use_token(bundle.into_item())); }}"
    );
    let lowered = lower(&source);
    assert!(refusals(&lowered).is_empty(), "{:#?}", refusals(&lowered));
    assert!(hew_sir::verify_module(&lowered.module).is_empty());
}

#[test]
fn opaque_handle_field_transfer_uses_its_exact_close_identity() {
    let declarations = r#"
        #[opaque]
        type Handle {}
        extern "C" { fn hew_proto_msg_free(consume handle: Handle); }
        type Nested { handle: Handle; }
        #[resource]
        type Owner { nested: Nested; spare: Option<Handle>; }
        impl Owner {
            fn close(consume self) {
                unsafe { hew_proto_msg_free(self.nested.handle); }
                if let .Some(handle) = self.spare { unsafe { hew_proto_msg_free(handle); } }
            }
        }
    "#;
    for (body, location) in [
        (
            "fn test(owner: Owner) -> Handle { owner.nested.handle }",
            "owner.nested.handle",
        ),
        (
            "fn test(owner: Owner) -> Nested { owner.nested }",
            "owner.nested",
        ),
        (
            "fn test(owner: Owner) -> Option<Handle> { owner.spare }",
            "owner.spare",
        ),
        (
            "fn test(owner: Owner) { unsafe { hew_proto_msg_free(owner.nested.handle); } }",
            "owner.nested.handle",
        ),
    ] {
        expect_refusal(
            &format!("{declarations} {body} fn main() {{}}"),
            SirOwnershipError::PartialConsume,
            location,
        );
    }
}

#[test]
fn borrowed_opaque_handle_cannot_escape_through_a_result_or_spawn() {
    let declarations = r"
        #[opaque] type Handle {}
        type Wrapped { h: Handle; }
        actor Keeper { let wrapped: Wrapped; receive fn ping() {} }
    ";
    for body in [
        "fn same(h: Handle) -> Handle { h }",
        "fn transfer(h: Handle) -> Keeper { spawn Keeper { wrapped: Wrapped { h: h } } }",
    ] {
        expect_refusal(
            &format!("{declarations} {body} fn main() {{}}"),
            SirOwnershipError::ConsumeBorrowed,
            "h",
        );
    }
}
