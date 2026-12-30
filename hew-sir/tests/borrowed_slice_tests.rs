use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_sir::{lower_module, verify_module, SemModule, SemTerminator};
use hew_types::{module_registry::ModuleRegistry, Checker, RuntimeCallFamily};

fn lower_source(source: &str) -> SemModule {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
    let facts = checker.check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "{:?}", facts.errors);
    let hir = lower_program_host_target(&parsed.program, &facts, &ResolutionCtx);
    assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
    let lowered = lower_module(&hir.module, &facts);
    assert!(
        lowered
            .callable_statuses
            .iter()
            .all(|(_, status)| !matches!(status, hew_sir::SirLoweringStatus::Failed { .. })),
        "{:?}",
        lowered.callable_statuses
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "{:?}",
        verify_module(&lowered.module)
    );
    lowered.module
}

fn runtime_families_in(module: &SemModule, fn_name: &str) -> Vec<RuntimeCallFamily> {
    let function = module
        .functions
        .iter()
        .find(|f| {
            let path = module.defs.path(f.declaration);
            path == fn_name || path.ends_with(&format!(".{fn_name}"))
        })
        .unwrap_or_else(|| panic!("missing function {fn_name}"));
    let mut families = Vec::new();
    for block in &function.blocks {
        if let SemTerminator::RtCall { family, .. } = &block.terminator {
            families.push(*family);
        }
    }
    families
}

#[test]
fn pure_string_slice_tests_borrow_without_copy() {
    let module = lower_source(
        r#"
        const TAG: string = "ab";
        type Boxed { label: string; }

        fn sw_lit(s: string, i: i64) -> bool { s[i..].starts_with("hi") }
        fn sw_const(s: string, i: i64, j: i64) -> bool { s[i..j].starts_with(TAG) }
        fn sw_param(s: string, p: string) -> bool { s[..2].starts_with(p) }
        fn sw_field(s: string, b: Boxed) -> bool { s[..].starts_with(b.label) }
        fn eq_lhs(s: string, i: i64, j: i64, p: string) -> bool { s[i..j] == p }
        fn eq_rhs(s: string, i: i64, p: string) -> bool { p == s[i..] }
        fn ne_lhs(s: string, i: i64) -> bool { s[..i] != "x" }
        fn ne_rhs(s: string, i: i64) -> bool { "x" != s[..=i] }
        fn main() {
            let b = Boxed { label: "ab" };
            let _ = sw_lit("hi", 0);
            let _ = sw_const("ab", 0, 2);
            let _ = sw_param("ab", "a");
            let _ = sw_field("ab", b);
            let _ = eq_lhs("ab", 0, 2, "ab");
            let _ = eq_rhs("ab", 0, "ab");
            let _ = ne_lhs("ab", 1);
            let _ = ne_rhs("ab", 1);
        }
        "#,
    );

    for name in ["sw_lit", "sw_const", "sw_param", "sw_field"] {
        let families = runtime_families_in(&module, name);
        assert!(
            families.contains(&RuntimeCallFamily::StringSliceRangeStartsWith),
            "{name} should emit StringSliceRangeStartsWith: {families:?}"
        );
        assert!(
            !families.contains(&RuntimeCallFamily::StringSliceRange),
            "{name} must not copy the slice: {families:?}"
        );
    }

    for name in ["eq_lhs", "eq_rhs", "ne_lhs", "ne_rhs"] {
        let families = runtime_families_in(&module, name);
        assert!(
            families.contains(&RuntimeCallFamily::StringSliceRangeEquals),
            "{name} should emit StringSliceRangeEquals: {families:?}"
        );
        assert!(
            !families.contains(&RuntimeCallFamily::StringSliceRange),
            "{name} must not copy the slice: {families:?}"
        );
    }
}

#[test]
fn impure_or_non_string_slice_tests_keep_original_lowering() {
    let module = lower_source(
        r#"
        fn make() -> string { "hi" }

        fn sw_call(s: string, i: i64) -> bool { s[i..].starts_with(make()) }
        fn sw_fstring(s: string, i: i64, x: i64) -> bool { s[i..].starts_with(f"{x}") }
        fn sw_block(s: string, i: i64, p: string) -> bool { s[i..].starts_with({ p }) }
        fn eq_call(s: string, i: i64) -> bool { s[i..] == make() }
        fn eq_call_lhs(s: string, i: i64) -> bool { make() == s[i..] }
        fn eq_two_slices(s: string, t: string) -> bool { s[0..2] == t[0..2] }
        fn bytes_slice_eq(b: bytes, other: bytes) -> bool { b[0..1] == other }
        fn main() {
            let b: bytes = bytes [1, 2];
            let _ = sw_call("hi", 0);
            let _ = sw_fstring("1", 0, 1);
            let _ = sw_block("hi", 0, "h");
            let _ = eq_call("hi", 0);
            let _ = eq_call_lhs("hi", 0);
            let _ = eq_two_slices("hi", "hi");
            let _ = bytes_slice_eq(b, b);
        }
        "#,
    );

    for name in [
        "sw_call",
        "sw_fstring",
        "sw_block",
        "eq_call",
        "eq_call_lhs",
        "eq_two_slices",
    ] {
        let families = runtime_families_in(&module, name);
        assert!(
            families.contains(&RuntimeCallFamily::StringSliceRange),
            "{name} must keep StringSliceRange copy: {families:?}"
        );
        assert!(
            !families.contains(&RuntimeCallFamily::StringSliceRangeStartsWith)
                && !families.contains(&RuntimeCallFamily::StringSliceRangeEquals),
            "{name} must not borrow across impure operand: {families:?}"
        );
    }

    let bytes_families = runtime_families_in(&module, "bytes_slice_eq");
    assert!(
        !bytes_families.contains(&RuntimeCallFamily::StringSliceRangeEquals),
        "bytes slice must never use StringSliceRangeEquals: {bytes_families:?}"
    );
}
