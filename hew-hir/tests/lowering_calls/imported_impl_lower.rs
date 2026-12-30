//! Tests for HIR lowering of `impl` blocks declared in imported modules.
//!
//! Covers three properties:
//!
//! 1. **Positive**: an imported module's `impl` block whose method bodies and
//!    signatures resolve in the imported context is registered in the pre-pass
//!    and its methods are emitted as `HirItem::Function` entries in the lowered
//!    module.
//!
//! 2. **Private-helper closure**: when a method body calls a private (non-pub)
//!    function from the same module, that helper is pulled into the imported
//!    private-fn closure (impl-method bodies seed the closure alongside pub-fn
//!    bodies), so the method *is* emitted and resolves the helper — e.g.
//!    `net.set_read_timeout` calling `net_result_from_status`.
//!
//! 3. **Lexical/overload calls**: fn-typed parameters and source builtin names
//!    resolved by overload lowering are admitted without weakening the general
//!    bare-call gate.
//!
//! 4. **Skip on genuinely-unresolvable call**: when a method body calls a bare
//!    name that resolves in neither `fn_registry`, the same-module rewrite map,
//!    the builtin variant-ctor set, a fn-typed parameter, nor the overload
//!    builtin set, the method is *skipped* — not emitted — and the module still
//!    imports cleanly (no module-level hard error). An actual call to the
//!    skipped method fails closed downstream.

use hew_hir::{HirDiagnosticKind, HirItem};
use hew_parser::ast::{Item, Program};
use hew_parser::module::{Module, ModuleGraph, ModulePath};

use crate::support;

#[test]
fn imported_associated_paths_lower_through_canonical_impl_owner() {
    let imported_src = r"pub type Box<T> {
    value: T;
}

impl<T> Box<T> {
    pub fn make(value: T) -> Box<T> {
        Box<T> { value: value }
    }
}
";
    for root_src in [
        r"
import m.{ Box };
fn main() -> i64 {
    let inferred: Box<i64> = Box.make(41);
    let explicit: Box<i64> = Box<i64>.make(1);
    inferred.value + explicit.value
}
",
        r"
import m;
fn main() -> i64 {
    let inferred: m.Box<i64> = m.Box.make(41);
    let explicit: m.Box<i64> = m.Box<i64>.make(1);
    inferred.value + explicit.value
}
",
    ] {
        let program =
            support::checker_pipeline::program_with_imported_module(imported_src, root_src);
        let output = support::checker_pipeline::lower_through_checker_from_program(&program);
        assert!(
            output.diagnostics.is_empty(),
            "imported associated paths must lower through the canonical impl: {:#?}",
            output.diagnostics
        );
    }
}

#[test]
fn imported_dotted_struct_variants_lower_through_canonical_owner() {
    let imported_src = r"pub enum Choice {
    Named { value: i64;  }
}
";
    for root_src in [
        r"
import m.{ Choice };
fn value() -> Choice { Choice.Named { value: 7 } } fn main() {}
",
        r"
import m;
fn value() -> m.Choice { m.Choice.Named { value: 7 } } fn main() {}
",
    ] {
        let program =
            support::checker_pipeline::program_with_imported_module(imported_src, root_src);
        let output = support::checker_pipeline::lower_through_checker_from_program(&program);
        assert!(
            output.diagnostics.is_empty(),
            "imported dotted struct variants must lower canonically: {:#?}",
            output.diagnostics
        );
    }
}

/// Build a `Program` whose non-root `shapes` module contains:
///  - `pub type Foo { n: i64; }`
///  - `impl Foo { pub fn bar(f: Foo) -> i64 { f.n } }`
///
/// When `with_private_helper` is `true` a private `fn helper(n: i64) -> i64`
/// is added and `bar`'s body is rewritten to call it:
///  - `fn helper(n: i64) -> i64 { n }`
///  - `impl Foo { pub fn bar(f: Foo) -> i64 { helper(f.n) } }`
fn build_imported_impl_program(with_private_helper: bool) -> Program {
    build_imported_impl_program_src(if with_private_helper {
        r"pub type Foo {
    n: i64;
}

fn helper(n: i64) -> i64 {
    n
}

impl Foo {
    pub fn bar(self) -> i64 {
        helper(self.n)
    }
}
"
    } else {
        r"pub type Foo {
    n: i64;
}

impl Foo {
    pub fn bar(self) -> i64 {
        self.n
    }
}
"
    })
}

/// Build a `Program` from a custom `shapes`-module source plus a fixed root
/// that constructs `Foo { n: 42 }` so the imported `Foo` type is exercised.
fn build_imported_impl_program_src(imported_src: &str) -> Program {
    let root_src = r"
import shapes;

fn main() -> i64 {
    var f = shapes.Foo { n: 42 };
    f.n
}
";
    build_imported_module_program_src(imported_src, root_src)
}

fn build_imported_module_program_src(imported_src: &str, root_src: &str) -> Program {
    let imported = hew_parser::parse(imported_src);
    assert!(
        imported.errors.is_empty(),
        "imported parse errors: {:?}",
        imported.errors
    );
    let mut root = hew_parser::parse(root_src);
    assert!(
        root.errors.is_empty(),
        "root parse errors: {:?}",
        root.errors
    );

    let imported_id = ModulePath::new(["shapes"]);
    let root_id = ModulePath::root();

    let imported_items: Vec<_> = imported
        .program
        .items
        .iter()
        .filter(|(item, _)| !matches!(item, Item::Import(_)))
        .cloned()
        .collect();
    for (item, _) in &mut root.program.items {
        if let Item::Import(import) = item {
            import.resolved_items = Some(imported_items.clone().into());
        }
    }

    let imported_module = Module {
        id: imported_id.clone(),
        items: imported_items.into(),
        imports: Vec::new(),
        source_paths: Vec::new(),
        doc: None,
    };
    let root_module = Module {
        id: root_id.clone(),
        items: root.program.items.clone().into(),
        imports: Vec::new(),
        source_paths: Vec::new(),
        doc: None,
    };

    let mut graph = ModuleGraph::new(root_id.clone());
    graph.add_module(imported_module).expect("add imported");
    graph.add_module(root_module).expect("add root");
    graph.topo_order = vec![imported_id, root_id];

    Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: root.program.items,
        module_graph: Some(graph),
        ..root.program
    }
}

#[test]
fn imported_private_struct_typedecl_is_registered_and_emitted() {
    // Regression for std::net::tls: imported modules may keep FFI-result
    // records private, while their emitted private helpers still field-access
    // those records. The MIR boundary needs the private record TypeDecl so its
    // field order is available downstream.
    let imported_src = r"type FfiResult {
    status: i32;
}

fn lift(raw: FfiResult) -> i64 {
    raw.status as i64
}

pub fn status() -> i64 {
    lift(FfiResult { status: 7 })
}
";
    let root_src = r"
fn main() -> i64 {
    0
}
";
    let program = build_imported_module_program_src(imported_src, root_src);
    let output = support::checker_pipeline::lower_through_checker_from_program(&program);

    let ffi_result = output.module.items.iter().find_map(|item| {
        if let HirItem::TypeDecl(td) = item {
            (td.name == "FfiResult").then_some(td)
        } else {
            None
        }
    });
    let ffi_result =
        ffi_result.expect("expected private imported `FfiResult` TypeDecl to be emitted");
    assert_eq!(
        ffi_result
            .fields
            .iter()
            .map(|field| field.name.as_str())
            .collect::<Vec<_>>(),
        vec!["status"],
        "private imported `FfiResult` must carry its field order"
    );

    let lift_emitted = output
        .module
        .items
        .iter()
        .any(|item| matches!(item, HirItem::Function(f) if f.name.ends_with("lift")));
    assert!(
        lift_emitted,
        "expected private helper using `FfiResult.status` to be emitted"
    );

    let result = output.into_result();
    assert!(
        result.is_ok(),
        "private imported record field access must lower cleanly. Got: {:#?}",
        result.err()
    );
}

#[test]
fn unused_imported_private_struct_typedecl_is_harmlessly_emitted() {
    // The chosen scope mirrors public imported records: all private imported
    // struct TypeDecls are emitted, even when no emitted body references them.
    let imported_src = r"type UnusedPrivate {
    status: i32;
}

pub fn ping() -> i64 {
    1
}
";
    let root_src = r"
fn main() -> i64 {
    0
}
";
    let program = build_imported_module_program_src(imported_src, root_src);
    let output = support::checker_pipeline::lower_through_checker_from_program(&program);

    let unused_emitted = output
        .module
        .items
        .iter()
        .any(|item| matches!(item, HirItem::TypeDecl(td) if td.name == "UnusedPrivate"));
    assert!(
        unused_emitted,
        "expected unused private imported struct TypeDecl to be emitted harmlessly"
    );

    let result = output.into_result();
    assert!(
        result.is_ok(),
        "unused private imported struct TypeDecl must not introduce diagnostics. Got: {:#?}",
        result.err()
    );
}

#[test]
fn imported_private_generic_struct_typedecl_retains_its_declaration() {
    let imported_src = r"type PrivateBox<T> {
    value: T;
}

pub fn ping() -> i64 {
    1
}
";
    let root_src = r"
fn main() -> i64 {
    0
}
";
    let program = build_imported_module_program_src(imported_src, root_src);
    let output = support::checker_pipeline::lower_through_checker_from_program(&program);

    let generic_emitted = output
        .module
        .items
        .iter()
        .any(|item| matches!(item, HirItem::TypeDecl(td) if td.name == "PrivateBox"));
    assert!(
        generic_emitted,
        "private generic declarations must retain their ordinary layout and lifecycle authority"
    );

    let result = output.into_result();
    assert!(
        result.is_ok(),
        "emitting a private imported generic struct TypeDecl must remain clean. Got: {:#?}",
        result.err()
    );
}

#[test]
fn imported_impl_methods_registered_and_emitted() {
    let program = build_imported_impl_program(false);
    let output = support::checker_pipeline::lower_through_checker_from_program(&program);

    // No imported-body private-helper diagnostic should be emitted.
    let blocked: Vec<_> = output
        .diagnostics
        .iter()
        .filter(|d| {
            matches!(
                d.kind,
                HirDiagnosticKind::ImportedBodyMissingPrivateHelper { .. }
            )
        })
        .collect();
    assert!(
        blocked.is_empty(),
        "expected no ImportedBodyMissingPrivateHelper diagnostics; got: {blocked:?}"
    );

    // The emitted method keeps its full imported declaration owner.  A bare
    // `Foo::bar` would collapse same-leaf types from different packages.
    let bar_emitted = output
        .module
        .items
        .iter()
        .any(|item| matches!(item, HirItem::Function(f) if f.name == "shapes.Foo::bar"));
    assert!(
        bar_emitted,
        "expected `HirItem::Function` with canonical name \"shapes.Foo::bar\" in lowered module items; \
         got: {:#?}",
        output
            .module
            .items
            .iter()
            .filter_map(|i| if let HirItem::Function(f) = i {
                Some(&f.name)
            } else {
                None
            })
            .collect::<Vec<_>>()
    );
    assert!(
        !output
            .module
            .items
            .iter()
            .any(|item| matches!(item, HirItem::Function(f) if f.name == "Foo::bar")),
        "imported impl method must not be emitted under a leaf-only owner"
    );
}

#[test]
fn imported_opaque_impl_keeps_resolved_self_identity_and_bare_symbol() {
    // An imported opaque type must preserve its module-qualified identity in
    // `HirImplBlock` and its method symbol. MIR uses the former to distinguish
    // a named receiver from an associated function's ordinary first argument.
    let imported_src = r"
#[opaque]
pub type Handle {
}

trait Touch {
    fn touch(self) -> Handle;
}

impl Touch for Handle {
    fn touch(self) -> Handle {
        self
    }
}
";
    let root_src = r"
fn main() -> i64 {
    0
}
";
    let program = build_imported_module_program_src(imported_src, root_src);
    let output = support::checker_pipeline::lower_through_checker_from_program(&program);

    let impl_block = output
        .module
        .items
        .iter()
        .find_map(|item| match item {
            HirItem::Impl(block) if block.trait_name.as_deref() == Some("Touch") => Some(block),
            _ => None,
        })
        .expect("expected imported opaque `Touch for Handle` impl metadata");
    assert_eq!(impl_block.self_type_name, "shapes.Handle");
    let method = output.module.items.iter().find_map(|item| match item {
        HirItem::Function(function) if Some(&function.id) == impl_block.method_item_ids.first() => {
            Some(function)
        }
        _ => None,
    });
    assert_eq!(
        method.map(|function| function.name.as_str()),
        Some("shapes.Handle::touch")
    );
    assert_eq!(
        method.map(|function| function.declaration),
        impl_block.method_ids[0]
    );

    let result = output.into_result();
    assert!(
        result.is_ok(),
        "imported opaque impl must lower cleanly. Got: {:#?}",
        result.err()
    );
}

#[test]
fn imported_impl_body_using_ok_err_ctor_is_not_skipped() {
    // A method whose body constructs `Ok(..)` / `Err(..)` must NOT be skipped:
    // the variant constructors resolve through `machine_ctor_registry`, not
    // `fn_registry`, so they are not "unresolvable" bare calls. Regression for
    // the over-aggressive body-unresolvable gate that dropped every ADT-
    // returning imported impl method (e.g. `Conn::try_send`, `Url::port`).
    let imported_src = "pub type Foo {\n    n: i64;\n}\n\nimpl Foo {\n    pub fn try_get(self) -> Result<i64, string> {\n        if self.n < 0 {\n            .Err(\"negative\")\n        } else {\n            .Ok(self.n)\n        }\n    }\n}\n";
    let program = build_imported_impl_program_src(imported_src);
    let output = support::checker_pipeline::lower_through_checker_from_program(&program);

    let try_get_emitted = output
        .module
        .items
        .iter()
        .any(|item| matches!(item, HirItem::Function(f) if f.name == "shapes.Foo::try_get"));
    assert!(
        try_get_emitted,
        "expected `shapes.Foo::try_get` to be emitted (not skipped) even though its body \
         constructs `Ok(..)`/`Err(..)`; got: {:#?}",
        output
            .module
            .items
            .iter()
            .filter_map(|i| if let HirItem::Function(f) = i {
                Some(&f.name)
            } else {
                None
            })
            .collect::<Vec<_>>()
    );
}

#[test]
fn imported_impl_body_calling_fn_typed_parameter_is_emitted() {
    let imported_src = r"pub type Foo {
    n: i64;
}

impl Foo {
    pub fn apply(self, callback: fn()) {
        callback();
    }
}
";
    let program = build_imported_impl_program_src(imported_src);
    let output = support::checker_pipeline::lower_through_checker_from_program(&program);

    let apply_emitted = output
        .module
        .items
        .iter()
        .any(|item| matches!(item, HirItem::Function(f) if f.name == "shapes.Foo::apply"));
    assert!(
        apply_emitted,
        "expected `shapes.Foo::apply` to be emitted: `callback` is a lexically-bound \
         fn-typed parameter, not an unresolved global call"
    );

    let result = output.into_result();
    assert!(
        result.is_ok(),
        "imported impl method calling a fn-typed parameter must lower cleanly. Got: {:#?}",
        result.err()
    );
}

#[test]
fn imported_impl_body_calling_overloaded_source_builtin_is_emitted() {
    let imported_src = r"pub type Foo {
    n: i64;
}

impl Foo {
    pub fn report(self) {
        println(self.n);
    }
}
";
    let program = build_imported_impl_program_src(imported_src);
    let output = support::checker_pipeline::lower_through_checker_from_program(&program);

    let report_emitted = output
        .module
        .items
        .iter()
        .any(|item| matches!(item, HirItem::Function(f) if f.name == "shapes.Foo::report"));
    assert!(
        report_emitted,
        "expected `shapes.Foo::report` to be emitted: `println` is a source builtin \
         resolved to a concrete catalog entry during overload lowering"
    );

    let result = output.into_result();
    assert!(
        result.is_ok(),
        "imported impl method calling an overloaded source builtin must lower cleanly. Got: {:#?}",
        result.err()
    );
}

#[test]
fn imported_impl_signature_returning_same_module_record_is_emitted() {
    // Regression for the imported-impl signature gate used by
    // std::text::regex: methods such as `Pattern::captures` return a public
    // record declared in the same imported module (`CaptureMatches`). Once the
    // imported-module pre-pass has registered that record, the method signature
    // is resolvable at the MIR boundary and must not be skipped.
    let imported_src = r"pub type Foo {
    n: i64;
}

pub type CaptureMatches {
    groups: Vec<string>;
    group_count: i64;
}

impl Foo {
    pub fn captures(self) -> CaptureMatches {
        CaptureMatches { groups: Vec<string>.new(), group_count: self.n }
    }
}
";
    let program = build_imported_impl_program_src(imported_src);
    let output = support::checker_pipeline::lower_through_checker_from_program(&program);

    let captures_emitted = output
        .module
        .items
        .iter()
        .any(|item| matches!(item, HirItem::Function(f) if f.name == "shapes.Foo::captures"));
    assert!(
        captures_emitted,
        "expected `shapes.Foo::captures` to be emitted: its return type is a public \
         same-module record registered by the imported-module pre-pass; got: {:#?}",
        output
            .module
            .items
            .iter()
            .filter_map(|i| if let HirItem::Function(f) = i {
                Some(&f.name)
            } else {
                None
            })
            .collect::<Vec<_>>()
    );

    let capture_matches_emitted = output
        .module
        .items
        .iter()
        .any(|item| matches!(item, HirItem::TypeDecl(td) if td.name == "CaptureMatches"));
    assert!(
        capture_matches_emitted,
        "expected imported same-module record `CaptureMatches` to be emitted"
    );

    let result = output.into_result();
    assert!(
        result.is_ok(),
        "imported impl method returning a same-module registered record must \
         compile cleanly. Got: {:#?}",
        result.err()
    );
}

#[test]
fn imported_impl_body_calling_private_helper_is_emitted_via_closure() {
    // A method body that calls a private same-module helper is now lowered: the
    // helper is pulled into the imported private-fn closure because impl-method
    // bodies seed the closure (alongside pub-fn bodies). `Foo::bar` calling
    // private `helper` must therefore be EMITTED, not skipped. This is the
    // imported-impl-method analogue of the free-fn private-helper closure, and
    // is what lets `net.set_read_timeout` reach `net_result_from_status`.
    let program = build_imported_impl_program(true);
    let output = support::checker_pipeline::lower_through_checker_from_program(&program);

    let bar_emitted = output
        .module
        .items
        .iter()
        .any(|item| matches!(item, HirItem::Function(f) if f.name == "shapes.Foo::bar"));
    assert!(
        bar_emitted,
        "expected `shapes.Foo::bar` to be emitted: its private same-module helper is \
         reachable through the impl-method private-fn closure; got: {:#?}",
        output
            .module
            .items
            .iter()
            .filter_map(|i| if let HirItem::Function(f) = i {
                Some(&f.name)
            } else {
                None
            })
            .collect::<Vec<_>>()
    );

    // The private helper itself must also be emitted under its qualified name so
    // the method body's call resolves.
    let helper_emitted = output
        .module
        .items
        .iter()
        .any(|item| matches!(item, HirItem::Function(f) if f.name == "shapes$helper"));
    assert!(
        helper_emitted,
        "expected the private `helper` to be emitted as `shapes$helper` so `shapes.Foo::bar` \
         resolves it; got: {:#?}",
        output
            .module
            .items
            .iter()
            .filter_map(|i| if let HirItem::Function(f) = i {
                Some(&f.name)
            } else {
                None
            })
            .collect::<Vec<_>>()
    );

    let result = output.into_result();
    assert!(
        result.is_ok(),
        "importing a module whose impl method calls a reachable private helper \
         must compile cleanly. Got: {:#?}",
        result.err()
    );
}

#[test]
fn imported_impl_body_with_unresolvable_call_is_skipped_without_module_error() {
    // Negative guard: a method whose body calls a bare name that is NOT a
    // same-module fn, NOT in the rewrite map, and NOT a builtin variant ctor is
    // genuinely unresolvable cross-module and must still be skipped — not
    // emitted — and importing the module must not raise a module-level error.
    let imported_src = r"pub type Foo {
    n: i64;
}

impl Foo {
    pub fn bar(self) -> i64 {
        nonexistent_fn(self.n)
    }
}
";
    let program = build_imported_impl_program_src(imported_src);
    let output = support::checker_pipeline::lower_through_checker_from_program(&program);

    let bar_emitted = output
        .module
        .items
        .iter()
        .any(|item| matches!(item, HirItem::Function(f) if f.name == "Foo::bar"));
    assert!(
        !bar_emitted,
        "expected `Foo::bar` to be skipped when its body calls a genuinely \
         unresolvable bare name; but it was found in lowered items"
    );

    let blocked: Vec<_> = output
        .diagnostics
        .iter()
        .filter(|d| {
            matches!(
                d.kind,
                HirDiagnosticKind::ImportedBodyMissingPrivateHelper { .. }
            )
        })
        .collect();
    assert!(
        blocked.is_empty(),
        "skipping an unresolvable-call imported impl method must not emit a \
         module-level diagnostic; got: {blocked:?}"
    );
}

#[test]
fn called_imported_impl_body_with_unresolvable_call_fails_closed() {
    let imported_src = r"pub type Foo {
    n: i64;
}

impl Foo {
    pub fn bar(self) -> i64 {
        nonexistent_fn(self.n)
    }
}
";
    let root_src = r"
import shapes;

fn main() -> i64 {
    let f = shapes.Foo { n: 42 };
    f.bar()
}
";
    let program = build_imported_module_program_src(imported_src, root_src);
    let output = support::checker_pipeline::lower_through_checker_from_program(&program);

    let diagnostic = output
        .diagnostics
        .iter()
        .find(|diagnostic| {
            matches!(
                &diagnostic.kind,
                HirDiagnosticKind::CallableUnsupportedInMir { name }
                    if name == "shapes.Foo::<impl inherent for shapes.Foo>::bar"
            )
        })
        .unwrap_or_else(|| {
            panic!(
                "calling a skipped imported impl method must fail closed with \
                CallableUnsupportedInMir for the canonical `shapes.Foo` declaration; got: {:#?}",
                output.diagnostics
            )
        });
    assert!(
        diagnostic
            .note
            .contains("implementation declaration whose HIR body was not registered"),
        "fail-closed diagnostic must explain the missing registered implementation body: {diagnostic:?}"
    );
    let errors = output
        .into_result()
        .expect_err("CallableUnsupportedInMir must fail LowerOutput::into_result()");
    assert!(
        errors.iter().any(|diagnostic| {
            matches!(
                &diagnostic.kind,
                HirDiagnosticKind::CallableUnsupportedInMir { name }
                    if name == "shapes.Foo::<impl inherent for shapes.Foo>::bar"
            )
        }),
        "fatal error set must retain CallableUnsupportedInMir: {errors:#?}"
    );
}

#[test]
fn foreign_and_aliased_impl_targets_use_canonical_declaration_owner() {
    let imported_src = r"pub type Foo {
    n: i64;
}
";
    for root_src in [
        r#"import shapes;

trait Tagged {
    fn tag(self) -> string;
}

impl Tagged for shapes.Foo {
    fn tag(self) -> string { "foo" }
}

fn read_tag(f: shapes.Foo) -> string {
    f.tag()
}

fn main() {}
"#,
        r#"import shapes as s;

trait Tagged {
    fn tag(self) -> string;
}

impl Tagged for s.Foo {
    fn tag(self) -> string { "foo" }
}

fn read_tag(f: s.Foo) -> string {
    f.tag()
}

fn main() {}
"#,
    ] {
        let program = build_imported_module_program_src(imported_src, root_src);
        let mut checker =
            hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(vec![]));
        let tc = checker.check_program(&program);
        assert!(tc.errors.is_empty(), "type errors: {:#?}", tc.errors);
        let output = hew_hir::lower_program(
            &program,
            &tc,
            &hew_hir::ResolutionCtx,
            hew_hir::TargetArch::host(),
        );
        assert!(
            output.diagnostics.is_empty(),
            "HIR diagnostics: {:#?}",
            output.diagnostics
        );
        let impl_block = output
            .module
            .items
            .iter()
            .find_map(|item| match item {
                HirItem::Impl(block) if block.trait_name.as_deref() == Some("Tagged") => {
                    Some(block)
                }
                _ => None,
            })
            .expect("HirImplBlock for Tagged must exist");
        assert_eq!(impl_block.self_type_name, "shapes.Foo");
        assert!(
            output.module.items.iter().any(|item| matches!(
                item,
                HirItem::Function(f) if f.name == "shapes.Foo::tag"
            )),
            "expected canonical `shapes.Foo::tag` fn in HIR items: {:#?}",
            output
                .module
                .items
                .iter()
                .filter_map(|i| match i {
                    HirItem::Function(f) => Some(f.name.as_str()),
                    _ => None,
                })
                .collect::<Vec<_>>()
        );
    }
}

#[test]
fn type_alias_impl_target_retains_alias_owner_for_lowering() {
    let output = crate::support::checker_pipeline::lower_through_checker(
        r"trait Ready {
    fn ready(self) -> i64;
}

type PlainItem {}
type ReadyAlias = PlainItem;

impl Ready for ReadyAlias {
    fn ready(self) -> i64 { 42 }
}

fn main() -> i64 { 0 }
",
    );
    assert!(
        output.diagnostics.is_empty(),
        "HIR diagnostics: {:#?}",
        output.diagnostics
    );
    assert!(output.module.items.iter().any(|item| matches!(
        item,
        HirItem::Function(f) if f.name == "ReadyAlias::ready"
    )));
    assert!(output.module.items.iter().any(|item| matches!(
        item,
        HirItem::Impl(block) if block.trait_name.as_deref() == Some("Ready")
    )));
}
