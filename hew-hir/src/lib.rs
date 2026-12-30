//! HIR is the first IR layer after parsing. It gives every binding and
//! value-bearing expression a stable identity before ownership SIR makes
//! value-model decisions.

pub mod builtin_type_classes;
pub mod diagnostic;
pub mod dispatch;
pub mod dump;
pub mod ids;
pub mod intent;
pub mod lower;
pub mod mono;
pub mod monomorph;
pub mod node;
pub mod stdlib_catalog;
pub mod symbol;
pub mod test_entry;
pub mod value_class;
pub mod verify;

pub use diagnostic::{HirDiagnostic, HirDiagnosticKind, HirDiagnosticSeverity, ImportedItemKind};
pub use dump::dump_hir;
pub use hew_types::error::DiagChannel;
pub use hew_types::stdlib_authority;
pub use ids::{BindingId, HirNodeId, ItemId, ResolvedRef, ScopeId, SiteId};
pub use intent::IntentKind;
#[cfg(any(test, feature = "internal-test-hooks"))]
pub use lower::run_call_shape_gates_for_test;
pub use lower::{lower_program, lower_program_host_target, LowerOutput, ResolutionCtx, TargetArch};
pub use mono::{
    mangle_instantiation, sanitize_for_symbol, ConstValue as MonoConstValue, SymbolClass,
};
pub use monomorph::{
    compiler_record_layout_key, layout_key_for_named, mangle, mangle_layout_key,
    mangle_resolved_ty, shorten_named_arg_qualifiers, substitute_type_params,
    synthetic_cursor_layout_key,
};
pub use node::{
    BindingOrigin, ExternProvenance, HirActorDecl, HirActorInit, HirActorMethod, HirActorReceiveFn,
    HirActorStateGuard, HirBinaryResult, HirBinaryStep, HirBinding, HirBlock, HirCaptureKind,
    HirClosureCapture, HirCompoundOp, HirConst, HirDestructureField, HirDestructureSelector,
    HirExpr, HirExprKind, HirExternFn, HirExternParamSite, HirField, HirFn, HirGenCapture,
    HirInterpolationSegment, HirItem, HirLambdaCapture, HirLifecycleHook, HirLifecycleHookKind,
    HirLiteral, HirLiteralTest, HirMatchArm, HirMatchArmBinding, HirMatchArmPredicate, HirModule,
    HirPatternScopes, HirPayloadPredicate, HirPayloadVariantPredicate, HirRangeAdapter,
    HirRecordDecl, HirRegexLiteral, HirRestartPolicy, HirSelect, HirSelectArm, HirSelectArmKind,
    HirSelectionOrder, HirSessionBinding, HirSessionEntry, HirStmt, HirStmtKind,
    HirSupervisorChild, HirSupervisorDecl, HirSupervisorStrategy, HirTaskScopeResult, HirTypeDecl,
    HirTypeDeclKind, HirVarSelfMethodTarget, HirVariant, HirVariantKind, StaticTraitSelf,
    WhereOrigin,
};
pub use value_class::{
    contains_named_type, lookup_type_marker, lookup_type_marker_for_ty, named_type_components,
    named_type_names, LifecycleRegistry, NamedTypeComponent, OpaqueResourceLifecycle,
    ResourceMarker, ResourceRecordLifecycle, TypeClassTable,
};
pub use verify::{
    analyze_hir, verify_hir, HirAnalysis, HirScopeExtent, HirSiteSource, HirSourceFacts,
};

/// Convert a dotted module-qualified name to a native-object-safe symbol.
///
/// Dots in LLVM IR identifiers are legal (emitted as quoted globals,
/// e.g. `@"greeting.hello"`), but dots in native object-file symbol
/// names are problematic on macOS and Linux linkers.  This helper
/// replaces every `.` separator with `$` so the symbol is safe on all
/// supported targets. Empty path segments and literal percent signs are escaped
/// so parent-relative imports cannot produce the `$$` generic argument separator.
///
/// Used symmetrically in HIR fn-registry keying, HIR fn-body emission,
/// MIR `module_fn_names` collection, and codegen `declare_function`.
/// All three call sites must use this function — drift between sites
/// produces wrong-code: the call target and the definition diverge.
///
/// Examples
/// --------
/// ```
/// use hew_hir::mangle_dotted_name;
/// assert_eq!(mangle_dotted_name("greeting.hello"), "greeting$hello");
/// assert_eq!(mangle_dotted_name("hello"),          "hello");
/// ```
#[must_use]
pub fn mangle_dotted_name(name: &str) -> String {
    if !name.contains('.') {
        return name.to_owned();
    }
    name.split('.')
        .map(|segment| {
            if segment.is_empty() {
                "%00".to_owned()
            } else {
                segment.replace('%', "%25")
            }
        })
        .collect::<Vec<_>>()
        .join("$")
}
