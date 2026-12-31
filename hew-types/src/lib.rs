//! Hew type checker with bidirectional inference.
//!
//! Implements constraint-based type inference with unification,
//! automatic marker trait derivation (Send, Copy),
//! and exhaustive pattern match checking.

pub mod actor_delivery;
pub mod actor_protocol;
pub mod builtin_enums;
pub mod builtin_names;
pub mod builtin_type;
pub mod c_abi;
pub(crate) mod capability_walk;
pub mod check;
pub mod compile_time;
pub mod cycle;
pub mod data_plan;
pub mod data_shape;
pub mod def_table;
pub mod dump;
pub mod env;
pub(crate) mod eq_eligibility;
pub mod error;
pub mod extern_symbol;
pub mod extern_table;
pub mod ffi_contracts;
pub mod jit_symbols;
pub mod lang_items;
mod layered;
pub use layered::LayeredMap;
pub mod lowering_facts;
pub mod mangle;
pub mod method_resolution;
pub mod module_registry;
pub mod pointer_width;
pub mod range_value;
pub mod resolved_ty;
pub mod runtime_call;
pub mod runtime_calling_convention;
pub mod service_contract;
pub mod session;
pub mod stdlib;
pub mod stdlib_authority;
pub mod stdlib_catalog_identity;
pub mod stdlib_loader;
pub mod timing;
pub mod traits;
pub mod ty;
pub mod type_descriptor;
pub mod type_facts;
pub mod unify;
pub mod value_class;
pub mod vec_authority;
mod wasm_capabilities_generated;

mod callable;
pub use callable::{
    CallableFailureDomain, CallableTypeParameter, ClosureCaptureAccess, ClosureCaptureAcquisition,
    ClosureCaptureConsumption,
};

pub use hew_parser::ast::{
    CallableCallMode, CallableCapabilities, CallableParameter, CallableWait, ParameterOwnership,
};

pub use actor_protocol::{
    ActorHandlerDescriptor, ActorHandlerSpec, ActorProtocolDescriptor, ReceiveFailureDisplay,
};
pub use builtin_type::{
    builtin_types, canonical_source_owned_lifecycle_name, has_builtin_associated_item_identity,
    lookup_builtin_type, lookup_source_owned_lifecycle_type, source_owned_lifecycle_owner,
    BuiltinType, BuiltinTypeInfo, SourceOwnedLifecycleOwner, SOURCE_OWNED_LIFECYCLE_OWNERS,
};
#[cfg(feature = "verify-machines")]
pub use check::machine_verification_statistics;
pub use check::{
    builtin_function_names, directive_suppresses, normalize_machine_declarations,
    specialization_bound_violation, trait_qualified_method_call, ActorMethodKind, ActorStateGuard,
    ArithmeticDispatch, ArmResolution, AssignTargetKind, AssignTargetShape, AssociatedTypeSchemas,
    BinderTraitCall, Bound, CallAbiHint, CallTarget, CallableArgumentFlow, CallableCandidate,
    CallableFieldFlow, CheckedForLoop, CheckedForLoopKind, CheckedForMethod, CheckedIteratorLoop,
    Checker, ChildKind, ChildSlot, ChildrenOp, ClosureCaptureFact, ClosureEscapeFact,
    ClosureEscapeKind, ClosureEscapeRule, Codec, CodecDirection, CodecFormat, DynCoercion,
    DynMethodCall, DynReceiver, DynSlot, EntryCallableInstance, EntryDisplayTarget,
    EntryExitAction, EntryExitPlan, EntryIntegerType, ErrorConversion, ExecutionContextReader,
    ExternMethodSignature, FnSig, HashMapMethod, HashSetMethod, ImplDef, ImplId, ImplRegistry,
    IndirectCallCandidates, LintId, LintLevel, LintLevels, LintSources, LiteralTest, LookupError,
    MachineMethodKind, MathGenericOp, MethodCallReceiverKind, MethodCallRewrite, MethodTarget,
    MethodTargetFamily, OpaqueResourceCandidateGraph, OpaqueResourceLifecycleCandidate,
    OpaqueResourceLifecycleConflict, OpaqueResourceLifecycleConflictKind, PatternKind, PatternPlan,
    PayloadBinding, PayloadLiteralPattern, PayloadVariantPattern, PlanField, PlanSub,
    RcIntrinsicOp, ReceiverUpdate, ResolvedCall, ResolvedTraitDefault, ResultReturnKind,
    RuntimeAbi, ScrutineeRead, SlotEffect, SpanKey, SupervisorRestartBudget, TestEntryPlan,
    TraitObjectLayout, TryConversionKind, TryWidthCastLowering, TyPattern, TypeAliasDef,
    TypeCheckOutput, UserComparisonDispatch, VariantConstructorField, VariantConstructorPlan,
    VariantConstructorValue, VariantDef, VariantMatch, VecHigherOrderOp, VecMethod, WidthCastKind,
    WidthCastLowering, WritableIndex,
};
pub use check::{walk_block, walk_expr, NodeVisitor};
pub use def_table::{
    DeclarationIdentityError, DeclarationKind, DeclarationOccurrence, DefId, DefTable, KnownDecl,
    ModuleId, NominalId, ParamOwner, Predicate, TypeParamId,
};
pub use error::TypeError;
pub use extern_symbol::{
    ExternSymbolSpec, ExternSymbolTemplate, PlaceholderName, TemplateError, TemplateExpansionError,
    TemplateSegment,
};
pub use hew_parser::ast::Symbol;
pub use lang_items::{
    LangItem, LangItemBinding, LangItemRegistry, LANG_ITEM_DISPLAY, LANG_ITEM_DISPLAY_FMT,
};
pub use lowering_facts::{
    DropKind, HashSetAbi, HashSetElementType, LoweringFact, LoweringFactError, LoweringKind,
};
pub use mangle::mangle_resolved_ty;
pub use pointer_width::PointerWidth;
pub use resolved_ty::{
    substitute_type_params, BoundaryError, NominalInstance, ReceiverHead, ReceiverInstance,
    ResolvedTraitBound, ResolvedTy, ANY_RECEIVER,
};
pub use runtime_call::{
    vector_element_type, AsyncSuspendKind, DescriptorError, EncodingFormat, EncodingOp,
    MathIntrinsic, RuntimeArgumentContract, RuntimeArgumentEffect, RuntimeCReturn,
    RuntimeCallDescriptor, RuntimeCallFamily, RuntimeDropDescriptor, RuntimeInstantiatedContract,
    RuntimeLogicalFailure, RuntimeOpRow, RuntimePhysicalForm, RuntimeResultEffect,
    RuntimeSemanticContract, RuntimeStaging, RuntimeValueKind, RuntimeVariantResultKind,
    VecValueOp,
};
pub use runtime_calling_convention::RuntimeCallingConvention;
pub use stdlib_authority::{
    authority as stdlib_authority, AuthorityBinding, AuthorityDeclarationKind, AuthorityError,
    AuthorityErrorKind, AuthoritySource, EnumVariantOrder, ExternRuntimeCapability,
    ExternRuntimeCapabilityEntry, Intrinsic, OverloadGroup, PreludeExport, StdlibAuthority,
    StdlibRoot, STDLIB_AUTHORITY, SUBSTRATE_SOURCES,
};
pub use ty::{NominalHead, ParamHead, TraitObjectBound, TraitRef, Ty, TypeHead};
pub use type_descriptor::TypeDescriptor;
pub use type_facts::push_type_components;
pub use type_facts::{
    CloneKind, SendFact, TypeFactContext, TypeFactService, TypeFacts, TypeInstanceKey,
    ValueCapability, ValueMethodPlan, ValueMethodSelection,
};
pub use value_class::{
    linear_erasure_message, ClassContext, ClassError, DeclarationMarker, DeclaredType, ValueClass,
};
pub use vec_authority::VecElementToken;
pub use wasm_capabilities_generated::{
    wasm_capability_ids, HostOperation, WasmCapabilityId, WasmFunctionRejection,
    WasmModuleRejection, WasmUnsupportedFeature, DETERMINISTIC_ENDPOINT_REJECTIONS,
    DETERMINISTIC_FUNCTION_REJECTIONS, GENERATE_ENDPOINT_REJECTIONS, GENERATE_FUNCTION_REJECTIONS,
    NATIVE_ONLY_WASM_FUNCTION_REJECTIONS, NATIVE_ONLY_WASM_MODULES,
    NATIVE_ONLY_WASM_MODULE_REJECTIONS,
};

/// Return the final segment of a dot-qualified name.
#[must_use]
pub fn short_name(name: &str) -> &str {
    name.rsplit_once('.').map_or(name, |(_, short)| short)
}

/// Return the full current-module owner that a self-qualified type spelling
/// denotes, without guessing whether that owner actually declares the type.
///
/// For example, in `hew.alpha.render`, `render.Box` has the candidate owner
/// `hew.alpha.render.Box`. Callers must still prove that exact declaration
/// exists in their authority table. An explicit import binding is the only
/// authority that may take precedence over this lexical self spelling.
#[must_use]
pub fn current_module_qualified_type_candidate(
    current_module: Option<&str>,
    type_spelling: &str,
) -> Option<String> {
    let (binding, tail) = type_spelling.split_once('.')?;
    let owner = current_module?;
    (binding == short_name(owner)).then(|| format!("{owner}.{tail}"))
}
#[cfg(test)]
mod tests {
    use super::{current_module_qualified_type_candidate, short_name, DefTable, Symbol};

    #[test]
    fn short_name_uses_the_final_qualified_segment() {
        assert_eq!(short_name("a.b.c"), "c");
        assert_eq!(short_name("Name"), "Name");
    }

    #[test]
    fn current_module_candidate_preserves_the_full_nested_owner() {
        assert_eq!(
            current_module_qualified_type_candidate(Some("hew.alpha.render"), "render.Box"),
            Some("hew.alpha.render.Box".to_string())
        );
        assert_eq!(
            current_module_qualified_type_candidate(Some("hew.alpha.render"), "other.render.Box"),
            None
        );
    }

    #[test]
    fn canonical_ids_keep_same_leaf_declarations_distinct() {
        let mut defs = DefTable::new();
        let left = defs.mint_nominal_for_test("left.Box");
        let right = defs.mint_nominal_for_test("right.Box");
        assert_ne!(left, right);
        assert_eq!(defs.name(left.declaration()), Symbol::intern("left.Box"));
        assert_eq!(defs.display(left.declaration()), "Box");
        assert_eq!(defs.path(left.declaration()), "left.Box");
    }

    #[test]
    fn def_id_is_copy() {
        fn assert_copy<T: Copy>() {}
        assert_copy::<super::DefId>();
        assert_copy::<super::NominalId>();
    }
}
