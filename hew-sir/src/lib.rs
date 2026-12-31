//! Hew Semantic IR (SIR).
//!
//! SIR is the value-oriented SSA layer between resolved HIR and the existing
//! ownership/layout MIR ladder. Semantic places carry ownership and lifetime
//! contracts; SIR contains no machine allocation,
//! ABI carrier, byte-offset, or LLVM operation.

mod actor;
mod analysis;
mod callable;
mod capability;
mod coverage;
mod debug;
mod defer;
mod dump;
mod element_loans;
mod element_release;
mod last_uses;
mod lifetime;
mod linear;
mod lower;
mod lower_error;
mod managed_storage;
mod model;
mod optimize;
mod ownership;
mod parallel;
mod projection;
mod resource;
mod shapes;
mod supervisor;
mod task_scope;
mod verify;
mod wire;

pub use actor::{
    static_address_type, ActorCallProtocol, ActorId, ActorIngressAdapter, ActorOperation,
    LifecycleTarget, LocalObservationKind, SemActor, SemActorCoalesce, SemActorField,
    SemActorHandler, SemActorOverflow, SemCoalesceFallback, SemCoalesceKey, SemFailureDisplay,
};
pub use analysis::{
    build_cfg_index, build_def_use, compute_dominators, compute_indexed_dominators,
    replace_all_uses, replace_use, CfgIndex, DefUseIndex, Dominators, EdgeRef, RewriteError,
};
pub use callable::{
    callable_parts, callable_value_signature, generator_parts, verify_callable_coercion,
    verify_generator_coercion, verify_value_coercion, CallableSpecializationId, CallableTargets,
    ClosureId, ClosureInstanceKey, CoercionRefusal, SemCaptureField, SemClosure, SemClosureEntry,
    SourceSite,
};
pub use capability::{
    derived_capability_components, derived_capability_demands, equality_lookup_key,
    is_actor_reference, is_identity_carrier, value_capability_callees, SemValueMethodPlan,
};
pub use coverage::{CoverageCounter, CoveragePlan};
pub use debug::{SemDebugFacts, SemDebugScope, SemSourceSite, ROOT_FILE};
pub use dump::{dump_lowering, dump_sir};
pub use lifetime::{
    BlockDebugAvailability, CleanupMode, DebugAvailabilityChange, LeafContents, PlaceLifetimes,
    ReleaseDisposition,
};
pub use lower::{
    lower_analyzed_module_with_roots, lower_for_verification, lower_module,
    lower_module_with_demand, lower_module_with_roots, LoweredModule, SirLoweringDemand,
    SirLoweringStatus, SirRootSelectionError, SirSourceRefusal, SirSourceStatus,
};
pub use lower_error::{SirLoweringError, SirOwnershipError, SirRefusalDetail, SirRefusalNote};
pub use managed_storage::{
    managed_array_payload, managed_callable_carrier, managed_generator_payload, managed_slot,
    managed_storage_shape, managed_variant_payload, ManagedHandleKind, ManagedLayoutError,
    ManagedProviderKind, ManagedSlot, ManagedStorageShape,
};
pub use model::{
    runtime_variant_shape_refs, AggregateShapeId, AggregateShapeRef, BlockArg, BlockId,
    BoundaryOperand, CallResult, CallUnwind, CallableId, CallableInstance, CheckedFailure, DeferId,
    DeferScopeId, DeliveryStage, Edge, EffectSet, FaultParkId, FunctionSourceOrigin,
    GenericTemplateId, InvocationCallee, OffloadId, OpId, Operand, OperandSlot, Provenance,
    RuntimeVariantRole, RuntimeVariantShapeRefs, SemAbiParam, SemAggregateField, SemAggregateShape,
    SemBlock, SemCallConv, SemCallable, SemCallableKind, SemFunction, SemFunctionIndex,
    SemGenericTemplate, SemModule, SemOp, SemOpKind, SemParamPassing, SemSignature,
    SemStructuralRender, SemTerminator, SemTestEntry, SemVariant, SemVariantArm, SemVariantField,
    SemVariantKind, SemVariantShape, SemVtable, SemVtableId, SemVtableSlot, SirInstanceKey,
    StructuralType, SuccessorSlot, UseSite, ValueDef, ValueId, VariantShapeId,
};
pub use optimize::{
    canonicalize_module_constant_cfg, transfer_module_dead_local_reads, CfgCanonicalizationReport,
    DeadLocalTransferReport,
};
pub use ownership::{
    aggregate_field_recipes, aggregate_field_types, call_boundary_types_match,
    checked_binary_failure_kinds, checked_binary_types_match, pipe_parts,
    runtime_failure_trap_kind, sink_element, stream_element, variant_field_recipes,
    variant_field_types, AggregateFieldRecipe, Binding, BindingId, BindingOrigin, BindingTarget,
    BoundaryDecision, BytesLiteralId, OwnKind, OwnerRoot, PlaceBase, PlaceDecl, PlaceId,
    PlaceOrigin, SnapshotDecision, StringLiteralId, SuspendKind, TaskScopeId, TaskScopeJoinMode,
    TrapKind,
};
pub use parallel::{compiling, map_functions, Compiling, Helpers, COMPILER_STACK_SIZE};
pub use projection::{place_plan, AggregateProjection, AggregateProjectionStep, PlacePlan};
pub use resource::{
    offload_result, semantic_release_dependencies, ExternSignature, ReleaseGraph,
    ReleaseProperties, ResourceCarrier, ResourceExtern, ResourceRelease, TypeReleaseEffects,
};
pub use shapes::{ShapeTable, TypedShape};
pub use supervisor::{
    SemRestartPolicy, SemRestartStrategy, SemStopDeadline, SemSupervisedRole, SemSupervisor,
    SemSupervisorChild, SupervisorId,
};
pub use verify::{
    check_module, place_lifetimes, verify_function, verify_function_in_module, verify_module,
    CfgDiscardSafetyReason, CheckedFunction, CheckedModule, PendingModule, SirDiagnostic,
    SirDiagnosticKind, VerifiedModule,
};

pub use hew_hir::{HirSelectionOrder as TaskSelectionOrder, SiteId};

pub use wire::{
    SemWireDecodeResult, SemWireKind, SemWireMember, SemWirePayload, SemWirePlan, SemWirePlans,
    SemWireTable,
};

/// Structural polls per scheduling slice, shared by native and sandbox execution.
pub const SAFEPOINT_BUDGET: u32 = 4000;
