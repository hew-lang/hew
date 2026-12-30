//! Checked target-realized storage and ABI for verified ownership SIR.

pub mod physical;

/// The closed runtime variant roles a physical variant glue names its cases by.
pub use hew_sir::{Helpers, RuntimeVariantRole, SAFEPOINT_BUDGET};
pub use physical::{
    lower_physical_module, ArgumentTransfer, CloneAction, CostAction, CostCategory, DestroyAction,
    ParamCarrier, PhysicalArguments, PhysicalBlock, PhysicalBoundarySend, PhysicalCallable,
    PhysicalCheckedFailure, PhysicalConst, PhysicalCostEvent, PhysicalCostReport, PhysicalEdge,
    PhysicalError, PhysicalFunction, PhysicalLayout, PhysicalModule, PhysicalOp, PhysicalParam,
    PhysicalRepr, PhysicalRuntimeAction, PhysicalRuntimeCarrier, PhysicalStorage, PhysicalTarget,
    PhysicalTerminator, PhysicalVectorDescriptor, PhysicalVectorGlue, PhysicalVectorId,
    PhysicalVectorOp, ReturnTransfer, StorageId, StorageOrigin, VerifiedPhysicalModule,
};
