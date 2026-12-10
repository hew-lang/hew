//! The existing standard-library semaphore waits are owned suspension points.

use super::{
    RuntimeArgumentContract, RuntimeArgumentEffect, RuntimeResultEffect, RuntimeSemanticContract,
    RuntimeValueKind,
};
use crate::ResolvedTy;
use serde::{Deserialize, Serialize};
use strum::EnumIter;

#[derive(
    Debug,
    Clone,
    Copy,
    PartialEq,
    Eq,
    PartialOrd,
    Ord,
    Hash,
    Serialize,
    Deserialize,
    EnumIter,
    Default,
)]
#[cfg_attr(feature = "sandbox-schema", derive(schemars::JsonSchema, ts_rs::TS))]
pub enum SemaphoreOp {
    #[default]
    Acquire,
    AcquireTimeout,
}

impl SemaphoreOp {
    #[must_use]
    pub const fn c_symbol(self) -> &'static str {
        match self {
            Self::Acquire => "hew_semaphore_acquire",
            Self::AcquireTimeout => "hew_semaphore_acquire_timeout",
        }
    }

    /// Map the source extern's C carrier to the suspension result type.
    #[must_use]
    pub fn source_extern_result(self, result: &ResolvedTy) -> Option<&ResolvedTy> {
        match (self, result) {
            (Self::AcquireTimeout, ResolvedTy::I32) => Some(&ResolvedTy::Bool),
            (Self::AcquireTimeout, _) => None,
            (Self::Acquire, result) => Some(result),
        }
    }

    #[must_use]
    pub const fn contract(self) -> RuntimeSemanticContract {
        const HANDLE: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: RuntimeValueKind::NominalArgument(crate::KnownDecl::SemaphoreHandle),
            effect: RuntimeArgumentEffect::Borrow,
        };
        RuntimeSemanticContract {
            arguments: match self {
                Self::Acquire => &[HANDLE],
                Self::AcquireTimeout => &[
                    HANDLE,
                    RuntimeArgumentContract {
                        ty: RuntimeValueKind::I64,
                        effect: RuntimeArgumentEffect::Borrow,
                    },
                ],
            },
            result: match self {
                Self::Acquire => RuntimeResultEffect::Unit,
                Self::AcquireTimeout => RuntimeResultEffect::BitCopy(RuntimeValueKind::Bool),
            },
            failures: &[],
        }
    }
}
