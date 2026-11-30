//! Synchronous file-read operations over the existing runtime owners.

use crate::runtime_call::{
    runtime_semantic_contract, RuntimeArgumentContract, RuntimeArgumentEffect, RuntimeCallFamily,
    RuntimeResultEffect, RuntimeSemanticContract, RuntimeValueKind,
};
use crate::{BuiltinType, ResolvedTy};
use serde::{Deserialize, Serialize};
use strum::{EnumIter, IntoEnumIterator};

/// Exact handle relationship carried by a file-read operation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum FileReadHandleKind {
    /// Source nominal selected by the generated producer/release contract.
    Nominal,
    /// The existing builtin readable string stream.
    Stream,
}

impl FileReadHandleKind {
    /// Match checker type identity without reconstructing declaration opacity.
    /// SIR separately requires the admitted lifecycle and affine type facts.
    #[must_use]
    pub fn matches(self, ty: &ResolvedTy) -> bool {
        match (self, ty) {
            (Self::Nominal, ResolvedTy::Named { head, args, .. }) => {
                crate::ffi_contracts::extern_owned_resource_result(FileReadOp::Open.c_symbol())
                    .is_some_and(|contract| {
                        head.registry_key() == contract.resource_type && args.is_empty()
                    })
            }
            (
                Self::Stream,
                ResolvedTy::Named {
                    args,
                    head: crate::TypeHead::Builtin(BuiltinType::Stream),
                    is_opaque: false,
                    ..
                },
            ) => args.as_slice() == [ResolvedTy::String],
            _ => false,
        }
    }

    #[must_use]
    pub fn of_ty(ty: &ResolvedTy) -> Option<Self> {
        [Self::Nominal, Self::Stream]
            .into_iter()
            .find(|kind| kind.matches(ty))
    }
}

/// Existing synchronous file adapters and their shared error channel.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, EnumIter, Default)]
#[cfg_attr(feature = "sandbox-schema", derive(schemars::JsonSchema, ts_rs::TS))]
pub enum FileReadOp {
    #[default]
    Open,
    IsValid,
    Collect,
    Close,
    StreamOpen,
    StreamIsValid,
    HasError,
    LastErrorKind,
    LastErrno,
    LastError,
    ErrnoKind,
}

impl FileReadOp {
    #[must_use]
    pub const fn authority(self) -> crate::runtime_call::RuntimeAuthority {
        match self {
            Self::Open | Self::StreamOpen => crate::runtime_call::RuntimeAuthority::Ambient,
            Self::IsValid
            | Self::Collect
            | Self::Close
            | Self::StreamIsValid
            | Self::HasError
            | Self::LastErrorKind
            | Self::LastErrno
            | Self::LastError => crate::runtime_call::RuntimeAuthority::Service,
            Self::ErrnoKind => crate::runtime_call::RuntimeAuthority::Value,
        }
    }

    #[must_use]
    pub const fn c_symbol(self) -> &'static str {
        match self {
            Self::Open => "hew_file_read_stream_open",
            Self::IsValid => "hew_file_read_stream_is_valid",
            Self::Collect => "hew_file_read_stream_collect_string",
            Self::Close => "hew_file_read_stream_close",
            Self::StreamOpen => "hew_stream_from_file_read",
            Self::StreamIsValid => "hew_stream_is_valid",
            Self::HasError => "hew_stream_has_error",
            Self::LastErrorKind => "hew_stream_last_error_kind",
            Self::LastErrno => "hew_stream_last_errno",
            Self::LastError => "hew_stream_last_error",
            Self::ErrnoKind => "hew_errno_kind",
        }
    }

    #[must_use]
    pub fn from_c_symbol(symbol: &str) -> Option<Self> {
        Self::iter().find(|op| op.c_symbol() == symbol)
    }

    #[must_use]
    pub const fn contract(self) -> RuntimeSemanticContract {
        use RuntimeArgumentEffect::{Borrow, Move};
        use RuntimeResultEffect::{BitCopy, FreshOwned, Unit};
        use RuntimeValueKind::{Bool, FileReadHandle, String, I32};
        const PATH: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: String,
            effect: Borrow,
        };
        const ERRNO: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: I32,
            effect: Borrow,
        };
        const NOMINAL_READ: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: FileReadHandle(FileReadHandleKind::Nominal),
            effect: Borrow,
        };
        const NOMINAL_MOVE: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: FileReadHandle(FileReadHandleKind::Nominal),
            effect: Move,
        };
        const STREAM_READ: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: FileReadHandle(FileReadHandleKind::Stream),
            effect: Borrow,
        };
        match self {
            Self::Open => runtime_semantic_contract(
                &[PATH],
                FreshOwned(FileReadHandle(FileReadHandleKind::Nominal)),
                &[],
            ),
            Self::StreamOpen => runtime_semantic_contract(
                &[PATH],
                FreshOwned(FileReadHandle(FileReadHandleKind::Stream)),
                &[],
            ),
            Self::IsValid => runtime_semantic_contract(&[NOMINAL_READ], BitCopy(Bool), &[]),
            Self::StreamIsValid => runtime_semantic_contract(&[STREAM_READ], BitCopy(Bool), &[]),
            Self::Collect => runtime_semantic_contract(&[NOMINAL_MOVE], FreshOwned(String), &[]),
            Self::Close => runtime_semantic_contract(&[NOMINAL_MOVE], Unit, &[]),
            Self::HasError => runtime_semantic_contract(&[], BitCopy(Bool), &[]),
            Self::LastErrorKind | Self::LastErrno => {
                runtime_semantic_contract(&[], BitCopy(I32), &[])
            }
            Self::LastError => runtime_semantic_contract(&[], FreshOwned(String), &[]),
            Self::ErrnoKind => runtime_semantic_contract(&[ERRNO], BitCopy(I32), &[]),
        }
    }
}

impl RuntimeCallFamily {
    /// Admit file operations only through their exact shipped source declaration.
    /// The checker separately proves the module's canonical source provenance.
    #[expect(
        clippy::too_many_arguments,
        reason = "each part of the extern declaration is matched independently"
    )]
    #[must_use]
    pub fn matches_file_read_extern(
        self,
        defs: &crate::DefTable,
        module: &str,
        declaration: &str,
        symbol: &str,
        params: &[ResolvedTy],
        result: &ResolvedTy,
        consuming: &[bool],
    ) -> bool {
        let owner_matches = match self {
            Self::FileRead(
                FileReadOp::Open | FileReadOp::IsValid | FileReadOp::Collect | FileReadOp::Close,
            ) => module == "std.fs",
            Self::FileRead(FileReadOp::StreamOpen | FileReadOp::StreamIsValid)
            | Self::StreamClose => module == "std.stream",
            Self::FileRead(
                FileReadOp::HasError
                | FileReadOp::LastErrorKind
                | FileReadOp::LastErrno
                | FileReadOp::LastError
                | FileReadOp::ErrnoKind,
            ) => matches!(module, "std.fs" | "std.io" | "std.stream" | "std.net"),
            _ => false,
        };
        owner_matches
            && symbol == self.c_symbol()
            && declaration == format!("{module}.{symbol}")
            && self.semantic_contract().is_some_and(|contract| {
                contract.matches_signature(defs, params, result)
                    && consuming.len() == contract.arguments.len()
                    && consuming
                        .iter()
                        .zip(contract.arguments)
                        .all(|(consume, argument)| {
                            *consume == (argument.effect == RuntimeArgumentEffect::Move)
                        })
            })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn file_resource_extern_authority_requires_the_exact_owner_and_transfer_signature() {
        let owner = ResolvedTy::opaque_for_test("std.fs.FileReadStream", vec![]);
        let family = RuntimeCallFamily::FileRead(FileReadOp::Close);
        assert!(family.matches_file_read_extern(
            &crate::DefTable::new(),
            "std.fs",
            "std.fs.hew_file_read_stream_close",
            family.c_symbol(),
            std::slice::from_ref(&owner),
            &ResolvedTy::Unit,
            &[true]
        ));
        assert!(!family.matches_file_read_extern(
            &crate::DefTable::new(),
            "std.fs",
            "other.hew_file_read_stream_close",
            family.c_symbol(),
            std::slice::from_ref(&owner),
            &ResolvedTy::Unit,
            &[true]
        ));
        assert!(!family.matches_file_read_extern(
            &crate::DefTable::new(),
            "std.fs",
            "std.fs.hew_file_read_stream_close",
            family.c_symbol(),
            std::slice::from_ref(&owner),
            &ResolvedTy::Unit,
            &[false]
        ));
        assert!(!family.matches_file_read_extern(
            &crate::DefTable::new(),
            "std.fs",
            "std.fs.hew_file_read_stream_close",
            family.c_symbol(),
            &[ResolvedTy::String],
            &ResolvedTy::Unit,
            &[true]
        ));
        let valid = RuntimeCallFamily::FileRead(FileReadOp::IsValid);
        assert!(valid.matches_file_read_extern(
            &crate::DefTable::new(),
            "std.fs",
            "std.fs.hew_file_read_stream_is_valid",
            valid.c_symbol(),
            std::slice::from_ref(&owner),
            &ResolvedTy::Bool,
            &[false]
        ));
        assert!(!valid.matches_file_read_extern(
            &crate::DefTable::new(),
            "std.fs",
            "std.fs.hew_file_read_stream_is_valid",
            valid.c_symbol(),
            &[owner],
            &ResolvedTy::I32,
            &[false]
        ));
    }

    #[test]
    fn errno_kind_extern_authority_requires_exact_signature_and_std_module() {
        let errno_kind = RuntimeCallFamily::FileRead(FileReadOp::ErrnoKind);
        assert_eq!(
            FileReadOp::ErrnoKind.authority(),
            crate::runtime_call::RuntimeAuthority::Value
        );
        for module in ["std.fs", "std.net"] {
            let declaration = format!("{module}.hew_errno_kind");
            assert!(errno_kind.matches_file_read_extern(
                &crate::DefTable::new(),
                module,
                &declaration,
                errno_kind.c_symbol(),
                &[ResolvedTy::I32],
                &ResolvedTy::I32,
                &[false],
            ));
        }
        assert!(!errno_kind.matches_file_read_extern(
            &crate::DefTable::new(),
            "application",
            "application.hew_errno_kind",
            errno_kind.c_symbol(),
            &[ResolvedTy::I32],
            &ResolvedTy::I32,
            &[false],
        ));
        assert!(!errno_kind.matches_file_read_extern(
            &crate::DefTable::new(),
            "std.fs",
            "std.fs.hew_errno_kind",
            errno_kind.c_symbol(),
            &[ResolvedTy::I32],
            &ResolvedTy::I32,
            &[true],
        ));
        assert!(!errno_kind.matches_file_read_extern(
            &crate::DefTable::new(),
            "std.fs",
            "std.fs.hew_errno_kind",
            errno_kind.c_symbol(),
            &[ResolvedTy::I64],
            &ResolvedTy::I32,
            &[false],
        ));
        assert!(!errno_kind.matches_file_read_extern(
            &crate::DefTable::new(),
            "std.fs",
            "std.fs.hew_errno_kind",
            errno_kind.c_symbol(),
            &[ResolvedTy::I32],
            &ResolvedTy::I64,
            &[false],
        ));
    }
}
