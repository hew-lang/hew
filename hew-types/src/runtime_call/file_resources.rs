//! Synchronous file-read operations over the existing runtime owners.

use crate::runtime_call::{
    runtime_semantic_contract, RuntimeArgumentContract, RuntimeArgumentEffect, RuntimeResultEffect,
    RuntimeSemanticContract, RuntimeValueKind,
};
use crate::{BuiltinType, ResolvedTy};
use serde::{Deserialize, Serialize};
use strum::{EnumIter, IntoEnumIterator};

/// Exact handle relationship carried by a file-read operation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum FileReadHandleKind {
    /// Source nominal selected by the generated producer/release contract.
    Nominal,
    /// A file-backed stream of byte chunks.
    Stream,
}

impl FileReadHandleKind {
    /// Match checker type identity without reconstructing declaration opacity.
    /// SIR separately requires the admitted lifecycle and affine type facts.
    #[must_use]
    pub fn matches(self, ty: &ResolvedTy) -> bool {
        match (self, ty) {
            (Self::Nominal, ResolvedTy::Named { head, args, .. }) => {
                *head == crate::KnownDecl::FileReadStream.head() && args.is_empty()
            }
            (
                Self::Stream,
                ResolvedTy::Named {
                    args,
                    head: crate::TypeHead::Builtin(BuiltinType::Stream),
                    is_opaque: false,
                    ..
                },
            ) => matches!(args.as_slice(), [item] if Self::is_transport_item(item)),
            _ => false,
        }
    }

    /// The file stream ABI admits only `Result<bytes, std.fs.IoError>`.
    /// A memory pipe may have the same item type, so this is a layout
    /// contract and does not identify the stream's producer.
    #[must_use]
    pub fn is_transport_item(ty: &ResolvedTy) -> bool {
        let ResolvedTy::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Result),
            args,
            is_opaque: false,
        } = ty
        else {
            return false;
        };
        matches!(args.as_slice(),
            [ResolvedTy::Bytes, ResolvedTy::Named { head, args, is_opaque: false }]
                if *head == crate::KnownDecl::IoError.head() && args.is_empty())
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
            Self::Open => crate::runtime_call::RuntimeAuthority::Ambient,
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::RuntimeCallFamily;

    #[test]
    fn file_open_and_validation_require_the_same_typed_transport_item() {
        let defs = crate::DefTable::new();
        let open = RuntimeCallFamily::AsyncIo(crate::runtime_call::AsyncIoOp::StreamOpenFile);
        let valid = RuntimeCallFamily::FileRead(FileReadOp::StreamIsValid);
        let check = |item, expected| {
            let stream = ResolvedTy::named_builtin(BuiltinType::Stream, vec![item]);
            assert_eq!(
                open.matches_source_extern_signature(
                    &defs,
                    &[ResolvedTy::String],
                    &stream,
                    &[false]
                ),
                expected
            );
            assert_eq!(
                valid.matches_source_extern_signature(
                    &defs,
                    &[stream],
                    &ResolvedTy::Bool,
                    &[false]
                ),
                expected
            );
        };
        let result =
            |error| ResolvedTy::named_builtin(BuiltinType::Result, vec![ResolvedTy::Bytes, error]);
        check(
            result(ResolvedTy::named_head(
                crate::KnownDecl::IoError.head(),
                vec![],
            )),
            true,
        );
        check(
            result(ResolvedTy::user_for_test("user.IoError", vec![])),
            false,
        );
        check(ResolvedTy::Bytes, false);
    }

    #[test]
    fn a_file_read_close_requires_the_canonical_owner_and_consumes_it() {
        let close = RuntimeCallFamily::FileRead(FileReadOp::Close);
        let defs = crate::DefTable::new();
        let owner = ResolvedTy::opaque_for_test("std.fs.FileReadStream", vec![]);
        let same_spelling = ResolvedTy::named_opaque(
            crate::NominalHead::new(
                crate::NominalId::for_test("user.FileReadStream"),
                "std.fs.FileReadStream",
            ),
            vec![],
        );
        let accepts = |argument: &ResolvedTy, consuming| {
            close.matches_source_extern_signature(
                &defs,
                std::slice::from_ref(argument),
                &ResolvedTy::Unit,
                &[consuming],
            )
        };
        assert!(accepts(&owner, true));
        assert!(!accepts(&owner, false));
        assert!(!accepts(&same_spelling, true));
    }
}
