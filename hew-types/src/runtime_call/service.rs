//! Authenticated service acquisition over one exact source interface.

use super::{
    RuntimeArgumentContract, RuntimeArgumentEffect, RuntimeAuthority, RuntimeCReturn,
    RuntimeCallAbiShape, RuntimeOpRow, RuntimePhysicalForm, RuntimeResultEffect,
    RuntimeSemanticContract, RuntimeStaging, RuntimeValueKind,
};
use crate::{KnownDecl, ResolvedTy, TypeHead};
use serde::{Deserialize, Serialize};
use strum::EnumIter;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ServiceHandleKind {
    Peer,
    Export,
    Publication,
}

impl ServiceHandleKind {
    #[must_use]
    pub const fn declaration(self) -> KnownDecl {
        match self {
            Self::Peer => KnownDecl::PeerSession,
            Self::Export => KnownDecl::ServiceExport,
            Self::Publication => KnownDecl::Publication,
        }
    }

    #[must_use]
    pub fn matches(self, ty: &ResolvedTy) -> bool {
        matches!(ty, ResolvedTy::Named { head, args, is_opaque: true }
            if head.nominal() == Some(self.declaration().nominal())
                && args.len() == usize::from(self != Self::Peer))
    }

    #[must_use]
    pub fn of_ty(ty: &ResolvedTy) -> Option<Self> {
        [Self::Peer, Self::Export, Self::Publication]
            .into_iter()
            .find(|kind| kind.matches(ty))
    }
}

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
pub enum ServiceOp {
    #[default]
    Peer,
    Export,
    Receive,
    ClosePeer,
    CloseExport,
    Publish,
    Lookup,
    ClosePublication,
}

impl ServiceOp {
    #[must_use]
    pub const fn row(self) -> RuntimeOpRow {
        const PEER: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: RuntimeValueKind::ServiceHandle(ServiceHandleKind::Peer),
            effect: RuntimeArgumentEffect::Borrow,
        };
        RuntimeOpRow {
            authority: match self {
                Self::Peer | Self::Lookup | Self::Publish => RuntimeAuthority::Ambient,
                _ => RuntimeAuthority::Service,
            },
            symbol: match self {
                Self::Peer => "hew_node_peer_new",
                Self::Publish => "hew_node_publish",
                Self::Lookup => "hew_node_lookup_new",
                Self::ClosePublication => "hew_publication_close",
                Self::Export => "hew_service_export",
                Self::Receive => "hew_service_receive",
                Self::ClosePeer => "hew_peer_session_close",
                Self::CloseExport => "hew_service_export_close",
            },
            contract: Some(RuntimeSemanticContract {
                arguments: match self {
                    Self::Peer => &[RuntimeArgumentContract {
                        ty: RuntimeValueKind::BuiltinArgument(crate::BuiltinType::NodeId),
                        effect: RuntimeArgumentEffect::Borrow,
                    }],
                    Self::Export => &[
                        PEER,
                        RuntimeArgumentContract {
                            ty: RuntimeValueKind::ActorHandle,
                            effect: RuntimeArgumentEffect::Borrow,
                        },
                    ],
                    Self::Receive => &[PEER],
                    Self::Lookup => &[RuntimeArgumentContract {
                        ty: RuntimeValueKind::String,
                        effect: RuntimeArgumentEffect::Borrow,
                    }],
                    Self::Publish => &[
                        RuntimeArgumentContract {
                            ty: RuntimeValueKind::String,
                            effect: RuntimeArgumentEffect::Borrow,
                        },
                        RuntimeArgumentContract {
                            ty: RuntimeValueKind::ActorHandle,
                            effect: RuntimeArgumentEffect::Borrow,
                        },
                        RuntimeArgumentContract {
                            ty: RuntimeValueKind::Named(KnownDecl::Visibility),
                            effect: RuntimeArgumentEffect::Move,
                        },
                    ],
                    Self::ClosePublication => &[RuntimeArgumentContract {
                        ty: RuntimeValueKind::ServiceHandle(ServiceHandleKind::Publication),
                        effect: RuntimeArgumentEffect::Move,
                    }],
                    Self::ClosePeer => &[RuntimeArgumentContract {
                        ty: RuntimeValueKind::ServiceHandle(ServiceHandleKind::Peer),
                        effect: RuntimeArgumentEffect::Move,
                    }],
                    Self::CloseExport => &[RuntimeArgumentContract {
                        ty: RuntimeValueKind::ServiceHandle(ServiceHandleKind::Export),
                        effect: RuntimeArgumentEffect::Move,
                    }],
                },
                result: if matches!(
                    self,
                    Self::ClosePeer | Self::CloseExport | Self::ClosePublication
                ) {
                    RuntimeResultEffect::Unit
                } else {
                    RuntimeResultEffect::FreshOwned(RuntimeValueKind::ServiceResult(self))
                },
                failures: &[],
            }),
            staging: if matches!(
                self,
                Self::ClosePeer | Self::CloseExport | Self::ClosePublication
            ) {
                RuntimeStaging::Declared
            } else {
                RuntimeStaging::PreStaged
            },
            abi_shape: RuntimeCallAbiShape::Other,
            physical: match self {
                Self::Peer | Self::Publish => RuntimePhysicalForm::NodeResult,
                Self::ClosePeer | Self::CloseExport | Self::ClosePublication => {
                    RuntimePhysicalForm::Direct
                }
                _ => RuntimePhysicalForm::NotAnAction,
            },
            c_return: RuntimeCReturn::Storage,
        }
    }

    #[must_use]
    pub fn matches_result(self, ty: &ResolvedTy) -> bool {
        let ResolvedTy::Named {
            head: TypeHead::Builtin(crate::BuiltinType::Result),
            args,
            ..
        } = ty
        else {
            return false;
        };
        let [success, failure] = args.as_slice() else {
            return false;
        };
        match self {
            Self::ClosePeer | Self::CloseExport | Self::ClosePublication => false,
            Self::Peer => {
                ServiceHandleKind::Peer.matches(success)
                    && failure.is_builtin(crate::BuiltinType::NodeError)
            }
            Self::Lookup => {
                success.is_actor() && failure.is_builtin(crate::BuiltinType::LookupError)
            }
            Self::Publish => {
                ServiceHandleKind::Publication.matches(success)
                    && failure.is_builtin(crate::BuiltinType::RegisterError)
            }
            Self::Export | Self::Receive => {
                (if self == Self::Receive {
                    matches!(
                        success,
                        ResolvedTy::Named {
                            head: TypeHead::Actor(_),
                            ..
                        }
                    )
                } else {
                    ServiceHandleKind::Export.matches(success)
                }) && failure.to_ty()
                    == crate::Ty::actor_error_with_request(
                        crate::Ty::never_type(),
                        crate::Ty::never_type(),
                    )
            }
        }
    }

    #[must_use]
    pub(crate) fn extern_method(receiver: &crate::Ty, name: &str) -> Option<Self> {
        let head = receiver.head()?;
        match (head.nominal().and_then(KnownDecl::of)?, name) {
            (KnownDecl::PeerSession, "release") => Some(Self::ClosePeer),
            (KnownDecl::Publication, "release") => Some(Self::ClosePublication),
            (KnownDecl::ServiceExport, "release") => Some(Self::CloseExport),
            (KnownDecl::PeerSession, "export") => Some(Self::Export),
            (KnownDecl::PeerSession, "receive_service") => Some(Self::Receive),
            _ => None,
        }
    }

    #[must_use]
    pub(crate) fn matches_extern_method(self, endpoint: &str, sig: &crate::check::FnSig) -> bool {
        if self.row().symbol != endpoint
            || sig.associated
            || sig.requires_mutable_receiver
            || sig
                .params
                .iter()
                .any(|p| p.ownership == crate::ParameterOwnership::Consume)
        {
            return false;
        }
        if matches!(
            self,
            Self::ClosePeer | Self::CloseExport | Self::ClosePublication
        ) {
            return sig.consumes_receiver
                && sig.params.is_empty()
                && sig.return_type == crate::Ty::Unit;
        }
        if sig.consumes_receiver {
            return false;
        }
        let crate::Ty::Named {
            head: TypeHead::Builtin(crate::BuiltinType::Result),
            args,
        } = &sig.return_type
        else {
            return false;
        };
        let [success, error] = args.as_slice() else {
            return false;
        };
        if *error
            != crate::Ty::actor_error_with_request(crate::Ty::never_type(), crate::Ty::never_type())
        {
            return false;
        }
        if self == Self::Receive {
            return matches!(sig.type_params.as_slice(), [actor]
                if sig.params.is_empty() && *success == crate::Ty::param(*actor));
        }
        let crate::Ty::Named {
            head,
            args: actor_args,
        } = success
        else {
            return false;
        };
        *head == KnownDecl::ServiceExport.head()
            && actor_args.len() == 1
            && sig
                .params
                .iter()
                .map(|param| &param.ty)
                .eq(actor_args.iter())
    }
}
