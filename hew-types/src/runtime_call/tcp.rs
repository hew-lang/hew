//! Exact source contracts for native TCP handles and synchronous operations.

use crate::runtime_call::{
    runtime_semantic_contract, IoHandleKind, RuntimeArgumentContract, RuntimeArgumentEffect,
    RuntimeResultEffect, RuntimeSemanticContract, RuntimeValueKind,
};
use serde::{Deserialize, Serialize};
use strum::{EnumIter, IntoEnumIterator};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, EnumIter, Default)]
#[cfg_attr(feature = "sandbox-schema", derive(schemars::JsonSchema, ts_rs::TS))]
pub enum TcpOp {
    #[default]
    Listen,
    ListenerValid,
    ConnectionValid,
    ListenerPort,
    ListenerClose,
    ConnectionClose,
    ReadTimeout,
    WriteTimeout,
    BroadcastExcept,
    // Borrow the connection for one typed read. The stream receive suspends.
    ReadStream,
}

impl TcpOp {
    #[must_use]
    pub const fn authority(self) -> crate::runtime_call::RuntimeAuthority {
        match self {
            Self::Listen => crate::runtime_call::RuntimeAuthority::Ambient,
            Self::ListenerValid
            | Self::ConnectionValid
            | Self::ListenerPort
            | Self::ListenerClose
            | Self::ConnectionClose
            | Self::ReadTimeout
            | Self::WriteTimeout
            | Self::ReadStream
            | Self::BroadcastExcept => crate::runtime_call::RuntimeAuthority::Service,
        }
    }

    #[must_use]
    pub const fn c_symbol(self) -> &'static str {
        match self {
            Self::Listen => "hew_tcp_listen",
            Self::ListenerValid => "hew_listener_is_valid",
            Self::ConnectionValid => "hew_connection_is_valid",
            Self::ListenerPort => "hew_tcp_listener_local_port",
            Self::ListenerClose => "hew_tcp_listener_close",
            Self::ConnectionClose => "hew_tcp_close",
            Self::ReadTimeout => "hew_tcp_set_read_timeout",
            Self::WriteTimeout => "hew_tcp_set_write_timeout",
            Self::BroadcastExcept => "hew_tcp_broadcast_except",
            Self::ReadStream => "hew_tcp_read_stream",
        }
    }

    #[must_use]
    pub fn from_c_symbol(symbol: &str) -> Option<Self> {
        Self::iter().find(|op| op.c_symbol() == symbol)
    }

    #[must_use]
    pub const fn is_release(self) -> bool {
        matches!(self, Self::ListenerClose | Self::ConnectionClose)
    }

    #[must_use]
    pub const fn contract(self) -> RuntimeSemanticContract {
        use RuntimeArgumentEffect::{Borrow, Move};
        use RuntimeResultEffect::{BitCopy, FreshOwned};
        use RuntimeValueKind::{Bool, Bytes, IoHandle, String, I32};
        const ADDRESS: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: String,
            effect: Borrow,
        };
        const INTEGER: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: I32,
            effect: Borrow,
        };
        const BYTES: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: Bytes,
            effect: Borrow,
        };
        const LISTENER: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: IoHandle(IoHandleKind::Listener),
            effect: Borrow,
        };
        const CONNECTION: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: IoHandle(IoHandleKind::Connection),
            effect: Borrow,
        };
        const CLOSE_LISTENER: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: IoHandle(IoHandleKind::Listener),
            effect: Move,
        };
        const CLOSE_CONNECTION: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: IoHandle(IoHandleKind::Connection),
            effect: Move,
        };
        match self {
            Self::Listen => runtime_semantic_contract(
                &[ADDRESS],
                FreshOwned(IoHandle(IoHandleKind::Listener)),
                &[],
            ),
            Self::ListenerValid => runtime_semantic_contract(&[LISTENER], BitCopy(Bool), &[]),
            Self::ConnectionValid => runtime_semantic_contract(&[CONNECTION], BitCopy(Bool), &[]),
            Self::ReadStream => runtime_semantic_contract(
                &[CONNECTION],
                FreshOwned(RuntimeValueKind::FileReadHandle(
                    super::FileReadHandleKind::Stream,
                )),
                &[],
            ),
            Self::ListenerPort => runtime_semantic_contract(&[LISTENER], BitCopy(I32), &[]),
            Self::ListenerClose => runtime_semantic_contract(&[CLOSE_LISTENER], BitCopy(I32), &[]),
            Self::ConnectionClose => {
                runtime_semantic_contract(&[CLOSE_CONNECTION], BitCopy(I32), &[])
            }
            Self::BroadcastExcept => {
                runtime_semantic_contract(&[CONNECTION, BYTES], BitCopy(I32), &[])
            }
            Self::ReadTimeout | Self::WriteTimeout => {
                runtime_semantic_contract(&[CONNECTION, INTEGER], BitCopy(I32), &[])
            }
        }
    }
}
