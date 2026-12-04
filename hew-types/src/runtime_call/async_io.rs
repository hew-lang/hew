//! Canonical source operations implemented by owned native I/O requests.

use crate::runtime_call::{
    runtime_semantic_contract, RuntimeArgumentContract, RuntimeArgumentEffect, RuntimeCallFamily,
    RuntimeResultEffect, RuntimeSemanticContract, RuntimeValueKind,
};
use crate::ResolvedTy;
use serde::{Deserialize, Serialize};
use strum::{EnumIter, IntoEnumIterator};

/// Source resource identity; the selected extern additionally proves provenance.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum IoHandleKind {
    Connection,
    Listener,
    TlsStream,
    ReadFile,
    WriteFile,
    ReadDir,
    WriteDir,
    WebSocketServer,
    WebSocketConnection,
    HttpServer,
    HttpRequest,
    HttpResponse,
    QuicEndpoint,
    QuicConnection,
    QuicStream,
    SmtpConnection,
}

impl IoHandleKind {
    #[must_use]
    pub fn matches(self, ty: &ResolvedTy) -> bool {
        let expected = match self {
            Self::Connection => "std.net.Connection",
            Self::Listener => "std.net.Listener",
            Self::TlsStream => "std.net.tls.TlsStream",
            Self::ReadFile => "std.fs.ReadFile",
            Self::WriteFile => "std.fs.WriteFile",
            Self::ReadDir => "std.fs.ReadDir",
            Self::WriteDir => "std.fs.WriteDir",
            Self::WebSocketServer => "std.net.websocket.Server",
            Self::WebSocketConnection => "std.net.websocket.Conn",
            Self::HttpServer => "std.net.http.server.Server",
            Self::HttpRequest => "std.net.http.server.Request",
            Self::HttpResponse => "std.net.http.client.Response",
            Self::QuicEndpoint => "std.net.quic.QUICEndpoint",
            Self::QuicConnection => "std.net.quic.QUICConnection",
            Self::QuicStream => "std.net.quic.QUICStream",
            Self::SmtpConnection => "std.net.smtp.Conn",
        };
        matches!(ty, ResolvedTy::Named { head, args, .. }
            if head.registry_key() == expected && args.is_empty())
    }

    #[must_use]
    pub fn of_ty(ty: &ResolvedTy) -> Option<Self> {
        [
            Self::Connection,
            Self::Listener,
            Self::TlsStream,
            Self::ReadFile,
            Self::WriteFile,
            Self::ReadDir,
            Self::WriteDir,
            Self::WebSocketServer,
            Self::WebSocketConnection,
            Self::HttpServer,
            Self::HttpRequest,
            Self::HttpResponse,
            Self::QuicEndpoint,
            Self::QuicConnection,
            Self::QuicStream,
            Self::SmtpConnection,
        ]
        .into_iter()
        .find(|kind| kind.matches(ty))
    }
}

/// How an owned operation result becomes the existing source extern result.
/// Restore the operation's error channel on the resume thread before allowing
/// the ordinary source wrapper to run. Cancellation follows task cleanup.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum AsyncIoResume {
    Unit,
    /// Transfer bytes on success; return empty bytes on ordinary I/O failure.
    Bytes,
    /// Return the successful byte count; return -1 on failure.
    WriteCount,
    /// Transfer an accepted connection; return the invalid handle on failure.
    Connection,
    /// The native library restores its diagnostics and writes the source result.
    Library(&'static str),
}

/// How long a native request needs a borrowed source argument.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum AsyncIoLoan {
    /// Submission copies the value into request-owned storage.
    UntilSubmitReturns,
    /// Keep the source resource alive until completion or cancellation detaches.
    UntilQuiescent,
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
pub enum AsyncIoOp {
    #[default]
    TcpRead,
    TcpWrite,
    TcpAccept,
    TcpConnect,
    TcpConnectTimeout,
    StdinReadLine,
    WaitForShutdown,
    SinkFinish,
    TlsConnect,
    TlsRead,
    TlsWrite,
    FileOpenRead,
    FileOpenWrite,
    DirectoryOpenReadFile,
    DirectoryOpenWriteFile,
    StreamOpenFile,
    FileRead,
    FileWrite,
    WebSocketAccept,
    WebSocketSendText,
    WebSocketSendBinary,
    WebSocketConnect,
    WebSocketRecv,
    HttpAccept,
    HttpRequestBody,
    HttpRespond,
    HttpSend,
    QuicConnect,
    QuicAccept,
    QuicEndpointEvent,
    QuicOpenStream,
    QuicAcceptStream,
    QuicConnectionEvent,
    QuicSend,
    QuicRecv,
    SmtpConnect,
    SmtpConnectTls,
    SmtpSend,
    SmtpSendHtml,
    SmtpSendOnce,
    SmtpSendHtmlOnce,
}

impl AsyncIoOp {
    #[must_use]
    pub const fn authority(self) -> crate::runtime_call::RuntimeAuthority {
        match self {
            Self::WaitForShutdown
            | Self::StdinReadLine
            | Self::TcpConnect
            | Self::TcpConnectTimeout
            | Self::FileOpenRead
            | Self::FileOpenWrite
            | Self::StreamOpenFile
            | Self::TlsConnect
            | Self::WebSocketConnect
            | Self::HttpSend
            | Self::SmtpConnect
            | Self::SmtpConnectTls
            | Self::SmtpSendOnce
            | Self::SmtpSendHtmlOnce => crate::runtime_call::RuntimeAuthority::Ambient,
            Self::TcpRead
            | Self::TcpWrite
            | Self::TcpAccept
            | Self::SinkFinish
            | Self::TlsRead
            | Self::TlsWrite
            | Self::DirectoryOpenReadFile
            | Self::DirectoryOpenWriteFile
            | Self::FileRead
            | Self::FileWrite
            | Self::WebSocketAccept
            | Self::WebSocketSendText
            | Self::WebSocketSendBinary
            | Self::WebSocketRecv
            | Self::HttpAccept
            | Self::HttpRequestBody
            | Self::HttpRespond
            | Self::QuicConnect
            | Self::QuicAccept
            | Self::QuicEndpointEvent
            | Self::QuicOpenStream
            | Self::QuicAcceptStream
            | Self::QuicConnectionEvent
            | Self::QuicSend
            | Self::QuicRecv
            | Self::SmtpSend
            | Self::SmtpSendHtml => crate::runtime_call::RuntimeAuthority::Service,
        }
    }

    #[must_use]
    pub const fn argument_loan(self) -> AsyncIoLoan {
        match self {
            Self::TcpConnect
            | Self::TcpConnectTimeout
            | Self::StdinReadLine
            | Self::WaitForShutdown
            | Self::DirectoryOpenReadFile
            | Self::DirectoryOpenWriteFile
            | Self::FileOpenRead
            | Self::FileOpenWrite
            | Self::StreamOpenFile
            | Self::TlsConnect
            | Self::TlsRead
            | Self::TlsWrite
            | Self::WebSocketAccept
            | Self::WebSocketSendText
            | Self::WebSocketSendBinary
            | Self::WebSocketConnect
            | Self::WebSocketRecv
            | Self::HttpAccept
            | Self::HttpRequestBody
            | Self::HttpRespond
            | Self::HttpSend
            | Self::SmtpConnect
            | Self::SmtpConnectTls
            | Self::SmtpSend
            | Self::SmtpSendHtml
            | Self::SmtpSendOnce
            | Self::SmtpSendHtmlOnce => AsyncIoLoan::UntilSubmitReturns,
            Self::TcpRead
            | Self::TcpWrite
            | Self::TcpAccept
            | Self::SinkFinish
            | Self::FileRead
            | Self::FileWrite
            | Self::QuicConnect
            | Self::QuicAccept
            | Self::QuicEndpointEvent
            | Self::QuicOpenStream
            | Self::QuicAcceptStream
            | Self::QuicConnectionEvent
            | Self::QuicSend
            | Self::QuicRecv => AsyncIoLoan::UntilQuiescent,
        }
    }
    #[must_use]
    pub const fn c_symbol(self) -> &'static str {
        match self {
            Self::TlsConnect => "hew_tls_connect",
            Self::TlsRead => "hew_tls_read_result",
            Self::TlsWrite => "hew_tls_write_result",
            Self::DirectoryOpenReadFile => "hew_dir_read_open_file",
            Self::DirectoryOpenWriteFile => "hew_dir_write_open_file",
            Self::FileOpenRead => "hew_file_open_read",
            Self::FileOpenWrite => "hew_file_open_write",
            Self::StreamOpenFile => "hew_stream_from_file_read",
            Self::FileRead => "hew_file_read_remaining",
            Self::FileWrite => "hew_file_write_handle",
            Self::SinkFinish => "hew_sink_finish",
            Self::TcpRead => "hew_tcp_read",
            Self::TcpWrite => "hew_tcp_write",
            Self::TcpAccept => "hew_tcp_accept",
            Self::TcpConnect => "hew_tcp_connect",
            Self::TcpConnectTimeout => "hew_tcp_connect_timeout",
            Self::WaitForShutdown => "hew_wait_for_shutdown",
            Self::StdinReadLine => "hew_stdin_read_line",
            Self::WebSocketAccept => "hew_ws_server_accept",
            Self::WebSocketSendText => "hew_ws_send_text",
            Self::WebSocketSendBinary => "hew_ws_send_binary",
            Self::WebSocketConnect => "hew_ws_connect",
            Self::WebSocketRecv => "hew_ws_recv_next",
            Self::HttpAccept => "hew_http_server_recv",
            Self::HttpRequestBody => "hew_http_request_body",
            Self::HttpRespond => "hew_http_respond",
            Self::HttpSend => "hew_http_request_hew",
            Self::QuicConnect => "hew_quic_endpoint_connect",
            Self::QuicAccept => "hew_quic_endpoint_accept",
            Self::QuicEndpointEvent => "hew_quic_endpoint_on_event",
            Self::QuicOpenStream => "hew_quic_conn_open_stream",
            Self::QuicAcceptStream => "hew_quic_conn_accept_stream",
            Self::QuicConnectionEvent => "hew_quic_conn_on_event",
            Self::QuicSend => "hew_quic_stream_send_timeout_hew",
            Self::QuicRecv => "hew_quic_stream_recv_timeout_hew",
            Self::SmtpConnect => "hew_smtp_connect",
            Self::SmtpConnectTls => "hew_smtp_connect_tls",
            Self::SmtpSend => "hew_smtp_send",
            Self::SmtpSendHtml => "hew_smtp_send_html",
            Self::SmtpSendOnce => "hew_smtp_send_once",
            Self::SmtpSendHtmlOnce => "hew_smtp_send_html_once",
        }
    }

    /// Compiler-private submission entry. Its inputs are borrowed for submit;
    /// connect inputs are copied by the operation, socket loans last to quiescence.
    #[must_use]
    pub const fn submit_symbol(self) -> &'static str {
        match self {
            Self::TlsConnect => "hew_async_tls_connect",
            Self::TlsRead => "hew_async_tls_read",
            Self::TlsWrite => "hew_async_tls_write",
            Self::DirectoryOpenReadFile => "hew_async_dir_read_open_file",
            Self::DirectoryOpenWriteFile => "hew_async_dir_write_open_file",
            Self::FileOpenRead => "hew_async_file_open_read",
            Self::FileOpenWrite => "hew_async_file_open_write",
            Self::StreamOpenFile => "hew_async_stream_open_file",
            Self::FileRead => "hew_async_file_read",
            Self::FileWrite => "hew_async_file_write",
            Self::SinkFinish => "hew_async_sink_finish",
            Self::TcpRead => "hew_async_tcp_read",
            Self::TcpWrite => "hew_async_tcp_write",
            Self::TcpAccept => "hew_async_tcp_accept",
            Self::TcpConnect => "hew_async_tcp_connect",
            Self::TcpConnectTimeout => "hew_async_tcp_connect_timeout",
            Self::WaitForShutdown => "hew_async_wait_for_shutdown",
            Self::StdinReadLine => "hew_async_stdin_read_line",
            Self::WebSocketAccept => "hew_async_ws_server_accept",
            Self::WebSocketSendText => "hew_async_ws_send_text",
            Self::WebSocketSendBinary => "hew_async_ws_send_binary",
            Self::WebSocketConnect => "hew_async_ws_connect",
            Self::WebSocketRecv => "hew_async_ws_recv",
            Self::HttpAccept => "hew_async_http_server_recv",
            Self::HttpRequestBody => "hew_async_http_request_body",
            Self::HttpRespond => "hew_async_http_respond",
            Self::HttpSend => "hew_async_http_send",
            Self::QuicConnect => "hew_async_quic_connect",
            Self::QuicAccept => "hew_async_quic_accept",
            Self::QuicEndpointEvent => "hew_async_quic_endpoint_event",
            Self::QuicOpenStream => "hew_async_quic_open_stream",
            Self::QuicAcceptStream => "hew_async_quic_accept_stream",
            Self::QuicConnectionEvent => "hew_async_quic_connection_event",
            Self::QuicSend => "hew_async_quic_send",
            Self::QuicRecv => "hew_async_quic_recv",
            Self::SmtpConnect => "hew_async_smtp_connect",
            Self::SmtpConnectTls => "hew_async_smtp_connect_tls",
            Self::SmtpSend => "hew_async_smtp_send",
            Self::SmtpSendHtml => "hew_async_smtp_send_html",
            Self::SmtpSendOnce => "hew_async_smtp_send_once",
            Self::SmtpSendHtmlOnce => "hew_async_smtp_send_html_once",
        }
    }

    #[must_use]
    pub const fn resume(self) -> AsyncIoResume {
        match self {
            Self::TcpRead | Self::StdinReadLine | Self::FileRead => AsyncIoResume::Bytes,
            Self::TcpAccept | Self::TcpConnect | Self::TcpConnectTimeout => {
                AsyncIoResume::Connection
            }
            Self::FileOpenRead | Self::DirectoryOpenReadFile => {
                AsyncIoResume::Library("hew_async_take_read_file")
            }
            Self::FileOpenWrite | Self::DirectoryOpenWriteFile => {
                AsyncIoResume::Library("hew_async_take_write_file")
            }
            Self::StreamOpenFile => AsyncIoResume::Library("hew_async_take_file_stream"),
            Self::TcpWrite | Self::FileWrite => AsyncIoResume::WriteCount,
            Self::WaitForShutdown | Self::SinkFinish => AsyncIoResume::Unit,
            Self::TlsConnect => AsyncIoResume::Library("hew_async_tls_take_connect"),
            Self::TlsRead => AsyncIoResume::Library("hew_async_tls_take_read"),
            Self::TlsWrite => AsyncIoResume::Library("hew_async_tls_take_write"),
            Self::WebSocketAccept => AsyncIoResume::Library("hew_async_ws_take_accept"),
            Self::WebSocketSendText | Self::WebSocketSendBinary => {
                AsyncIoResume::Library("hew_async_ws_take_send")
            }
            Self::WebSocketConnect => AsyncIoResume::Library("hew_async_ws_take_connect"),
            Self::WebSocketRecv => AsyncIoResume::Library("hew_async_ws_take_recv"),
            Self::HttpAccept => AsyncIoResume::Library("hew_async_http_take_request"),
            Self::HttpRequestBody => AsyncIoResume::Library("hew_async_http_take_body"),
            Self::HttpRespond => AsyncIoResume::Library("hew_async_http_take_respond"),
            Self::HttpSend => AsyncIoResume::Library("hew_async_http_take_response"),
            Self::QuicConnect | Self::QuicAccept => {
                AsyncIoResume::Library("hew_async_quic_take_connection")
            }
            Self::QuicOpenStream | Self::QuicAcceptStream => {
                AsyncIoResume::Library("hew_async_quic_take_stream")
            }
            Self::QuicEndpointEvent | Self::QuicConnectionEvent => {
                AsyncIoResume::Library("hew_async_quic_take_event")
            }
            Self::QuicSend => AsyncIoResume::Library("hew_async_quic_take_send"),
            Self::QuicRecv => AsyncIoResume::Library("hew_async_quic_take_recv"),
            Self::SmtpConnect | Self::SmtpConnectTls => {
                AsyncIoResume::Library("hew_async_smtp_take_connect")
            }
            Self::SmtpSend | Self::SmtpSendHtml | Self::SmtpSendOnce | Self::SmtpSendHtmlOnce => {
                AsyncIoResume::Library("hew_async_smtp_take_send")
            }
        }
    }

    #[must_use]
    pub fn from_c_symbol(symbol: &str) -> Option<Self> {
        Self::iter().find(|op| op.c_symbol() == symbol)
    }

    #[must_use]
    #[expect(
        clippy::too_many_lines,
        reason = "one authoritative typed contract per native I/O operation"
    )]
    pub const fn contract(self) -> RuntimeSemanticContract {
        use RuntimeResultEffect::{BitCopy, FreshOwned};
        use RuntimeValueKind::{Bytes, IoHandle, String, I32};
        const INTEGER: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: I32,
            effect: RuntimeArgumentEffect::Borrow,
        };
        const PATH: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: String,
            effect: RuntimeArgumentEffect::Borrow,
        };
        const DATA: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: Bytes,
            effect: RuntimeArgumentEffect::Borrow,
        };
        const CONNECTION: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: IoHandle(IoHandleKind::Connection),
            effect: RuntimeArgumentEffect::Borrow,
        };
        const LISTENER: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: IoHandle(IoHandleKind::Listener),
            effect: RuntimeArgumentEffect::Borrow,
        };
        const TLS: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: IoHandle(IoHandleKind::TlsStream),
            effect: RuntimeArgumentEffect::Borrow,
        };
        const WEBSOCKET: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: IoHandle(IoHandleKind::WebSocketConnection),
            effect: RuntimeArgumentEffect::Borrow,
        };
        const HTTP_REQUEST: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: IoHandle(IoHandleKind::HttpRequest),
            effect: RuntimeArgumentEffect::Borrow,
        };
        const QUIC_ENDPOINT: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: IoHandle(IoHandleKind::QuicEndpoint),
            effect: RuntimeArgumentEffect::Borrow,
        };
        const QUIC_CONNECTION: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: IoHandle(IoHandleKind::QuicConnection),
            effect: RuntimeArgumentEffect::Borrow,
        };
        const QUIC_STREAM: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: IoHandle(IoHandleKind::QuicStream),
            effect: RuntimeArgumentEffect::Borrow,
        };
        const QUIC_EVENT: RuntimeValueKind =
            RuntimeValueKind::NamedOpaque("std.net.quic.QUICEventHandle");
        const SMTP: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: IoHandle(IoHandleKind::SmtpConnection),
            effect: RuntimeArgumentEffect::Borrow,
        };
        const HEADERS: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: RuntimeValueKind::Applied(
                crate::BuiltinType::Vec,
                &[RuntimeValueKind::Tuple(&[String, String])],
            ),
            effect: RuntimeArgumentEffect::Borrow,
        };
        const READ_FILE: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: IoHandle(IoHandleKind::ReadFile),
            effect: RuntimeArgumentEffect::Borrow,
        };
        const WRITE_FILE: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: IoHandle(IoHandleKind::WriteFile),
            effect: RuntimeArgumentEffect::Borrow,
        };
        const TIMEOUT: RuntimeArgumentContract = RuntimeArgumentContract {
            ty: RuntimeValueKind::I64,
            effect: RuntimeArgumentEffect::Borrow,
        };
        // I/O errors belong to the source wrapper's Result/error channel,
        // not the logical-fault set on RuntimeSemanticContract.
        match self {
            Self::WebSocketSendText => {
                runtime_semantic_contract(&[WEBSOCKET, PATH], BitCopy(I32), &[])
            }
            Self::WebSocketSendBinary => {
                runtime_semantic_contract(&[WEBSOCKET, DATA], BitCopy(I32), &[])
            }
            Self::WebSocketConnect => runtime_semantic_contract(
                &[PATH, PATH, INTEGER, DATA, TIMEOUT, TIMEOUT],
                FreshOwned(WEBSOCKET.ty),
                &[],
            ),
            Self::WebSocketRecv => {
                runtime_semantic_contract(&[WEBSOCKET, TIMEOUT], BitCopy(I32), &[])
            }
            Self::WebSocketAccept => runtime_semantic_contract(
                &[RuntimeArgumentContract {
                    ty: IoHandle(IoHandleKind::WebSocketServer),
                    effect: RuntimeArgumentEffect::Borrow,
                }],
                FreshOwned(IoHandle(IoHandleKind::WebSocketConnection)),
                &[],
            ),
            Self::HttpAccept => runtime_semantic_contract(
                &[RuntimeArgumentContract {
                    ty: IoHandle(IoHandleKind::HttpServer),
                    effect: RuntimeArgumentEffect::Borrow,
                }],
                FreshOwned(HTTP_REQUEST.ty),
                &[],
            ),
            Self::HttpRequestBody => {
                runtime_semantic_contract(&[HTTP_REQUEST], FreshOwned(String), &[])
            }
            Self::HttpRespond => {
                runtime_semantic_contract(&[HTTP_REQUEST, INTEGER, PATH, PATH], BitCopy(I32), &[])
            }
            Self::HttpSend => runtime_semantic_contract(
                &[PATH, PATH, PATH, HEADERS],
                FreshOwned(IoHandle(IoHandleKind::HttpResponse)),
                &[],
            ),
            Self::QuicConnect => runtime_semantic_contract(
                &[QUIC_ENDPOINT, PATH, PATH],
                FreshOwned(QUIC_CONNECTION.ty),
                &[],
            ),
            Self::QuicAccept => {
                runtime_semantic_contract(&[QUIC_ENDPOINT], FreshOwned(QUIC_CONNECTION.ty), &[])
            }
            Self::QuicEndpointEvent => {
                runtime_semantic_contract(&[QUIC_ENDPOINT], BitCopy(QUIC_EVENT), &[])
            }
            Self::QuicOpenStream | Self::QuicAcceptStream => {
                runtime_semantic_contract(&[QUIC_CONNECTION], FreshOwned(QUIC_STREAM.ty), &[])
            }
            Self::QuicConnectionEvent => {
                runtime_semantic_contract(&[QUIC_CONNECTION], BitCopy(QUIC_EVENT), &[])
            }
            Self::QuicSend => {
                runtime_semantic_contract(&[QUIC_STREAM, DATA, INTEGER], BitCopy(I32), &[])
            }
            Self::QuicRecv => {
                runtime_semantic_contract(&[QUIC_STREAM, INTEGER], FreshOwned(Bytes), &[])
            }
            Self::SmtpConnect | Self::SmtpConnectTls => {
                runtime_semantic_contract(&[PATH, TIMEOUT, PATH, PATH], FreshOwned(SMTP.ty), &[])
            }
            Self::SmtpSend | Self::SmtpSendHtml => {
                runtime_semantic_contract(&[SMTP, PATH, PATH, PATH, PATH], BitCopy(I32), &[])
            }
            Self::SmtpSendOnce | Self::SmtpSendHtmlOnce => runtime_semantic_contract(
                &[PATH, TIMEOUT, PATH, PATH, PATH, PATH, PATH, PATH],
                BitCopy(I32),
                &[],
            ),
            Self::DirectoryOpenReadFile => runtime_semantic_contract(
                &[
                    RuntimeArgumentContract {
                        ty: IoHandle(IoHandleKind::ReadDir),
                        effect: RuntimeArgumentEffect::Borrow,
                    },
                    PATH,
                ],
                FreshOwned(READ_FILE.ty),
                &[],
            ),
            Self::DirectoryOpenWriteFile => runtime_semantic_contract(
                &[
                    RuntimeArgumentContract {
                        ty: IoHandle(IoHandleKind::WriteDir),
                        effect: RuntimeArgumentEffect::Borrow,
                    },
                    PATH,
                ],
                FreshOwned(WRITE_FILE.ty),
                &[],
            ),
            Self::FileOpenRead => runtime_semantic_contract(&[PATH], FreshOwned(READ_FILE.ty), &[]),
            Self::FileOpenWrite => {
                runtime_semantic_contract(&[PATH], FreshOwned(WRITE_FILE.ty), &[])
            }
            Self::StreamOpenFile => runtime_semantic_contract(
                &[PATH],
                FreshOwned(RuntimeValueKind::Applied(
                    crate::BuiltinType::Stream,
                    &[Bytes],
                )),
                &[],
            ),
            Self::FileRead => runtime_semantic_contract(&[READ_FILE], FreshOwned(Bytes), &[]),
            Self::FileWrite => runtime_semantic_contract(&[WRITE_FILE, DATA], BitCopy(I32), &[]),
            Self::TlsConnect => runtime_semantic_contract(
                &[PATH, INTEGER, INTEGER, DATA, TIMEOUT, TIMEOUT],
                FreshOwned(TLS.ty),
                &[],
            ),
            Self::TlsRead => runtime_semantic_contract(
                &[TLS, INTEGER],
                FreshOwned(RuntimeValueKind::Named("std.net.tls.TlsReadFfiResult")),
                &[],
            ),
            Self::TlsWrite => runtime_semantic_contract(
                &[TLS, DATA],
                BitCopy(RuntimeValueKind::Named("std.net.tls.TlsWriteFfiResult")),
                &[],
            ),
            Self::SinkFinish => runtime_semantic_contract(
                &[RuntimeArgumentContract {
                    ty: RuntimeValueKind::PipeHalf(crate::runtime_call::PipeHalfKind::Sink),
                    effect: RuntimeArgumentEffect::Borrow,
                }],
                RuntimeResultEffect::Unit,
                &[],
            ),
            Self::TcpRead => runtime_semantic_contract(&[CONNECTION], FreshOwned(Bytes), &[]),
            Self::WaitForShutdown => runtime_semantic_contract(&[], RuntimeResultEffect::Unit, &[]),
            Self::StdinReadLine => runtime_semantic_contract(&[], FreshOwned(Bytes), &[]),
            Self::TcpConnect => runtime_semantic_contract(
                &[PATH],
                FreshOwned(IoHandle(IoHandleKind::Connection)),
                &[],
            ),
            Self::TcpConnectTimeout => runtime_semantic_contract(
                &[PATH, INTEGER, INTEGER],
                FreshOwned(IoHandle(IoHandleKind::Connection)),
                &[],
            ),
            Self::TcpWrite => runtime_semantic_contract(&[CONNECTION, DATA], BitCopy(I32), &[]),
            Self::TcpAccept => runtime_semantic_contract(
                &[LISTENER],
                FreshOwned(IoHandle(IoHandleKind::Connection)),
                &[],
            ),
        }
    }
}

impl RuntimeCallFamily {
    /// The checker must first establish canonical module source provenance.
    #[expect(
        clippy::too_many_arguments,
        reason = "each part of the extern declaration is matched independently"
    )]
    #[must_use]
    pub fn matches_async_io_extern(
        self,
        defs: &crate::DefTable,
        module: &str,
        declaration: &str,
        symbol: &str,
        params: &[ResolvedTy],
        result: &ResolvedTy,
        consuming: &[bool],
    ) -> bool {
        let Self::AsyncIo(op) = self else {
            return false;
        };
        let owner = match op {
            AsyncIoOp::TcpRead
            | AsyncIoOp::TcpWrite
            | AsyncIoOp::TcpAccept
            | AsyncIoOp::TcpConnect
            | AsyncIoOp::TcpConnectTimeout => "std.net",
            AsyncIoOp::WaitForShutdown => "std.os",
            AsyncIoOp::StdinReadLine => "std.io",
            AsyncIoOp::StreamOpenFile | AsyncIoOp::SinkFinish => "std.stream",
            AsyncIoOp::TlsConnect | AsyncIoOp::TlsRead | AsyncIoOp::TlsWrite => "std.net.tls",
            AsyncIoOp::DirectoryOpenReadFile
            | AsyncIoOp::DirectoryOpenWriteFile
            | AsyncIoOp::FileOpenRead
            | AsyncIoOp::FileOpenWrite
            | AsyncIoOp::FileRead
            | AsyncIoOp::FileWrite => "std.fs",
            AsyncIoOp::WebSocketAccept
            | AsyncIoOp::WebSocketSendText
            | AsyncIoOp::WebSocketSendBinary
            | AsyncIoOp::WebSocketConnect
            | AsyncIoOp::WebSocketRecv => "std.net.websocket",
            AsyncIoOp::HttpAccept | AsyncIoOp::HttpRequestBody | AsyncIoOp::HttpRespond => {
                "std.net.http.server"
            }
            AsyncIoOp::HttpSend => "std.net.http.client",
            AsyncIoOp::QuicConnect
            | AsyncIoOp::QuicAccept
            | AsyncIoOp::QuicEndpointEvent
            | AsyncIoOp::QuicOpenStream
            | AsyncIoOp::QuicAcceptStream
            | AsyncIoOp::QuicConnectionEvent
            | AsyncIoOp::QuicSend
            | AsyncIoOp::QuicRecv => "std.net.quic",
            AsyncIoOp::SmtpConnect
            | AsyncIoOp::SmtpConnectTls
            | AsyncIoOp::SmtpSend
            | AsyncIoOp::SmtpSendHtml
            | AsyncIoOp::SmtpSendOnce
            | AsyncIoOp::SmtpSendHtmlOnce => "std.net.smtp",
        };
        module == owner
            && symbol == op.c_symbol()
            && declaration == format!("{owner}.{symbol}")
            && op.contract().matches_signature(defs, params, result)
            && consuming.len() == params.len()
            && consuming.iter().all(|consumes| !consumes)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn handle(name: &str) -> ResolvedTy {
        ResolvedTy::opaque_for_test(name, vec![])
    }

    #[test]
    #[expect(
        clippy::too_many_lines,
        reason = "all extern cases share one provenance and borrowing oracle"
    )]
    fn native_io_externs_require_exact_owner_signature_and_borrow_contract() {
        let connection = handle("std.net.Connection");
        let listener = handle("std.net.Listener");
        for (op, module, params, result) in [
            (
                AsyncIoOp::WaitForShutdown,
                "std.os",
                vec![],
                ResolvedTy::Unit,
            ),
            (
                AsyncIoOp::DirectoryOpenReadFile,
                "std.fs",
                vec![handle("std.fs.ReadDir"), ResolvedTy::String],
                handle("std.fs.ReadFile"),
            ),
            (
                AsyncIoOp::DirectoryOpenWriteFile,
                "std.fs",
                vec![handle("std.fs.WriteDir"), ResolvedTy::String],
                handle("std.fs.WriteFile"),
            ),
            (
                AsyncIoOp::FileOpenRead,
                "std.fs",
                vec![ResolvedTy::String],
                handle("std.fs.ReadFile"),
            ),
            (
                AsyncIoOp::FileOpenWrite,
                "std.fs",
                vec![ResolvedTy::String],
                handle("std.fs.WriteFile"),
            ),
            (
                AsyncIoOp::StreamOpenFile,
                "std.stream",
                vec![ResolvedTy::String],
                ResolvedTy::named_builtin(crate::BuiltinType::Stream, vec![ResolvedTy::Bytes]),
            ),
            (
                AsyncIoOp::TcpRead,
                "std.net",
                vec![connection.clone()],
                ResolvedTy::Bytes,
            ),
            (
                AsyncIoOp::TcpWrite,
                "std.net",
                vec![connection.clone(), ResolvedTy::Bytes],
                ResolvedTy::I32,
            ),
            (AsyncIoOp::TcpAccept, "std.net", vec![listener], connection),
            (
                AsyncIoOp::WebSocketAccept,
                "std.net.websocket",
                vec![handle("std.net.websocket.Server")],
                handle("std.net.websocket.Conn"),
            ),
            (
                AsyncIoOp::WebSocketSendText,
                "std.net.websocket",
                vec![handle("std.net.websocket.Conn"), ResolvedTy::String],
                ResolvedTy::I32,
            ),
            (
                AsyncIoOp::WebSocketSendBinary,
                "std.net.websocket",
                vec![handle("std.net.websocket.Conn"), ResolvedTy::Bytes],
                ResolvedTy::I32,
            ),
            (
                AsyncIoOp::StdinReadLine,
                "std.io",
                vec![],
                ResolvedTy::Bytes,
            ),
        ] {
            let family = RuntimeCallFamily::AsyncIo(op);
            let declaration = format!("{module}.{}", op.c_symbol());
            let borrowed = vec![false; params.len()];
            assert!(
                family.matches_async_io_extern(
                    &crate::DefTable::new(),
                    module,
                    &declaration,
                    op.c_symbol(),
                    &params,
                    &result,
                    &borrowed
                ),
                "{op:?}"
            );
            assert!(!family.matches_async_io_extern(
                &crate::DefTable::new(),
                "user.net",
                &declaration,
                op.c_symbol(),
                &params,
                &result,
                &borrowed
            ));
            assert!(!family.matches_async_io_extern(
                &crate::DefTable::new(),
                module,
                "other.declaration",
                op.c_symbol(),
                &params,
                &result,
                &borrowed
            ));
            assert!(!family.matches_async_io_extern(
                &crate::DefTable::new(),
                module,
                &declaration,
                op.c_symbol(),
                &params,
                &ResolvedTy::Bool,
                &borrowed
            ));
            assert!(
                params.is_empty()
                    || !family.matches_async_io_extern(
                        &crate::DefTable::new(),
                        module,
                        &declaration,
                        op.c_symbol(),
                        &params,
                        &result,
                        &vec![true; params.len()]
                    )
            );
        }
        let forged = handle("user.Connection");
        assert!(!AsyncIoOp::TcpRead.contract().matches_signature(
            &crate::DefTable::new(),
            &[forged],
            &ResolvedTy::Bytes
        ));
    }

    #[test]
    fn accept_retains_the_listener_loan_and_returns_an_independent_connection() {
        let listener = handle("std.net.Listener");
        let connection = handle("std.net.Connection");
        let contract = AsyncIoOp::TcpAccept.contract();
        let instantiated = contract
            .instantiate(
                &crate::DefTable::new(),
                std::slice::from_ref(&listener),
                &connection,
            )
            .unwrap();
        assert_eq!(instantiated.result_ty, connection);
        assert!(!contract.matches_signature(
            &crate::DefTable::new(),
            std::slice::from_ref(&listener),
            &listener
        ));
        assert_eq!(contract.arguments[0].effect, RuntimeArgumentEffect::Borrow);
        assert_eq!(
            AsyncIoOp::TcpAccept.argument_loan(),
            AsyncIoLoan::UntilQuiescent
        );
        assert_eq!(
            AsyncIoOp::TcpConnect.argument_loan(),
            AsyncIoLoan::UntilSubmitReturns
        );
    }
}
