//! Hew runtime: SMTP email sending via lettre.
//!
//! Provides SMTP client functionality for compiled Hew programs.
//! Text arguments and results use managed UTF-8 strings; connection handles
//! are `Box`-allocated so callers can free them with the corresponding free
//! function. Null is the canonical empty string.
use hew_cabi::string::{string_as_str, string_from_str, HewString};
use hew_runtime::async_io::library::{
    submit_blocking_job, take_library_result, LibraryOperation, OperationKind, CANCELLED_ERRNO,
};
use hew_runtime::async_io::{AsyncIoStatus, HewAsyncIo};
use hew_runtime::wake::HewWaker;
use std::time::Duration;

use lettre::message::{header::ContentType, Mailbox};
use lettre::transport::smtp::authentication::Credentials;
use lettre::{Message, SmtpTransport, Transport};

/// Structured error-kind tags for [`hew_smtp_last_error_kind`].
///
/// Mirrors the `SMTP_ERR_*` constants in `std/net/smtp/smtp.hew`.
const SMTP_ERR_NONE: i32 = 0;
const SMTP_ERR_INVALID_INPUT: i32 = 1;
const SMTP_ERR_CONNECT: i32 = 2;
const SMTP_ERR_AUTH_FAILED: i32 = 3;
const SMTP_ERR_TRANSIENT: i32 = 4;
const SMTP_ERR_PERMANENT: i32 = 5;
const SMTP_ERR_TIMED_OUT: i32 = 6;
const SMTP_ERR_CANCELLED: i32 = 7;

/// Pack `(kind, code)` into the actor-scoped `i64` slot on `ErrorSlotKind::Smtp`.
///
/// The low 8 bits store the `SMTP_ERR_*` kind tag (`0..=7`), and bits `8..24`
/// store the 3-digit SMTP reply code (`0..=65535`). Packing into the existing
/// actor-scoped `errno` slot guarantees that `hew_smtp_last_error`,
/// `hew_smtp_last_error_kind`, `hew_smtp_last_error_code` and
/// `hew_smtp_was_cancelled` stay coherent when an actor migrates across worker
/// threads and are reclaimed automatically on actor cleanup.
fn pack_smtp_meta(kind: i32, code: i64) -> i64 {
    let kind_bits = i64::from(kind) & 0xFF;
    let code_bits = (code & 0xFFFF) << 8;
    kind_bits | code_bits
}

fn unpack_smtp_kind(packed: i64) -> i32 {
    i32::try_from(packed & 0xFF).unwrap_or(SMTP_ERR_NONE)
}

fn unpack_smtp_code(packed: i64) -> i64 {
    (packed >> 8) & 0xFFFF
}

/// Structured SMTP failure preserved from validation or `lettre`.
#[derive(Debug, Clone, PartialEq, Eq)]
struct SmtpFailure {
    kind: i32,
    code: i64,
    message: String,
}

impl SmtpFailure {
    fn new(kind: i32, code: i64, message: impl Into<String>) -> Self {
        Self {
            kind,
            code,
            message: message.into(),
        }
    }

    fn invalid_input(message: impl Into<String>) -> Self {
        Self::new(SMTP_ERR_INVALID_INPUT, 0, message)
    }

    fn connect(message: impl Into<String>) -> Self {
        Self::new(SMTP_ERR_CONNECT, 0, message)
    }

    fn cancelled(message: impl Into<String>) -> Self {
        Self::new(SMTP_ERR_CANCELLED, 0, message)
    }
}

fn has_io_timeout_source(err: &(dyn std::error::Error + 'static)) -> bool {
    let mut current = err.source();
    while let Some(source) = current {
        if let Some(io_err) = source.downcast_ref::<std::io::Error>() {
            if matches!(
                io_err.kind(),
                std::io::ErrorKind::TimedOut | std::io::ErrorKind::WouldBlock
            ) {
                return true;
            }
        }
        current = source.source();
    }
    false
}

/// Classify a `lettre::transport::smtp::Error` into `(kind, smtp_status_code)`.
fn classify_lettre_error(err: &lettre::transport::smtp::Error) -> (i32, i64) {
    if err.is_timeout() || has_io_timeout_source(err) {
        return (SMTP_ERR_TIMED_OUT, 0);
    }
    if let Some(code) = err.status() {
        let code_num = i64::from(u16::from(code));
        // RFC 4954 permanent authentication rejections.
        if matches!(code_num, 530 | 534 | 535 | 538) {
            return (SMTP_ERR_AUTH_FAILED, code_num);
        }
        if err.is_transient() {
            return (SMTP_ERR_TRANSIENT, code_num);
        }
        if err.is_permanent() {
            return (SMTP_ERR_PERMANENT, code_num);
        }
    }
    if err.is_client() {
        let lower = err.to_string().to_ascii_lowercase();
        if lower.contains("authentication mechanism") || lower.contains("auth challenge") {
            return (SMTP_ERR_AUTH_FAILED, 0);
        }
    }
    (SMTP_ERR_CONNECT, 0)
}

fn set_smtp_last_error(failure: &SmtpFailure) {
    hew_runtime::parse_error_slot::set_error_with_errno(
        hew_runtime::parse_error_slot::ErrorSlotKind::Smtp,
        pack_smtp_meta(failure.kind, failure.code),
        failure.message.clone(),
    );
}

fn clear_smtp_last_error() {
    hew_runtime::parse_error_slot::clear_error(hew_runtime::parse_error_slot::ErrorSlotKind::Smtp);
}

fn get_smtp_last_error() -> String {
    hew_runtime::parse_error_slot::get_error(hew_runtime::parse_error_slot::ErrorSlotKind::Smtp)
        .unwrap_or_default()
}

fn smtp_error_result(failure: &SmtpFailure) -> i32 {
    set_smtp_last_error(failure);
    -1
}

/// Opaque SMTP connection handle.
///
/// Returned by a connect. Must be closed with [`hew_smtp_close`].
pub struct HewSmtpConn {
    transport: SmtpTransport,
}

/// Return this actor's last SMTP client error.
///
/// Returns an empty string when no SMTP client error has been recorded.
#[no_mangle]
pub extern "C" fn hew_smtp_last_error() -> *mut HewString {
    string_from_str(&get_smtp_last_error())
}

/// Return the structured error-kind tag for this actor's last SMTP error, or
/// `0` (`SMTP_ERR_NONE`) when no classified SMTP error has been recorded.
#[no_mangle]
pub extern "C" fn hew_smtp_last_error_kind() -> i32 {
    unpack_smtp_kind(hew_runtime::parse_error_slot::get_errno(
        hew_runtime::parse_error_slot::ErrorSlotKind::Smtp,
    ))
}

/// Return the SMTP server reply status code (e.g. `421`, `535`, `550`) for
/// this actor's last SMTP error, or `0` when the failure carried no reply code.
#[no_mangle]
pub extern "C" fn hew_smtp_last_error_code() -> i64 {
    unpack_smtp_code(hew_runtime::parse_error_slot::get_errno(
        hew_runtime::parse_error_slot::ErrorSlotKind::Smtp,
    ))
}

impl std::fmt::Debug for HewSmtpConn {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewSmtpConn").finish_non_exhaustive()
    }
}

/// Upper bound on how long a connect probe may block.
///
/// `connect` must prove the server is reachable and speaking SMTP before it
/// hands back a connection, and proving that means a real round trip. The
/// bound keeps an unreachable host from stalling the caller indefinitely.
const SMTP_CONNECT_TIMEOUT: Duration = Duration::from_secs(10);

/// Apply optional credentials and port to an SMTP transport builder.
fn configure_builder(
    builder: lettre::transport::smtp::SmtpTransportBuilder,
    port: u16,
    user: Option<&str>,
    pass: Option<&str>,
) -> SmtpTransport {
    let builder = builder.port(port).timeout(Some(SMTP_CONNECT_TIMEOUT));
    let builder = if let (Some(u), Some(p)) = (user, pass) {
        builder.credentials(Credentials::new(u.to_owned(), p.to_owned()))
    } else {
        builder
    };
    builder.build()
}

/// Open a connection to the configured server and exchange one command.
///
/// `SmtpTransport` is lazy: building it performs no I/O, so a transport for an
/// unreachable host is indistinguishable from a working one until the first
/// send. `test_connection` opens the connection and issues a `NOOP`, which is
/// what makes a connect failure observable at connect time.
fn probe_transport(transport: &SmtpTransport, host: &str, port: u16) -> Result<(), SmtpFailure> {
    match transport.test_connection() {
        Ok(true) => Ok(()),
        Ok(false) => Err(SmtpFailure::connect(format!(
            "SMTP connect failed: server at `{host}:{port}` did not accept the connection probe"
        ))),
        Err(err) => {
            let (kind, code) = classify_lettre_error(&err);
            Err(SmtpFailure::new(
                kind,
                code,
                format!("SMTP connect failed: cannot reach `{host}:{port}`: {err}"),
            ))
        }
    }
}

/// Report whether `conn` is backed by a probed connection.
///
/// A failed connect returns null, which is otherwise indistinguishable from a
/// live connection until the first send.
///
/// # Safety
///
/// `conn` must be null or a pointer a connect returned.
#[no_mangle]
pub unsafe extern "C" fn hew_smtp_conn_is_valid(conn: *const HewSmtpConn) -> bool {
    !conn.is_null()
}

fn normalize_port(port: i64) -> Option<u16> {
    u16::try_from(port).ok()
}

/// Treat the managed-string canonical empty as "not provided".
///
/// A managed empty string and a null handle are indistinguishable, so an
/// explicit empty username/password now reads as "no credentials given" too
/// — the previous C-string contract could tell an empty string from null and
/// would build `Credentials("", "")` for the former; that distinction cannot
/// exist under the managed carrier.
fn non_empty(text: &str) -> Option<&str> {
    (!text.is_empty()).then_some(text)
}

/// How a connection is protected.
#[derive(Clone, Copy)]
enum Security {
    StartTls,
    ImplicitTls,
}

/// A server and the account to use on it.
struct Account {
    host: String,
    port: i64,
    user: String,
    pass: String,
}

impl Account {
    /// # Safety
    /// Each string is null (canonical empty) or a live managed string handle.
    unsafe fn copy(
        host: *const HewString,
        port: i64,
        user: *const HewString,
        pass: *const HewString,
    ) -> Self {
        // SAFETY: the caller lends the strings for this call.
        unsafe {
            Self {
                host: string_as_str(host).to_owned(),
                port,
                user: string_as_str(user).to_owned(),
                pass: string_as_str(pass).to_owned(),
            }
        }
    }

    /// Open a connection and prove that the server speaks SMTP. `port` is
    /// `i64` so an out-of-range value is rejected here rather than narrowed by
    /// a lossy cast first.
    fn connect(&self, security: Security) -> Result<SmtpTransport, SmtpFailure> {
        let (host, port) = (self.host.as_str(), self.port);
        let Some(port) = normalize_port(port) else {
            return Err(SmtpFailure::invalid_input(format!(
                "SMTP connect failed: port {port} out of range (must be 0..=65535)"
            )));
        };
        if host.is_empty() {
            return Err(SmtpFailure::invalid_input(
                "SMTP connect failed: host is empty",
            ));
        }
        let builder = match security {
            Security::StartTls => SmtpTransport::starttls_relay(host),
            Security::ImplicitTls => SmtpTransport::relay(host),
        };
        let builder = builder.map_err(|err| {
            let (kind, code) = classify_lettre_error(&err);
            SmtpFailure::new(
                kind,
                code,
                format!("SMTP connect failed: could not initialize relay for host `{host}`: {err}"),
            )
        })?;
        // An empty value means "no credentials" (see `non_empty`).
        let transport =
            configure_builder(builder, port, non_empty(&self.user), non_empty(&self.pass));
        probe_transport(&transport, host, port)?;
        Ok(transport)
    }
}

/// One message to send.
struct Mail {
    from: String,
    to: String,
    subject: String,
    body: String,
    html: bool,
}

impl Mail {
    /// # Safety
    /// Each string is null (canonical empty) or a live managed string handle.
    unsafe fn copy(
        from: *const HewString,
        to: *const HewString,
        subject: *const HewString,
        body: *const HewString,
        html: bool,
    ) -> Self {
        // SAFETY: the caller lends the strings for this call.
        unsafe {
            Self {
                from: string_as_str(from).to_owned(),
                to: string_as_str(to).to_owned(),
                subject: string_as_str(subject).to_owned(),
                body: string_as_str(body).to_owned(),
                html,
            }
        }
    }

    /// The message, unless an address cannot be parsed or subject and body are
    /// both empty.
    fn build(&self) -> Result<Message, SmtpFailure> {
        let from_mbox: Mailbox = self.from.parse().map_err(|err| {
            SmtpFailure::invalid_input(format!(
                "SMTP message build failed: could not parse from address `{}`: {err}",
                self.from
            ))
        })?;
        let to_mbox: Mailbox = self.to.parse().map_err(|err| {
            SmtpFailure::invalid_input(format!(
                "SMTP message build failed: could not parse to address `{}`: {err}",
                self.to
            ))
        })?;
        if self.subject.is_empty() && self.body.is_empty() {
            return Err(SmtpFailure::invalid_input(
                "SMTP message build failed: subject and body cannot both be empty",
            ));
        }
        let builder = Message::builder()
            .from(from_mbox)
            .to(to_mbox)
            .subject(self.subject.as_str());
        if self.html {
            builder
                .header(ContentType::TEXT_HTML)
                .body(self.body.clone())
                .map_err(|err| {
                    SmtpFailure::invalid_input(format!("SMTP HTML message build failed: {err}"))
                })
        } else {
            builder
                .header(ContentType::TEXT_PLAIN)
                .body(self.body.clone())
                .map_err(|err| {
                    SmtpFailure::invalid_input(format!(
                        "SMTP plain-text message build failed: {err}"
                    ))
                })
        }
    }

    fn send(&self, transport: &SmtpTransport, operation: Option<&LibraryOperation<Sent>>) -> Sent {
        let call = if self.html {
            "hew_smtp_send_html"
        } else {
            "hew_smtp_send"
        };
        let message = self.build()?;
        // Connecting and preparing the message can exhaust the budget.
        if operation.is_some_and(|operation| !operation.can_start()) {
            return Err(SmtpFailure::cancelled("SMTP send stopped before delivery"));
        }
        transport.send(&message).map(|_| ()).map_err(|err| {
            let (kind, code) = classify_lettre_error(&err);
            SmtpFailure::new(kind, code, format!("{call}: send failed: {err}"))
        })
    }
}

/// Hand a connection to the program, or null with this actor's error set.
fn publish_connect(connected: Result<SmtpTransport, SmtpFailure>) -> *mut HewSmtpConn {
    match connected {
        Ok(transport) => {
            clear_smtp_last_error();
            Box::into_raw(Box::new(HewSmtpConn { transport }))
        }
        Err(failure) => {
            set_smtp_last_error(&failure);
            std::ptr::null_mut()
        }
    }
}

/// 0, or -1 with this actor's error set.
fn publish_send(sent: Result<(), SmtpFailure>) -> i32 {
    match sent {
        Ok(()) => {
            clear_smtp_last_error();
            0
        }
        Err(failure) => smtp_error_result(&failure),
    }
}

/// The transport of a live connection.
///
/// # Safety
/// `conn` is null or a live connection.
unsafe fn transport_of(conn: *const HewSmtpConn) -> Result<SmtpTransport, SmtpFailure> {
    // SAFETY: the caller lends the connection for this call.
    unsafe { conn.as_ref() }
        .map(|conn| conn.transport.clone())
        .ok_or_else(|| SmtpFailure::invalid_input("SMTP send failed: connection pointer is null"))
}

type Connected = Result<SmtpTransport, SmtpFailure>;
type Sent = Result<(), SmtpFailure>;

/// Start a connect that holds no scheduler thread.
///
/// # Safety
/// Every string is null or live, and `waker` is null or live, during submission.
unsafe fn start_connect(
    host: *const HewString,
    port: i64,
    user: *const HewString,
    pass: *const HewString,
    security: Security,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller lends its inputs through submission.
    unsafe {
        let account = Account::copy(host, port, user, pass);
        submit_blocking_job(
            waker,
            OperationKind::Connect,
            move |_: &LibraryOperation<Connected>| account.connect(security),
        )
    }
}

/// Connect to an SMTP server using STARTTLS. `user` and `pass` may be empty
/// for an unauthenticated connection.
///
/// # Safety
/// Every string is null or live, and `waker` is null or live, during submission.
#[no_mangle]
pub unsafe extern "C" fn hew_async_smtp_connect(
    host: *const HewString,
    port: i64,
    user: *const HewString,
    pass: *const HewString,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: forwarded from the caller's contract.
    unsafe { start_connect(host, port, user, pass, Security::StartTls, waker) }
}

/// Connect to an SMTP server using implicit TLS (typically port 465).
///
/// # Safety
/// As [`hew_async_smtp_connect`].
#[no_mangle]
pub unsafe extern "C" fn hew_async_smtp_connect_tls(
    host: *const HewString,
    port: i64,
    user: *const HewString,
    pass: *const HewString,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: forwarded from the caller's contract.
    unsafe { start_connect(host, port, user, pass, Security::ImplicitTls, waker) }
}

/// Start a send on a connection the caller holds.
///
/// # Safety
/// `conn` and every string are null or live, and `waker` is null or live,
/// during submission.
unsafe fn start_send(
    conn: *const HewSmtpConn,
    mail: Mail,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller lends its inputs through submission.
    unsafe {
        let transport = transport_of(conn);
        submit_blocking_job(
            waker,
            OperationKind::Socket,
            move |operation: &LibraryOperation<Sent>| mail.send(&transport?, Some(operation)),
        )
    }
}

/// Send a plain-text email.
///
/// # Safety
/// `conn` and every string are null or live, and `waker` is null or live,
/// during submission.
#[no_mangle]
pub unsafe extern "C" fn hew_async_smtp_send(
    conn: *const HewSmtpConn,
    from: *const HewString,
    to: *const HewString,
    subject: *const HewString,
    body: *const HewString,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: forwarded from the caller's contract.
    unsafe { start_send(conn, Mail::copy(from, to, subject, body, false), waker) }
}

/// Send an HTML email.
///
/// # Safety
/// As [`hew_async_smtp_send`].
#[no_mangle]
pub unsafe extern "C" fn hew_async_smtp_send_html(
    conn: *const HewSmtpConn,
    from: *const HewString,
    to: *const HewString,
    subject: *const HewString,
    html: *const HewString,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: forwarded from the caller's contract.
    unsafe { start_send(conn, Mail::copy(from, to, subject, html, true), waker) }
}

/// Start a send on a connection of its own.
///
/// # Safety
/// `waker` is null or live during submission.
unsafe fn start_send_once(
    account: Account,
    mail: Mail,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller lends the descriptor; the job owns its inputs.
    unsafe {
        submit_blocking_job(
            waker,
            OperationKind::Connect,
            move |operation: &LibraryOperation<Sent>| {
                mail.send(&account.connect(Security::StartTls)?, Some(operation))
            },
        )
    }
}

/// Connect using STARTTLS, send one plain-text email, and close the connection.
///
/// # Safety
/// Every string is null or live, and `waker` is null or live, during submission.
#[no_mangle]
pub unsafe extern "C" fn hew_async_smtp_send_once(
    host: *const HewString,
    port: i64,
    user: *const HewString,
    pass: *const HewString,
    from: *const HewString,
    to: *const HewString,
    subject: *const HewString,
    body: *const HewString,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: forwarded from the caller's contract.
    unsafe {
        let mail = Mail::copy(from, to, subject, body, false);
        start_send_once(Account::copy(host, port, user, pass), mail, waker)
    }
}

/// Connect using STARTTLS, send one HTML email, and close the connection.
///
/// # Safety
/// As [`hew_async_smtp_send_once`].
#[no_mangle]
pub unsafe extern "C" fn hew_async_smtp_send_html_once(
    host: *const HewString,
    port: i64,
    user: *const HewString,
    pass: *const HewString,
    from: *const HewString,
    to: *const HewString,
    subject: *const HewString,
    html: *const HewString,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: forwarded from the caller's contract.
    unsafe {
        let mail = Mail::copy(from, to, subject, html, true);
        start_send_once(Account::copy(host, port, user, pass), mail, waker)
    }
}

/// Why the runtime ended `operation` before its job answered, or `None` when it
/// did not fail.
///
/// # Safety
/// `operation` is a live request.
unsafe fn operation_failure(operation: *const HewAsyncIo, prefix: &str) -> Option<SmtpFailure> {
    // SAFETY: the caller owns the live request.
    let status = unsafe { hew_runtime::async_io::hew_async_io_restore_error(operation) };
    (status == AsyncIoStatus::Error as i32).then(|| {
        let (kind, errno) = hew_runtime::stream_error::take_last_error_kind_and_errno();
        let reason = hew_runtime::stream_error::take_last_error().unwrap_or_default();
        let message = format!("{prefix}: {reason}");
        if kind == hew_runtime::stream_error::IO_ERROR_KIND_TIMED_OUT {
            SmtpFailure::new(SMTP_ERR_TIMED_OUT, 0, message)
        } else if errno == CANCELLED_ERRNO {
            SmtpFailure::cancelled(message)
        } else {
            SmtpFailure::connect(message)
        }
    })
}

/// Whether a shutdown request refused this actor's last SMTP operation.
#[no_mangle]
pub extern "C" fn hew_smtp_was_cancelled() -> bool {
    hew_smtp_last_error_kind() == SMTP_ERR_CANCELLED
}

/// Take a connection, or null with this actor's error set.
///
/// # Safety
/// `operation` is a live connect and `out` is writable pointer storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_smtp_take_connect(
    operation: *const HewAsyncIo,
    out: *mut *mut HewSmtpConn,
) -> i32 {
    // SAFETY: the caller owns the matching request and its output storage.
    unsafe {
        let connected = match take_library_result::<Connected>(operation) {
            Some(connected) => connected,
            None => match operation_failure(operation, "SMTP connect failed") {
                Some(failure) => Err(failure),
                None => return 0,
            },
        };
        *out = publish_connect(connected);
    }
    1
}

/// Take a send's answer: 0, or -1 with this actor's error set.
///
/// # Safety
/// `operation` is a live send and `out` is writable i32 storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_smtp_take_send(
    operation: *const HewAsyncIo,
    out: *mut i32,
) -> i32 {
    // SAFETY: the caller owns the matching request and its output storage.
    unsafe {
        let sent = match take_library_result::<Sent>(operation) {
            Some(sent) => sent,
            None => match operation_failure(operation, "SMTP send failed") {
                Some(failure) => Err(failure),
                None => return 0,
            },
        };
        *out = publish_send(sent);
    }
    1
}

/// Close and free an SMTP connection.
///
/// # Safety
///
/// `conn` must be a pointer a connect returned, and must not have been freed
/// already. Null is accepted and ignored.
#[no_mangle]
pub unsafe extern "C" fn hew_smtp_close(conn: *mut HewSmtpConn) {
    if conn.is_null() {
        return;
    }
    // SAFETY: conn was allocated with Box::into_raw by its connect.
    let _ = unsafe { Box::from_raw(conn) };
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_operation::Pending;
    use crate::test_string::ManagedString;
    use hew_cabi::string::string_release;
    use lettre::transport::smtp::client::Tls;
    use std::io::{BufRead, BufReader, Read, Write};
    use std::net::TcpListener;
    use std::ptr;

    #[test]
    fn expired_smtp_connect_reports_timeout() {
        // SAFETY: null strings mean empty inputs and the adapter matches the job.
        unsafe {
            let operation = Pending::expired(|waker| {
                hew_async_smtp_connect(ptr::null(), 0, ptr::null(), ptr::null(), waker)
            });
            assert!(operation
                .take(ptr::null_mut(), hew_async_smtp_take_connect)
                .is_null());
        }
        assert_eq!(hew_smtp_last_error_kind(), SMTP_ERR_TIMED_OUT);
    }

    fn make_test_conn() -> *mut HewSmtpConn {
        Box::into_raw(Box::new(HewSmtpConn {
            transport: SmtpTransport::unencrypted_localhost(),
        }))
    }

    /// Last-error accessor returns "" (null) with no error recorded; a
    /// non-empty result is a live managed string owner this helper releases.
    fn last_error_text() -> String {
        let err = hew_smtp_last_error();
        // SAFETY: `err` is null (canonical empty) or a live managed owner
        // returned by `hew_smtp_last_error`.
        let text = unsafe { string_as_str(err) }.to_owned();
        // SAFETY: `err` is the owner this call just produced; releasing is a
        // no-op when it is null.
        unsafe { string_release(err) };
        text
    }

    #[test]
    fn connection_probe_rejects_a_reachable_server_that_refuses_noop() {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback SMTP oracle");
        let port = listener.local_addr().expect("listener address").port();
        let server = std::thread::spawn(move || {
            let (mut stream, _) = listener.accept().expect("accept SMTP probe");
            stream
                .set_read_timeout(Some(Duration::from_secs(2)))
                .expect("set read timeout");
            stream
                .set_write_timeout(Some(Duration::from_secs(2)))
                .expect("set write timeout");
            stream.write_all(b"220 oracle ESMTP\r\n").expect("greeting");

            let mut reader = BufReader::new(stream.try_clone().expect("clone stream"));
            let mut line = String::new();
            reader.read_line(&mut line).expect("read EHLO");
            assert!(line.starts_with("EHLO "), "unexpected command: {line:?}");
            stream
                .write_all(b"250-oracle\r\n250 HELP\r\n")
                .expect("EHLO response");

            line.clear();
            reader.read_line(&mut line).expect("read NOOP");
            assert_eq!(line, "NOOP\r\n");
            stream
                .write_all(b"550 NOOP refused\r\n")
                .expect("NOOP rejection");

            line.clear();
            if reader.read_line(&mut line).unwrap_or(0) > 0 && line == "QUIT\r\n" {
                stream.write_all(b"221 bye\r\n").expect("QUIT response");
            }
        });

        let transport = SmtpTransport::builder_dangerous("127.0.0.1")
            .port(port)
            .tls(Tls::None)
            .timeout(Some(Duration::from_secs(2)))
            .build();
        let result = probe_transport(&transport, "127.0.0.1", port);
        let err = result.expect_err("NOOP refusal must reject the constructor gate");
        // lettre's `SmtpTransport::test_connection()` returns `Ok(false)` on a
        // negative NOOP reply (discarding the status code), so `probe_transport`
        // reports a connect probe failure here.
        assert_eq!(err.kind, SMTP_ERR_CONNECT);
        assert_eq!(err.code, 0);
        server.join().expect("SMTP oracle thread");
    }

    #[test]
    fn classify_permanent_550_ehlo_rejection_as_permanent() {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback SMTP oracle");
        let port = listener.local_addr().expect("listener address").port();
        let server = std::thread::spawn(move || {
            let (mut stream, _) = listener.accept().expect("accept probe");
            stream
                .set_read_timeout(Some(Duration::from_secs(2)))
                .expect("set read timeout");
            stream
                .set_write_timeout(Some(Duration::from_secs(2)))
                .expect("set write timeout");
            stream.write_all(b"220 oracle ESMTP\r\n").expect("greeting");

            let mut reader = BufReader::new(stream.try_clone().expect("clone stream"));
            let mut line = String::new();
            reader.read_line(&mut line).expect("read EHLO");
            stream
                .write_all(b"550 5.7.1 Command rejected permanently\r\n")
                .expect("550 EHLO rejection");
        });

        let transport = SmtpTransport::builder_dangerous("127.0.0.1")
            .port(port)
            .tls(Tls::None)
            .timeout(Some(Duration::from_secs(2)))
            .build();
        let err = probe_transport(&transport, "127.0.0.1", port)
            .expect_err("550 EHLO rejection must fail connect probe");
        assert_eq!(err.kind, SMTP_ERR_PERMANENT);
        assert_eq!(err.code, 550);
        server.join().expect("550 EHLO oracle thread");
    }

    #[test]
    fn implicit_tls_offers_hybrid_key_exchange_by_default() {
        let (port, server) = crate::tls::tests::serve_untrusted_peer();

        let account = Account {
            host: "localhost".to_owned(),
            port: i64::from(port),
            user: String::new(),
            pass: String::new(),
        };
        assert!(account.connect(Security::ImplicitTls).is_err());
        assert_eq!(
            server.join().expect("SMTP TLS peer"),
            rustls::NamedGroup::X25519MLKEM768,
        );
    }

    #[test]
    fn connection_probe_rejects_reachable_non_smtp_endpoint() {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback oracle");
        let port = listener.local_addr().expect("listener address").port();
        let server = std::thread::spawn(move || {
            let (mut stream, _) = listener.accept().expect("accept probe");
            stream
                .write_all(b"this is not SMTP\r\n")
                .expect("write junk");
        });

        let account = Account {
            host: "127.0.0.1".to_owned(),
            port: i64::from(port),
            user: String::new(),
            pass: String::new(),
        };
        let conn = publish_connect(account.connect(Security::StartTls));
        assert!(
            conn.is_null(),
            "the public constructor must reject a reachable non-SMTP endpoint"
        );
        assert_eq!(hew_smtp_last_error_kind(), SMTP_ERR_CONNECT);
        assert_eq!(hew_smtp_last_error_code(), 0);
        assert!(!last_error_text().is_empty());
        server.join().expect("non-SMTP oracle thread");
    }

    #[test]
    fn normalize_port_rejects_out_of_range_values() {
        assert_eq!(normalize_port(0), Some(0));
        assert_eq!(normalize_port(587), Some(587));
        assert_eq!(normalize_port(65_535), Some(65_535));
        assert_eq!(normalize_port(-1), None);
        assert_eq!(normalize_port(65_536), None);
    }

    #[test]
    fn normalize_port_rejects_oversized_i64_without_wrapping_into_a_valid_port() {
        // 4_294_967_883 == 587 + 2^32. A lossy i64->i32 truncation before this
        // check would wrap it down to the "valid" port 587; normalize_port
        // takes the full i64 directly, so it must reject the value outright.
        assert_eq!(normalize_port(4_294_967_883), None);
        assert_eq!(normalize_port(i64::MAX), None);
        assert_eq!(normalize_port(i64::MIN), None);
    }

    #[test]
    fn debug_impl_redacts_transport_state() {
        let formatted = format!(
            "{:?}",
            HewSmtpConn {
                transport: SmtpTransport::unencrypted_localhost(),
            }
        );
        assert!(
            formatted.contains("HewSmtpConn") && formatted.contains(".."),
            "Debug output must preserve struct name and non-exhaustive redaction: {formatted}"
        );
        assert!(
            !formatted.contains("transport"),
            "Debug output must redact internal transport credentials: {formatted}"
        );
    }

    fn mail(from: &str, subject: &str, body: &str, html: bool) -> Mail {
        Mail {
            from: from.to_owned(),
            to: "recipient@example.com".to_owned(),
            subject: subject.to_owned(),
            body: body.to_owned(),
            html,
        }
    }

    /// Send on this thread.
    fn send(conn: *const HewSmtpConn, mail: &Mail) -> i32 {
        // SAFETY: `conn` is null or live.
        publish_send(
            unsafe { transport_of(conn) }.and_then(|transport| mail.send(&transport, None)),
        )
    }

    #[test]
    fn messages_are_built_from_their_parts() {
        assert!(mail("sender@example.com", "Subject", "Hello", false)
            .build()
            .is_ok());
        assert!(
            mail("sender@example.com", "Subject", "<h1>Hello</h1>", true)
                .build()
                .is_ok()
        );
        assert!(mail("", "Subject", "Hello", false).build().is_err());
        let mut no_recipient = mail("sender@example.com", "Subject", "Hello", false);
        no_recipient.to.clear();
        assert!(no_recipient.build().is_err());
    }

    #[test]
    fn a_connection_needs_a_host_and_a_port() {
        let account = |host: &str, port| Account {
            host: host.to_owned(),
            port,
            user: String::new(),
            pass: String::new(),
        };
        for security in [Security::StartTls, Security::ImplicitTls] {
            let error = account("", 587).connect(security).unwrap_err();
            assert_eq!(error.kind, SMTP_ERR_INVALID_INPUT);
            assert!(error.message.contains("host is empty"), "{}", error.message);
            let error = account("localhost", 1 << 16).connect(security).unwrap_err();
            assert_eq!(error.kind, SMTP_ERR_INVALID_INPUT);
            assert!(error.message.contains("out of range"), "{}", error.message);
        }
        // SAFETY: null is explicitly handled.
        unsafe { hew_smtp_close(ptr::null_mut()) };
    }

    #[test]
    fn a_failed_send_says_why() {
        clear_smtp_last_error();
        let conn = make_test_conn();
        assert_eq!(
            send(conn, &mail("not-an-email", "Hello", "Body", false)),
            -1
        );
        assert_eq!(hew_smtp_last_error_kind(), SMTP_ERR_INVALID_INPUT);
        assert_eq!(hew_smtp_last_error_code(), 0);
        assert!(last_error_text().contains("could not parse from address"));
        assert_eq!(send(conn, &mail("sender@example.com", "", "", false)), -1);
        assert_eq!(hew_smtp_last_error_kind(), SMTP_ERR_INVALID_INPUT);
        assert!(last_error_text().contains("subject and body cannot both be empty"));
        assert_eq!(
            send(
                ptr::null(),
                &mail("sender@example.com", "Hello", "Body", true)
            ),
            -1
        );
        assert_eq!(hew_smtp_last_error_kind(), SMTP_ERR_INVALID_INPUT);
        assert!(last_error_text().contains("connection pointer is null"));
        assert_eq!(publish_send(Ok(())), 0);
        assert_eq!(hew_smtp_last_error_kind(), SMTP_ERR_NONE);
        assert_eq!(hew_smtp_last_error_code(), 0);
        assert_eq!(last_error_text(), "");
        // SAFETY: `conn` came from `make_test_conn` and has not been freed yet.
        unsafe { hew_smtp_close(conn) };
    }

    /// A peer that rejects the SMTP greeting after Close reports a protocol error.
    #[test]
    fn an_admitted_exchange_reads_the_peer_reply_after_close() {
        extern "C" {
            fn hew_shutdown_request(within_ns: i64, code: i64, has_code: bool);
        }
        crate::net_error_slot_test_support::run_in_isolated_test_process(
            "smtp::tests::an_admitted_exchange_reads_the_peer_reply_after_close",
            &[],
            || {
                let _runtime = crate::net_error_slot_test_support::NetErrorSlotRuntimeGuard::new();
                let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
                let port = i64::from(listener.local_addr().expect("address").port());
                let [host, from, to, text] =
                    ["127.0.0.1", "from@example.com", "to@example.com", "text"]
                        .map(ManagedString::new);
                // SAFETY: the strings outlive the submission.
                let pending = Pending::start(|waker| unsafe {
                    hew_async_smtp_send_once(
                        host.as_ptr(),
                        port,
                        ptr::null(),
                        ptr::null(),
                        from.as_ptr(),
                        to.as_ptr(),
                        text.as_ptr(),
                        text.as_ptr(),
                        waker,
                    )
                });
                let (mut peer, _) = listener.accept().expect("the client connects");
                // SAFETY: the request has no preconditions, and the operation
                // is a send.
                unsafe {
                    hew_shutdown_request(-1, 0, false);
                    std::io::Write::write_all(&mut peer, b"554 unavailable\r\n").unwrap();
                    assert_eq!(pending.take(0, hew_async_smtp_take_send), -1);
                }
                assert!(!hew_smtp_was_cancelled());
                assert_eq!(hew_smtp_last_error_kind(), SMTP_ERR_PERMANENT);
                assert_eq!(hew_smtp_last_error_code(), 554);
                drop(peer);
            },
        );
    }

    /// An SMTP error recorded by a real send's failure path —
    /// while a given actor is the installed dispatch context on OS thread A —
    /// must be readable through the REAL public `hew_smtp_last_error`
    /// accessor when that SAME actor is the installed dispatch context on a
    /// DIFFERENT OS thread B.
    ///
    /// This is the actual #2659 regression: an actor parked mid-send and
    /// resumed on another scheduler worker must not lose its recorded error.
    /// Driving the module's own producer (`publish_send`) and public
    /// accessor (`hew_smtp_last_error`) — rather than poking the shared
    /// `parse_error_slot` map directly — means this test is RED against the
    /// predecessor `thread_local!` implementation: a plain `thread_local!`
    /// slot is intrinsically per-OS-thread storage, so thread B's slot would
    /// stay empty no matter which actor either thread believes is
    /// dispatching. It is GREEN only because `set_/get_smtp_last_error` now
    /// key on actor identity via `parse_error_slot`.
    ///
    /// Run 3× to satisfy the flake gate.
    #[test]
    fn smtp_error_visible_across_worker_threads_regression_2659() {
        crate::net_error_slot_test_support::run_in_isolated_test_process(
            "smtp::tests::smtp_error_visible_across_worker_threads_regression_2659",
            &[],
            || {
                use crate::net_error_slot_test_support::{
                    spawn_error_slot_test_actor, with_actor_context, NetErrorSlotRuntimeGuard,
                };

                // hew_actor_spawn requires an installed runtime authority.
                let _runtime = NetErrorSlotRuntimeGuard::new();

                for run in 0..3_u32 {
                    let test_actor = spawn_error_slot_test_actor();
                    assert!(!test_actor.is_null(), "test actor should spawn");
                    let actor_addr = test_actor as usize;

                    let conn = make_test_conn();

                    let barrier = std::sync::Arc::new(std::sync::Barrier::new(2));
                    let barrier2 = barrier.clone();

                    let handle = std::thread::spawn(move || {
                        // Simulate: the actor resumes on thread B, a different OS
                        // thread than the one that recorded the error.
                        barrier2.wait();
                        let actor_ptr = actor_addr as *mut hew_runtime::actor::HewActor;
                        with_actor_context(actor_ptr, || {
                            (
                                last_error_text(),
                                hew_smtp_last_error_kind(),
                                hew_smtp_last_error_code(),
                            )
                        })
                    });

                    // Thread A: install the SAME actor as the dispatch context and
                    // drive the real failure path — the actual producer, not a
                    // direct slot poke.
                    with_actor_context(test_actor, || {
                        assert_eq!(
                            send(conn, &mail("not-an-email", "Hello", "Body", false)),
                            -1
                        );
                    });
                    barrier.wait();

                    let (result, kind, code) = handle.join().expect("thread B panicked");
                    assert!(
                result.contains("parse") || result.contains("address"),
                "run {run}: SMTP error recorded on thread A must be visible on thread B for the same actor, got {result:?}"
            );
                    assert_eq!(kind, SMTP_ERR_INVALID_INPUT);
                    assert_eq!(code, 0);

                    // SAFETY: `conn` came from `make_test_conn` and has not been freed yet.
                    unsafe { hew_smtp_close(conn) };
                    // SAFETY: test_actor was spawned above and not yet stopped/freed.
                    unsafe { hew_runtime::actor::hew_actor_stop(test_actor) };
                    // hew_actor_free reaps every actor-owned parse_errors slot via
                    // prepare_quiescent_actor_for_cleanup — no manual clear needed.
                    // SAFETY: test_actor is stopped immediately above; free reclaims
                    // it exactly once.
                    assert_eq!(unsafe { hew_runtime::actor::hew_actor_free(test_actor) }, 0);
                }
            },
        );
    }

    #[test]
    fn pack_and_unpack_smtp_meta_roundtrips() {
        for (kind, code) in [
            (SMTP_ERR_NONE, 0),
            (SMTP_ERR_INVALID_INPUT, 0),
            (SMTP_ERR_CONNECT, 0),
            (SMTP_ERR_AUTH_FAILED, 535),
            (SMTP_ERR_TRANSIENT, 421),
            (SMTP_ERR_TRANSIENT, 450),
            (SMTP_ERR_PERMANENT, 550),
            (SMTP_ERR_PERMANENT, 554),
            (SMTP_ERR_TIMED_OUT, 0),
            (SMTP_ERR_CANCELLED, 0),
        ] {
            let packed = pack_smtp_meta(kind, code);
            assert_eq!(unpack_smtp_kind(packed), kind);
            assert_eq!(unpack_smtp_code(packed), code);
        }
    }

    #[test]
    fn classify_transient_4xx_reply_preserves_code() {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback SMTP oracle");
        let port = listener.local_addr().expect("listener address").port();
        let server = std::thread::spawn(move || {
            let (mut stream, _) = listener.accept().expect("accept probe");
            stream
                .set_read_timeout(Some(Duration::from_secs(2)))
                .expect("set read timeout");
            stream
                .write_all(b"421 4.7.0 Service not available, try again later\r\n")
                .expect("write 421 greeting");
            // The client is still connecting: stay until it has read the greeting.
            let _ = stream.read_to_end(&mut Vec::new());
        });

        let transport = SmtpTransport::builder_dangerous("127.0.0.1")
            .port(port)
            .tls(Tls::None)
            .timeout(Some(Duration::from_secs(2)))
            .build();
        let conn =
            publish_connect(probe_transport(&transport, "127.0.0.1", port).map(|()| transport));
        assert!(conn.is_null());
        assert_eq!(hew_smtp_last_error_kind(), SMTP_ERR_TRANSIENT);
        assert_eq!(hew_smtp_last_error_code(), 421);
        assert!(!last_error_text().is_empty());
        server.join().expect("421 oracle thread");
    }

    #[test]
    fn classify_auth_535_reply_as_auth_failed() {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback SMTP oracle");
        let port = listener.local_addr().expect("listener address").port();
        let server = std::thread::spawn(move || {
            let (mut stream, _) = listener.accept().expect("accept auth probe");
            stream
                .set_read_timeout(Some(Duration::from_secs(2)))
                .expect("set read timeout");
            stream
                .set_write_timeout(Some(Duration::from_secs(2)))
                .expect("set write timeout");
            stream.write_all(b"220 oracle ESMTP\r\n").expect("greeting");

            let mut reader = BufReader::new(stream.try_clone().expect("clone stream"));
            let mut line = String::new();
            reader.read_line(&mut line).expect("read EHLO");
            stream
                .write_all(b"250-oracle\r\n250 AUTH PLAIN\r\n")
                .expect("EHLO response");

            line.clear();
            reader.read_line(&mut line).expect("read AUTH");
            assert!(line.starts_with("AUTH "), "unexpected command: {line:?}");
            stream
                .write_all(b"535 5.7.8 Authentication credentials invalid\r\n")
                .expect("535 rejection");

            line.clear();
            if reader.read_line(&mut line).unwrap_or(0) > 0 && line == "QUIT\r\n" {
                let _ = stream.write_all(b"221 bye\r\n");
            }
        });

        let transport = SmtpTransport::builder_dangerous("127.0.0.1")
            .port(port)
            .tls(Tls::None)
            .credentials(Credentials::new("user".to_owned(), "wrong".to_owned()))
            .timeout(Some(Duration::from_secs(2)))
            .build();
        let conn =
            publish_connect(probe_transport(&transport, "127.0.0.1", port).map(|()| transport));
        assert!(conn.is_null());
        assert_eq!(hew_smtp_last_error_kind(), SMTP_ERR_AUTH_FAILED);
        assert_eq!(hew_smtp_last_error_code(), 535);
        assert!(last_error_text().contains("535"));
        server.join().expect("535 oracle thread");
    }

    #[test]
    fn classify_stalled_peer_as_timed_out() {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback SMTP oracle");
        let port = listener.local_addr().expect("listener address").port();
        let (done_tx, done_rx) = std::sync::mpsc::channel();
        let server = std::thread::spawn(move || {
            let (_stream, _) = listener.accept().expect("accept stalled peer");
            let _ = done_rx.recv();
        });

        let transport = SmtpTransport::builder_dangerous("127.0.0.1")
            .port(port)
            .tls(Tls::None)
            .timeout(Some(Duration::from_millis(50)))
            .build();
        let conn =
            publish_connect(probe_transport(&transport, "127.0.0.1", port).map(|()| transport));
        let _ = done_tx.send(());
        server.join().expect("stalled oracle thread");

        assert!(conn.is_null());
        assert_eq!(hew_smtp_last_error_kind(), SMTP_ERR_TIMED_OUT);
        assert_eq!(hew_smtp_last_error_code(), 0);
    }
}
