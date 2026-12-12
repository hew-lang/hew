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

fn set_smtp_last_error(msg: impl Into<String>) {
    hew_runtime::parse_error_slot::set_error(
        hew_runtime::parse_error_slot::ErrorSlotKind::Smtp,
        msg,
    );
}

fn clear_smtp_last_error() {
    hew_runtime::parse_error_slot::clear_error(hew_runtime::parse_error_slot::ErrorSlotKind::Smtp);
}

fn get_smtp_last_error() -> String {
    hew_runtime::parse_error_slot::get_error(hew_runtime::parse_error_slot::ErrorSlotKind::Smtp)
        .unwrap_or_default()
}

fn smtp_error_result(msg: impl Into<String>) -> i32 {
    set_smtp_last_error(msg);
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
fn probe_transport(transport: &SmtpTransport, host: &str, port: u16) -> Result<(), String> {
    match transport.test_connection() {
        Ok(true) => Ok(()),
        Ok(false) => Err(format!(
            "SMTP connect failed: server at `{host}:{port}` did not accept the connection probe"
        )),
        Err(err) => Err(format!(
            "SMTP connect failed: cannot reach `{host}:{port}`: {err}"
        )),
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
    fn connect(&self, security: Security) -> Result<SmtpTransport, String> {
        let (host, port) = (self.host.as_str(), self.port);
        let Some(port) = normalize_port(port) else {
            return Err(format!(
                "SMTP connect failed: port {port} out of range (must be 0..=65535)"
            ));
        };
        if host.is_empty() {
            return Err("SMTP connect failed: host is empty".to_owned());
        }
        let builder = match security {
            Security::StartTls => SmtpTransport::starttls_relay(host),
            Security::ImplicitTls => SmtpTransport::relay(host),
        };
        let builder = builder.map_err(|_| {
            format!("SMTP connect failed: could not initialize relay for host `{host}`")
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
    fn build(&self) -> Result<Message, String> {
        let from_mbox: Mailbox = self.from.parse().map_err(|err| {
            format!(
                "SMTP message build failed: could not parse from address `{}`: {err}",
                self.from
            )
        })?;
        let to_mbox: Mailbox = self.to.parse().map_err(|err| {
            format!(
                "SMTP message build failed: could not parse to address `{}`: {err}",
                self.to
            )
        })?;
        if self.subject.is_empty() && self.body.is_empty() {
            return Err(
                "SMTP message build failed: subject and body cannot both be empty".to_string(),
            );
        }
        let builder = Message::builder()
            .from(from_mbox)
            .to(to_mbox)
            .subject(self.subject.as_str());
        if self.html {
            builder
                .header(ContentType::TEXT_HTML)
                .body(self.body.clone())
                .map_err(|err| format!("SMTP HTML message build failed: {err}"))
        } else {
            builder
                .header(ContentType::TEXT_PLAIN)
                .body(self.body.clone())
                .map_err(|err| format!("SMTP plain-text message build failed: {err}"))
        }
    }

    fn send(&self, transport: &SmtpTransport) -> Result<(), String> {
        let call = if self.html {
            "hew_smtp_send_html"
        } else {
            "hew_smtp_send"
        };
        transport
            .send(&self.build()?)
            .map(|_| ())
            .map_err(|err| format!("{call}: send failed: {err}"))
    }
}

/// Hand a connection to the program, or null with this actor's error set.
fn publish_connect(connected: Result<SmtpTransport, String>) -> *mut HewSmtpConn {
    match connected {
        Ok(transport) => {
            clear_smtp_last_error();
            Box::into_raw(Box::new(HewSmtpConn { transport }))
        }
        Err(reason) => {
            set_smtp_last_error(reason);
            std::ptr::null_mut()
        }
    }
}

/// 0, or -1 with this actor's error set.
fn publish_send(sent: Result<(), String>) -> i32 {
    match sent {
        Ok(()) => {
            clear_smtp_last_error();
            0
        }
        Err(reason) => smtp_error_result(reason),
    }
}

/// The transport of a live connection.
///
/// # Safety
/// `conn` is null or a live connection.
unsafe fn transport_of(conn: *const HewSmtpConn) -> Result<SmtpTransport, String> {
    // SAFETY: the caller lends the connection for this call.
    unsafe { conn.as_ref() }
        .map(|conn| conn.transport.clone())
        .ok_or_else(|| "SMTP send failed: connection pointer is null".to_owned())
}

type Connected = Result<SmtpTransport, String>;
type Sent = Result<(), String>;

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
            move |_: &LibraryOperation<Sent>| mail.send(&transport?),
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
            move |_: &LibraryOperation<Sent>| mail.send(&account.connect(Security::StartTls)?),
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
unsafe fn operation_failure(operation: *const HewAsyncIo) -> Option<String> {
    // SAFETY: the caller owns the live request.
    let status = unsafe { hew_runtime::async_io::hew_async_io_restore_error(operation) };
    (status == AsyncIoStatus::Error as i32).then(|| {
        let errno = hew_runtime::stream_error::take_last_errno();
        SMTP_CANCELLED.with(|cancelled| cancelled.set(errno == CANCELLED_ERRNO));
        hew_runtime::stream_error::take_last_error().unwrap_or_default()
    })
}

std::thread_local! {
    static SMTP_CANCELLED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Whether a shutdown request refused the operation whose result this
/// thread took last.
#[no_mangle]
pub extern "C" fn hew_smtp_was_cancelled() -> bool {
    SMTP_CANCELLED.with(std::cell::Cell::get)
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
    SMTP_CANCELLED.with(|cancelled| cancelled.set(false));
    // SAFETY: the caller owns the matching request and its output storage.
    unsafe {
        let connected = match take_library_result::<Connected>(operation) {
            Some(connected) => connected,
            None => match operation_failure(operation) {
                Some(reason) => Err(format!("SMTP connect failed: {reason}")),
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
    SMTP_CANCELLED.with(|cancelled| cancelled.set(false));
    // SAFETY: the caller owns the matching request and its output storage.
    unsafe {
        let sent = match take_library_result::<Sent>(operation) {
            Some(sent) => sent,
            None => match operation_failure(operation) {
                Some(reason) => Err(format!("SMTP send failed: {reason}")),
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
    use std::io::{BufRead, BufReader, Write};
    use std::net::TcpListener;
    use std::ptr;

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
        assert!(
            result.is_err(),
            "NOOP refusal must reject the constructor gate"
        );
        server.join().expect("SMTP oracle thread");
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
        publish_send(unsafe { transport_of(conn) }.and_then(|transport| mail.send(&transport)))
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
            assert!(error.contains("host is empty"), "{error}");
            let error = account("localhost", 1 << 16).connect(security).unwrap_err();
            assert!(error.contains("out of range"), "{error}");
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
        assert!(last_error_text().contains("could not parse from address"));
        assert_eq!(send(conn, &mail("sender@example.com", "", "", false)), -1);
        assert!(last_error_text().contains("subject and body cannot both be empty"));
        assert_eq!(
            send(
                ptr::null(),
                &mail("sender@example.com", "Hello", "Body", true)
            ),
            -1
        );
        assert!(last_error_text().contains("connection pointer is null"));
        assert_eq!(publish_send(Ok(())), 0);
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
                        with_actor_context(actor_ptr, last_error_text)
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

                    let result = handle.join().expect("thread B panicked");
                    assert!(
                result.contains("parse") || result.contains("address"),
                "run {run}: SMTP error recorded on thread A must be visible on thread B for the same actor, got {result:?}"
            );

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
}
