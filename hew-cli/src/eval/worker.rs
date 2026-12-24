//! The process behind the prompt, and the private channel to it.

use std::io::{BufRead, BufReader, Write};
use std::net::{Ipv4Addr, TcpListener, TcpStream};
use std::path::PathBuf;
use std::process::{Child, Command, ExitStatus, Stdio};
use std::time::Duration;

use serde::de::DeserializeOwned;
use serde_json::Value;

type Result<T, E = Box<dyn std::error::Error + Send + Sync>> = std::result::Result<T, E>;

const START_TIMEOUT: Duration = Duration::from_mins(1);

struct RunningChild(Child);

impl Drop for RunningChild {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

/// The process that holds the prompt's values and runs its lines.
pub(super) struct Worker {
    connection: BufReader<TcpStream>,
    child: RunningChild,
}

/// Where the worker program, its runtime and its input come from.
pub(super) struct Installation {
    pub worker: PathBuf,
    pub runtime: PathBuf,
    pub target: String,
    /// Give programs the terminal's input. Piped input belongs to the prompt.
    pub terminal: bool,
}

/// Why a request got no answer.
pub(super) enum Failure {
    TimedOut,
    /// The worker's process ended, with this status if it could be read.
    Ended(Option<ExitStatus>),
    Refused(Box<dyn std::error::Error + Send + Sync>),
}

impl<E: Into<Box<dyn std::error::Error + Send + Sync>>> From<E> for Failure {
    fn from(error: E) -> Self {
        Self::Refused(error.into())
    }
}

impl Worker {
    pub fn start(installation: &Installation) -> Result<Self> {
        let timeout = START_TIMEOUT;
        let listener = TcpListener::bind((Ipv4Addr::LOCALHOST, 0))?;
        let address = listener.local_addr()?;
        // Any local process can connect to a loopback port, so the worker
        // proves it is our child with a secret only its environment carries.
        let token = control_token()?;
        let mut child = RunningChild(
            Command::new(&installation.worker)
                .arg("--runtime")
                .arg(&installation.runtime)
                .args([
                    "--compiler",
                    hew_compile::VERSION,
                    "--target",
                    &installation.target,
                ])
                .arg("--control")
                .arg(address.to_string())
                .env(hew_live::CONTROL_TOKEN_ENV, &token)
                .stdin(if installation.terminal {
                    Stdio::inherit()
                } else {
                    Stdio::null()
                })
                .stdout(Stdio::inherit())
                .stderr(Stdio::inherit())
                .spawn()?,
        );
        let deadline = std::time::Instant::now() + timeout;
        let given_up = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
        let (send, receive) = std::sync::mpsc::sync_channel(1);
        let accepting = std::sync::Arc::clone(&given_up);
        let accepted = std::thread::Builder::new()
            .name("eval-connect".into())
            .spawn(move || loop {
                let connection = listener.accept();
                if accepting.load(std::sync::atomic::Ordering::Acquire) {
                    return;
                }
                match connection {
                    Ok((stream, peer)) => {
                        if presents_token(&stream, &token, deadline) {
                            let _ = send.send(Ok((stream, peer)));
                            return;
                        }
                    }
                    Err(error) => {
                        let _ = send.send(Err(error));
                        return;
                    }
                }
            })?;
        // A worker the system refuses to run never connects.
        let mut ended = None;
        let connected = loop {
            let connected = receive.recv_timeout(Duration::from_millis(20));
            if connected.is_ok() || std::time::Instant::now() >= deadline {
                break connected;
            }
            ended = child.0.try_wait()?;
            if ended.is_some() {
                break connected;
            }
        };
        if connected.is_err() {
            // End the one native wait before returning; no polling or retry.
            let _ = child.0.kill();
            given_up.store(true, std::sync::atomic::Ordering::Release);
            let _ = TcpStream::connect(address);
        }
        accepted
            .join()
            .map_err(|_| "the prompt's worker connection failed")?;
        let (connection, _) = connected.map_err(|_| match ended {
            Some(status) => format!("its worker ended before it was ready ({status})"),
            None => "its worker did not start in time".to_owned(),
        })??;
        connection.set_nodelay(true)?;
        Ok(Self {
            connection: BufReader::new(connection),
            child,
        })
    }

    /// Send one request and wait for its answer, for at most `timeout`.
    pub fn exchange(
        &mut self,
        request: &Value,
        timeout: Option<Duration>,
    ) -> Result<Value, Failure> {
        let stream = self.connection.get_mut();
        stream.set_read_timeout(timeout)?;
        let mut message = serde_json::to_vec(request)?;
        message.push(b'\n');
        let mut line = String::new();
        let answered = stream
            .write_all(&message)
            .and_then(|()| self.connection.read_line(&mut line));
        match answered {
            Ok(0) => return Err(self.ended()),
            Ok(_) => {}
            Err(error)
                if matches!(
                    error.kind(),
                    std::io::ErrorKind::WouldBlock | std::io::ErrorKind::TimedOut
                ) =>
            {
                return Err(Failure::TimedOut)
            }
            Err(_) => return Err(self.ended()),
        }
        let reply: Value = serde_json::from_str(&line)?;
        match reply.get("error").and_then(Value::as_str) {
            Some(error) => Err(error.into()),
            None => Ok(reply),
        }
    }

    /// The `field` of the answer to `request`.
    pub fn request<T: DeserializeOwned>(
        &mut self,
        request: &Value,
        field: &str,
        timeout: Option<Duration>,
    ) -> Result<T, Failure> {
        Ok(serde_json::from_value(
            self.exchange(request, timeout)?[field].take(),
        )?)
    }

    /// The connection is gone, so the process has ended or is about to.
    fn ended(&mut self) -> Failure {
        Failure::Ended(self.child.0.wait().ok())
    }
}

/// A fresh random secret, as hex, for one worker's control connection.
fn control_token() -> Result<String> {
    let mut bytes = [0u8; 32];
    getrandom::fill(&mut bytes).map_err(|error| format!("control token: {error}"))?;
    Ok(bytes
        .iter()
        .fold(String::with_capacity(64), |mut hex, byte| {
            use std::fmt::Write as _;
            let _ = write!(hex, "{byte:02x}");
            hex
        }))
}

/// Whether `stream`'s first line, read before `deadline`, is `token`.
fn presents_token(stream: &TcpStream, token: &str, deadline: std::time::Instant) -> bool {
    let Some(remaining) = deadline.checked_duration_since(std::time::Instant::now()) else {
        return false;
    };
    if remaining.is_zero() || stream.set_read_timeout(Some(remaining)).is_err() {
        return false;
    }
    let mut line = Vec::with_capacity(token.len() + 1);
    // One byte longer than the token and its newline is enough to refuse.
    let limit = u64::try_from(token.len() + 2).unwrap_or(u64::MAX);
    let mut reader = BufReader::new(std::io::Read::take(stream, limit));
    if reader.read_until(b'\n', &mut line).is_err() {
        return false;
    }
    let presented = line.strip_suffix(b"\n").unwrap_or(&[]);
    // Compare every byte, so timing does not reveal a matching prefix.
    presented.len() == token.len()
        && presented
            .iter()
            .zip(token.as_bytes())
            .fold(0u8, |diff, (a, b)| diff | (a ^ b))
            == 0
}

#[cfg(test)]
mod control_tests {
    use super::*;

    fn pair() -> (TcpStream, TcpStream) {
        let listener = TcpListener::bind((Ipv4Addr::LOCALHOST, 0)).unwrap();
        let client = TcpStream::connect(listener.local_addr().unwrap()).unwrap();
        (client, listener.accept().unwrap().0)
    }

    fn soon() -> std::time::Instant {
        std::time::Instant::now() + Duration::from_millis(300)
    }

    #[test]
    fn control_tokens_are_fresh_hex() {
        let (a, b) = (control_token().unwrap(), control_token().unwrap());
        assert_eq!(a.len(), 64);
        assert!(a.bytes().all(|byte| byte.is_ascii_hexdigit()));
        assert_ne!(a, b);
    }

    #[test]
    fn only_the_exact_token_is_accepted() {
        let token = control_token().unwrap();
        let (mut client, server) = pair();
        writeln!(client, "{token}").unwrap();
        assert!(presents_token(&server, &token, soon()));

        for wrong in [String::new(), token[..63].to_owned(), format!("{token}0")] {
            let (mut client, server) = pair();
            writeln!(client, "{wrong}").unwrap();
            assert!(!presents_token(&server, &token, soon()), "{wrong:?}");
        }
    }

    #[test]
    fn a_silent_connection_is_refused_at_the_deadline() {
        let token = control_token().unwrap();
        let (_client, server) = pair();
        let started = std::time::Instant::now();
        assert!(!presents_token(&server, &token, soon()));
        assert!(started.elapsed() < Duration::from_secs(5));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_worker_that_ends_before_it_connects_is_reported() {
        let refused = Worker::start(&Installation {
            // It refuses the worker's arguments.
            worker: "/bin/sh".into(),
            runtime: PathBuf::new(),
            target: String::new(),
            terminal: false,
        });
        let error = refused.err().expect("the worker never connects");
        assert!(
            error.to_string().contains("ended before it was ready"),
            "{error}"
        );
    }
}
