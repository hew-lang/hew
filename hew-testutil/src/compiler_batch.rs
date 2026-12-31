//! A running `hew tool batch`, which compiles many programs in one process.

use std::collections::HashMap;
use std::io::{BufRead, BufReader, Write};
use std::path::Path;
use std::process::{Child, ChildStdin, Command, ExitStatus, Output, Stdio};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{mpsc, Arc, Mutex};
use std::time::Duration;

use serde::Deserialize;

type Result<T> = std::result::Result<T, String>;

/// How a command of a batch ended.
#[derive(Debug)]
pub enum Ended {
    Completed(Output),
    TimedOut { stdout: String, stderr: String },
}

/// Replies the reader thread still owes, by request. `None` once the batch has
/// ended, when no reply can come.
type Waiting = Arc<Mutex<Option<HashMap<u64, mpsc::Sender<Reply>>>>>;

#[derive(Debug, Deserialize)]
struct Reply {
    id: u64,
    exit: Option<i32>,
    #[cfg(unix)]
    signal: Option<i32>,
    timed_out: bool,
    stdout: String,
    stderr: String,
}

/// Commands of one compiler that share a process. It ends with this value.
#[derive(Debug)]
pub struct CompilerBatch {
    child: Child,
    requests: Mutex<Option<ChildStdin>>,
    waiting: Waiting,
    next: AtomicU64,
}

impl CompilerBatch {
    /// Start `hew` for up to `jobs` commands at once, all from `root`.
    ///
    /// # Errors
    ///
    /// Returns `Err` if the process cannot start.
    ///
    /// # Panics
    ///
    /// Its reader thread panics if another panicked while it held the lock.
    pub fn start(hew: &Path, root: &Path, jobs: usize) -> Result<Self> {
        let mut command = Command::new(hew);
        command
            .args(["tool", "batch", "--jobs", &jobs.to_string()])
            .current_dir(root)
            .env_remove("HEW_SANITIZE_ADDRESS")
            .env_remove("HEW_SANITIZE_THREAD")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped());
        crate::die_with_parent(&mut command);
        let mut child = command
            .spawn()
            .map_err(|error| format!("start {} tool batch: {error}", hew.display()))?;
        let requests = child.stdin.take();
        let replies = child.stdout.take().ok_or("compiler batch has no output")?;
        let waiting: Waiting = Arc::new(Mutex::new(Some(HashMap::new())));
        let owed = Arc::clone(&waiting);
        std::thread::spawn(move || {
            for line in BufReader::new(replies).lines() {
                let reply = line.map_err(|error| error.to_string()).and_then(|line| {
                    serde_json::from_str::<Reply>(&line).map_err(|error| format!("{error}: {line}"))
                });
                match reply {
                    Ok(reply) => {
                        let sender = owed
                            .lock()
                            .expect("waiting requests")
                            .as_mut()
                            .and_then(|owed| owed.remove(&reply.id));
                        if let Some(sender) = sender {
                            // The case that asked may have ended early.
                            let _ = sender.send(reply);
                        }
                    }
                    Err(error) => {
                        eprintln!("compiler batch: unreadable reply: {error}");
                        break;
                    }
                }
            }
            owed.lock().expect("waiting requests").take();
        });
        Ok(Self {
            child,
            requests: Mutex::new(requests),
            waiting,
            next: AtomicU64::new(0),
        })
    }

    /// Run `command`, a call of the compiler this batch started from, as its own
    /// process would. Only its arguments count: the batch has the directory and
    /// environment.
    ///
    /// # Errors
    ///
    /// Returns `Err` for an argument that isn't Unicode, and when the process
    /// has ended.
    ///
    /// # Panics
    ///
    /// Panics if another thread panicked while it asked for a command.
    pub fn run(&self, command: &Command, timeout: Duration) -> Result<Ended> {
        let args = command
            .get_args()
            .map(|argument| {
                argument
                    .to_str()
                    .ok_or_else(|| format!("{} is not Unicode", argument.display()))
            })
            .collect::<Result<Vec<_>>>()?;
        let id = self.next.fetch_add(1, Ordering::Relaxed);
        let (sender, receiver) = mpsc::channel();
        self.waiting
            .lock()
            .expect("waiting requests")
            .as_mut()
            .ok_or("the compiler batch ended")?
            .insert(id, sender);
        let timeout_ms = u64::try_from(timeout.as_millis()).map_err(|error| error.to_string())?;
        let mut line =
            serde_json::json!({"id": id, "args": args, "timeout_ms": timeout_ms}).to_string();
        line.push('\n');
        self.requests
            .lock()
            .expect("batch input")
            .as_mut()
            .ok_or("the compiler batch is closed")?
            .write_all(line.as_bytes())
            .map_err(|error| format!("ask the compiler batch: {error}"))?;
        let reply = receiver
            .recv()
            .map_err(|_| "the compiler batch ended without a reply".to_string())?;
        if reply.timed_out {
            return Ok(Ended::TimedOut {
                stdout: reply.stdout,
                stderr: reply.stderr,
            });
        }
        Ok(Ended::Completed(Output {
            status: exit_status(&reply)?,
            stdout: reply.stdout.into_bytes(),
            stderr: reply.stderr.into_bytes(),
        }))
    }
}

impl Drop for CompilerBatch {
    fn drop(&mut self) {
        // The batch ends once its input does.
        if let Ok(requests) = self.requests.get_mut() {
            requests.take();
        }
        let _ = self.child.wait();
    }
}

#[cfg(unix)]
fn exit_status(reply: &Reply) -> Result<ExitStatus> {
    use std::os::unix::process::ExitStatusExt as _;
    match (reply.exit, reply.signal) {
        (Some(code), _) => Ok(ExitStatus::from_raw((code & 0xff) << 8)),
        (None, Some(signal)) => Ok(ExitStatus::from_raw(signal)),
        (None, None) => Err("the compiler batch gave no exit status".into()),
    }
}

#[cfg(windows)]
fn exit_status(reply: &Reply) -> Result<ExitStatus> {
    use std::os::windows::process::ExitStatusExt as _;
    reply
        .exit
        .map(|code| ExitStatus::from_raw(code.cast_unsigned()))
        .ok_or_else(|| "the compiler batch gave no exit status".into())
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use std::os::unix::fs::PermissionsExt as _;

    fn batch(directory: &Path, script: &str) -> CompilerBatch {
        let hew = directory.join("hew");
        std::fs::write(&hew, format!("#!/bin/sh\n{script}")).unwrap();
        std::fs::set_permissions(&hew, std::fs::Permissions::from_mode(0o755)).unwrap();
        CompilerBatch::start(&hew, directory, 2).unwrap()
    }

    fn check(batch: &CompilerBatch, source: &str) -> Result<Ended> {
        let mut command = Command::new("hew");
        command.args(["check", source]);
        batch.run(&command, Duration::from_mins(1))
    }

    #[test]
    fn replies_out_of_order_reach_the_command_that_asked() {
        let directory = tempfile::tempdir().unwrap();
        // Hold the first request until the second has come, and answer that one
        // first. The reply echoes the source.
        let batch = batch(
            directory.path(),
            r#"answer() {
    id=$(printf '%s' "$1" | sed 's/.*"id":\([0-9]*\).*/\1/')
    source=$(printf '%s' "$1" | sed 's/.*"check","\([^"]*\)".*/\1/')
    printf '{"id":%s,"exit":3,"signal":null,"timed_out":false,"stdout":"%s","stderr":""}\n' "$id" "$source"
}
read -r first; read -r second
answer "$second"; answer "$first"
"#,
        );
        std::thread::scope(|scope| {
            for source in ["one.hew", "two.hew"] {
                let batch = &batch;
                scope.spawn(move || match check(batch, source).unwrap() {
                    Ended::Completed(output) => {
                        assert_eq!(output.status.code(), Some(3));
                        assert_eq!(output.stdout, source.as_bytes());
                    }
                    Ended::TimedOut { .. } => panic!("{source} timed out"),
                });
            }
        });
    }

    #[test]
    fn a_batch_that_ends_leaves_no_command_waiting() {
        let directory = tempfile::tempdir().unwrap();
        let batch = batch(directory.path(), "read -r request\nexit 1\n");
        for source in ["asked.hew", "too-late.hew"] {
            assert!(check(&batch, source).is_err(), "{source}");
        }
    }
}
