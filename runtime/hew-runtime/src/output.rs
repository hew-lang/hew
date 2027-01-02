//! Standard output and standard error through one ordered writer.
//!
//! Every write from Hew code (`print`, `println`, `io.write`, `io.write_err`)
//! and every user-visible runtime report copies its bytes into one
//! process-wide queue. Checked writes wait for their result on the offload pool.
//! One dedicated drainer thread writes the
//! queue to the two streams in order, so stdout and stderr writes never
//! reorder against each other and a worker never waits on a slow terminal or
//! pipe. The drainer shares no pool with program work, so blocked offloaded
//! calls can never stall output. Without a runtime (before it starts, after it
//! stops, or on wasm32), or if the thread cannot start, the writer drains on
//! the calling thread.
//!
//! A writer that gets more than [`BACKLOG`] bytes ahead of the drainer waits
//! for it; only [`report`] never does. Terminal paths call [`flush`] before the process ends. A write to
//! standard output whose reader has gone ends the program by SIGPIPE on Unix.

use std::collections::VecDeque;
use std::io::Write;
use std::sync::{Condvar, Mutex};

use crate::util::{CondvarExt, MutexExt};

/// How far writers may run ahead of the drainer before they wait.
const BACKLOG: usize = 1 << 20;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Stream {
    Out,
    Err,
}

struct Chunk {
    stream: Stream,
    bytes: Vec<u8>,
    completion: Option<std::sync::mpsc::SyncSender<std::io::Result<()>>>,
}

struct Queue {
    chunks: VecDeque<Chunk>,
    /// Bytes queued or being written.
    bytes: usize,
    /// Chunks are queued or being written; flush waits for this to clear.
    draining: bool,
}

static QUEUE: Mutex<Queue> = Mutex::new(Queue {
    chunks: VecDeque::new(),
    bytes: 0,
    draining: false,
});
static PROGRESS: Condvar = Condvar::new();

/// Queue a copy of `bytes` for `stream`, in order with every other write.
pub(crate) fn write(stream: Stream, bytes: &[u8]) {
    enqueue(stream, bytes, None, true);
}

/// Queue a line for standard error without waiting for a slow reader, however
/// far behind the drainer is: supervision goes on while its report waits.
pub(crate) fn report(line: &str) {
    enqueue(Stream::Err, line.as_bytes(), None, false);
}

/// Queue a write and wait for its result. Call from the offload pool so a
/// slow stream does not occupy a scheduler worker.
pub(crate) fn write_checked(stream: Stream, bytes: &[u8]) -> std::io::Result<()> {
    let (sender, receiver) = std::sync::mpsc::sync_channel(1);
    enqueue(stream, bytes, Some(sender), true);
    receiver.recv().unwrap_or_else(|_| {
        Err(std::io::Error::other(
            "output writer stopped before completing the write",
        ))
    })
}

fn enqueue(
    stream: Stream,
    bytes: &[u8],
    completion: Option<std::sync::mpsc::SyncSender<std::io::Result<()>>>,
    may_wait: bool,
) {
    if bytes.is_empty() {
        if let Some(sender) = completion {
            let _ = sender.send(Ok(()));
        }
        return;
    }
    let mut queue = QUEUE.lock_or_recover();
    while may_wait && queue.bytes >= BACKLOG {
        queue = PROGRESS.wait_or_recover(queue);
    }
    if !queue.draining && !drainer_running() {
        // Nothing queued and no drainer: write in place, in order under the lock.
        let result = emit(stream, bytes);
        if let Some(sender) = completion {
            let _ = sender.send(result);
        }
        return;
    }
    match queue.chunks.back_mut() {
        Some(last)
            if last.stream == stream && last.completion.is_none() && completion.is_none() =>
        {
            last.bytes.extend_from_slice(bytes);
        }
        _ => queue.chunks.push_back(Chunk {
            stream,
            bytes: bytes.to_vec(),
            completion,
        }),
    }
    queue.bytes += bytes.len();
    queue.draining = true;
    crate::platform::executor::notify_output_drainer();
}

/// Wait until everything queued so far has been written.
pub(crate) fn flush() {
    let mut queue = QUEUE.lock_or_recover();
    while queue.draining {
        queue = PROGRESS.wait_or_recover(queue);
    }
}

/// Whether queued writes reach the drainer thread, starting it on the first
/// write under a runtime. Called with the queue locked.
fn drainer_running() -> bool {
    crate::platform::executor::output_drainer_running(drain)
}

/// The drainer thread: write each batch outside the lock, for the life of the
/// process.
fn drain() {
    let mut queue = QUEUE.lock_or_recover();
    loop {
        if queue.chunks.is_empty() {
            queue.draining = false;
            PROGRESS.notify_all();
            queue = crate::platform::executor::wait_output_work(queue);
            continue;
        }
        let batch = std::mem::take(&mut queue.chunks);
        drop(queue);
        let mut written = 0;
        for chunk in batch {
            let result = emit(chunk.stream, &chunk.bytes);
            written += chunk.bytes.len();
            if let Some(sender) = chunk.completion {
                let _ = sender.send(result);
            }
        }
        queue = QUEUE.lock_or_recover();
        queue.bytes -= written;
        PROGRESS.notify_all();
    }
}

fn emit(stream: Stream, bytes: &[u8]) -> std::io::Result<()> {
    match stream {
        Stream::Out => {
            let mut out = std::io::stdout().lock();
            let result = out.write_all(bytes).and_then(|()| out.flush());
            if result
                .as_ref()
                .is_err_and(|error| error.kind() == std::io::ErrorKind::BrokenPipe)
            {
                stdout_closed();
            }
            result
        }
        Stream::Err => std::io::stderr().lock().write_all(bytes),
    }
}

/// Standard output's reader has gone: the program ends by SIGPIPE, as in C
/// and Go. Targets without the signal report the write failure instead.
#[cfg(unix)]
fn stdout_closed() {
    crate::signal::end_by_sigpipe();
}

#[cfg(not(unix))]
fn stdout_closed() {}

/// An `io::Write` that queues what it collects when dropped, for formatters
/// that write one report in several pieces.
pub(crate) struct Report {
    stream: Stream,
    bytes: Vec<u8>,
}

impl Report {
    pub(crate) fn new(stream: Stream) -> Self {
        Self {
            stream,
            bytes: Vec::new(),
        }
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.bytes.is_empty()
    }
}

impl Write for Report {
    fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
        self.bytes.extend_from_slice(bytes);
        Ok(bytes.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        write(self.stream, &std::mem::take(&mut self.bytes));
        Ok(())
    }
}

impl Drop for Report {
    fn drop(&mut self) {
        write(self.stream, &self.bytes);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn flush_waits_for_queued_writes_and_leaves_the_queue_idle() {
        write(Stream::Out, b"");
        write(Stream::Err, b"output test line\n");
        flush();
        let queue = QUEUE.lock_or_recover();
        assert!(!queue.draining);
        assert!(queue.chunks.is_empty());
        assert_eq!(queue.bytes, 0);
    }

    /// The parent reads no standard error until the child has made its report.
    #[cfg(all(not(miri), not(target_arch = "wasm32")))]
    #[test]
    fn a_report_does_not_wait_for_a_blocked_reader() {
        use std::io::{BufRead, Read};
        const CHILD: &str = "HEW_TEST_BLOCKED_READER";
        const LINE: &str = "the report\n";
        if std::env::var_os(CHILD).is_some() {
            crate::scheduler::hew_sched_init();
            write(Stream::Err, &vec![b'@'; 2 * BACKLOG]);
            let (made, reported) = std::sync::mpsc::channel();
            std::thread::spawn(move || {
                report(LINE);
                let _ = made.send(());
            });
            let in_time = reported.recv_timeout(std::time::Duration::from_secs(30));
            println!(
                "\nreport {}",
                if in_time.is_ok() { "made" } else { "held up" }
            );
            crate::scheduler::hew_runtime_cleanup();
            std::process::exit(0);
        }
        let mut child = std::process::Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "output::tests::a_report_does_not_wait_for_a_blocked_reader",
                "--nocapture",
            ])
            .env(CHILD, "1")
            .env("HEW_WORKERS", "1")
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::piped())
            .spawn()
            .unwrap();
        let outcome = std::io::BufReader::new(child.stdout.take().unwrap())
            .lines()
            .map(Result::unwrap)
            .find(|line| line.starts_with("report "));
        let mut errors = String::new();
        let mut stderr = child.stderr.take().unwrap();
        stderr.read_to_string(&mut errors).unwrap();
        assert!(child.wait().unwrap().success());
        assert_eq!(outcome.as_deref(), Some("report made"));
        assert!(errors.ends_with(LINE), "the report is written in its turn");
    }

    // Exercise the real scheduler cleanup in an isolated process. A host can
    // exit as soon as cleanup returns, even with a final write larger than
    // the pipe. No later print or explicit flush should be needed.
    #[cfg(all(not(miri), not(target_arch = "wasm32")))]
    #[test]
    fn runtime_cleanup_drains_final_output() {
        const CHILD: &str = "HEW_TEST_FINAL_OUTPUT";
        const SIZE: usize = 4 * BACKLOG;
        if std::env::var_os(CHILD).is_some() {
            crate::scheduler::hew_sched_init();
            write(Stream::Err, &vec![b'@'; SIZE]);
            crate::scheduler::hew_runtime_cleanup();
            std::process::exit(0);
        }
        let child = std::process::Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "output::tests::runtime_cleanup_drains_final_output",
                "--nocapture",
            ])
            .env(CHILD, "1")
            .env("HEW_WORKERS", "1")
            .output()
            .unwrap();
        assert!(child.status.success(), "host exited with {}", child.status);
        assert_eq!(child.stderr.len(), SIZE);
        assert!(child.stderr.iter().all(|&byte| byte == b'@'));
    }
}
