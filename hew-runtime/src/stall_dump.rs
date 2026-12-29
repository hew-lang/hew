//! Supervisor and edge-waiter state written after a stall report.
//!
//! Compiled only under the `stall-dump` feature, which the nightly stress run
//! turns on: a restart that never finishes then shows what each supervisor
//! held and which waits were parked, with the supervisor events that led
//! there. Every line starts with `stall-dump:`, so the report itself reads
//! the same with or without it.

use std::collections::VecDeque;
use std::fmt::Write as _;
use std::sync::Mutex;

use crate::util::MutexExt;

/// How many of the latest supervisor events the dump keeps.
const NOTES: usize = 400;

static RECENT: Mutex<VecDeque<String>> = Mutex::new(VecDeque::new());

/// Record a supervisor event, with its thread and the program's progress.
pub(crate) fn note(event: impl FnOnce() -> String) {
    let line = format!(
        "{:?} progress={} {}",
        std::thread::current().id(),
        crate::platform::executor::progress_stamp(),
        event()
    );
    let mut recent = RECENT.lock_or_recover();
    if recent.len() == NOTES {
        recent.pop_front();
    }
    recent.push_back(line);
}

/// How long the dump waits for a part of the state whose lock is held.
const PART_WAIT: std::time::Duration = std::time::Duration::from_secs(2);

fn emit(part: &str) {
    let mut out = String::new();
    for line in part.lines() {
        let _ = writeln!(out, "stall-dump: {line}");
    }
    crate::output::write(crate::output::Stream::Err, out.as_bytes());
}

fn events() -> String {
    let mut out = String::new();
    match RECENT.try_lock() {
        Ok(recent) => {
            for line in recent.iter() {
                let _ = writeln!(out, "event {line}");
            }
        }
        Err(_) => out.push_str("events: locked\n"),
    }
    out
}

/// Write the dump to standard error: the recent events, then the armed
/// restarts, the parked waits, the teardowns and each live supervisor.
///
/// A thread that stopped while it held a lock is one of the stalls the dump
/// is for, so the state is read on a thread of its own, part by part. A part
/// that does not arrive in time is named, and the dump ends there instead of
/// waiting with it.
pub(crate) fn write() {
    emit(&events());
    let (parts, arriving) = std::sync::mpsc::channel::<String>();
    let reader = std::thread::Builder::new()
        .name(String::from("hew-stall-dump"))
        .spawn(move || {
            let mut send = |part: String| {
                let _ = parts.send(part);
            };
            let mut restarts = String::new();
            crate::exit_status::describe_armed_restarts(&mut restarts);
            send(restarts);
            let mut parked = String::new();
            crate::program_end::describe_parked(&mut parked);
            send(parked);
            crate::supervisor::describe_supervisors(&mut send);
        });
    if reader.is_err() {
        emit("no thread could be started to read the state");
        return;
    }
    loop {
        match arriving.recv_timeout(PART_WAIT) {
            Ok(part) => emit(&part),
            Err(std::sync::mpsc::RecvTimeoutError::Timeout) => {
                emit("the state after this point is behind a lock held for 2 s; not read");
                return;
            }
            Err(std::sync::mpsc::RecvTimeoutError::Disconnected) => return,
        }
    }
}
