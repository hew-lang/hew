//! The process that compiles.
//!
//! The worker reads requests from standard input and writes to standard output.
//! It ends when its input does, also in the middle of a compile.
//!
//! - It writes `ready\n` once the compiler and the standard library are loaded.
//! - A request is a length in decimal, a newline and that many bytes of JSON.
//! - An answer is two lengths and a newline, then JSON and the module's bytes.

use hew_browser_compiler::Compiler;
use std::io::{BufRead, Write};
use std::sync::mpsc;

use crate::{installed, RUNTIME};

/// Set in the environment of a worker that hands each compile to an installed
/// `hew`. Its value is the path of that program.
pub(crate) const INSTALLED: &str = "HEW_COMPILER_INSTALLED";

/// The exit status after going over the memory limit. `compiler.hew` names it.
#[cfg(not(target_os = "linux"))]
const OUT_OF_MEMORY: i32 = 12;

/// Nested source uses stack in proportion to its depth.
const STACK: usize = 64 << 20;

/// Longer requests come from something other than the package.
const MAX_REQUEST: usize = 256 << 20;

#[derive(serde::Deserialize)]
pub(crate) struct Request {
    pub(crate) entry: String,
    pub(crate) paths: Vec<String>,
    pub(crate) texts: Vec<String>,
}

#[derive(serde::Serialize)]
struct Answer<D> {
    diagnostics: Vec<D>,
    files: Vec<String>,
}

pub(crate) fn work(memory_mb: u64) -> ! {
    // The compiler works on its thread, so this one always sees the end of the
    // input, also when a compile never finishes.
    let (requests, received) = mpsc::channel::<Request>();
    #[cfg(target_os = "linux")]
    limit(libc::RLIMIT_DATA, (memory_mb << 20) + STACK as u64);
    #[cfg(not(target_os = "linux"))]
    std::thread::spawn(move || watch_memory(memory_mb));
    let hew = std::env::var_os(INSTALLED);
    let installed = hew.is_some();
    let started = std::thread::Builder::new()
        .stack_size(STACK)
        .spawn(move || match hew {
            Some(hew) => installed::serve(hew.as_ref(), &received),
            None => serve(&received),
        });
    if started.is_err() {
        std::process::exit(1);
    }
    let mut input = std::io::stdin().lock();
    while let Some(request) = read_request(&mut input) {
        if requests.send(request).is_err() {
            break;
        }
    }
    if installed {
        installed::end();
    }
    std::process::exit(0)
}

/// End this process when it has used more memory than it may. Other systems do
/// not count mapped memory in `RLIMIT_DATA`, and macOS refuses to set it.
#[cfg(not(target_os = "linux"))]
fn watch_memory(memory_mb: u64) {
    // macOS counts in bytes, FreeBSD in KiB.
    let unit = if cfg!(target_os = "macos") { 1 } else { 1024 };
    loop {
        // SAFETY: zeroes are a valid rusage, and the call only writes to it.
        let peak = unsafe {
            let mut usage: libc::rusage = std::mem::zeroed();
            libc::getrusage(libc::RUSAGE_SELF, &raw mut usage);
            u64::try_from(usage.ru_maxrss).unwrap_or(0) * unit
        };
        if peak > memory_mb << 20 {
            // SAFETY: this ends the process without running anything else.
            unsafe { libc::_exit(OUT_OF_MEMORY) };
        }
        std::thread::sleep(std::time::Duration::from_millis(10));
    }
}

#[cfg(all(target_os = "linux", target_env = "gnu"))]
type Resource = libc::__rlimit_resource_t;
#[cfg(not(all(target_os = "linux", target_env = "gnu")))]
type Resource = libc::c_int;

#[allow(trivial_numeric_casts, reason = "FreeBSD's limits are signed")]
fn limit(resource: Resource, value: u64) {
    let value = value as libc::rlim_t;
    let limit = libc::rlimit {
        rlim_cur: value,
        rlim_max: value,
    };
    // SAFETY: `limit` is a valid rlimit for the duration of the call.
    if unsafe { libc::setrlimit(resource, &raw const limit) } != 0 {
        std::process::exit(1);
    }
}

fn serve(requests: &mpsc::Receiver<Request>) {
    // A panic leaves the compiler in an unknown state, so the process ends.
    std::panic::set_hook(Box::new(|panic| {
        eprintln!("hew.compiler: {panic}");
        std::process::exit(101);
    }));
    let Ok(compiler) = Compiler::new(RUNTIME) else {
        std::process::exit(1);
    };
    compiler.warm_up();
    // Sources arrive as text. From here on nothing can open a file or socket.
    limit(libc::RLIMIT_NOFILE, 0);
    send(&[b"ready\n"]);
    for request in requests {
        let result = compiler.compile_project(&request.entry, request.paths, request.texts);
        let module = result.bytes.unwrap_or_default();
        reply(result.diagnostics, result.used_files, &module);
    }
}

pub(crate) fn reply<D: serde::Serialize>(diagnostics: Vec<D>, files: Vec<String>, module: &[u8]) {
    let answer =
        serde_json::to_vec(&Answer { diagnostics, files }).expect("diagnostics are plain data");
    let head = format!("{} {}\n", answer.len(), module.len());
    send(&[head.as_bytes(), &answer, module]);
}

pub(crate) fn send(parts: &[&[u8]]) {
    let mut output = std::io::stdout().lock();
    let sent = parts
        .iter()
        .try_for_each(|part| output.write_all(part))
        .and_then(|()| output.flush());
    if sent.is_err() {
        std::process::exit(0);
    }
}

fn read_request(input: &mut impl BufRead) -> Option<Request> {
    let mut head = String::new();
    input.read_line(&mut head).ok()?;
    let length: usize = head.trim_end().parse().ok()?;
    if length > MAX_REQUEST {
        return None;
    }
    let mut body = vec![0; length];
    input.read_exact(&mut body).ok()?;
    serde_json::from_slice(&body).ok()
}
