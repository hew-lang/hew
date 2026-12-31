//! The native half of the `hew.compiler` package.
//!
//! A compile runs in a separate process: the program starts itself again with
//! `HEW_COMPILER_WORKER` set, and [`ENTRY`] takes over before `main`. A compile
//! cannot be stopped from inside, can run out of stack or memory, and could
//! crash, so only a process of its own keeps those away from the program.
//!
//! The worker reads requests from standard input and writes to standard output.
//! It ends when its input does, also in the middle of a compile.
//!
//! - It writes `ready\n` once the compiler and the standard library are loaded.
//! - A request is a length in decimal, a newline and that many bytes of JSON.
//! - An answer is two lengths and a newline, then JSON and the module's bytes.

#[cfg(unix)]
mod installed;

use hew_browser_compiler::Compiler;
use hew_cabi::string::{string_as_str, string_from_str, HewString};
use std::io::{BufRead, Write};
use std::sync::mpsc;

const RUNTIME: &[u8] = include_bytes!(concat!(env!("OUT_DIR"), "/hew_runtime.wasm"));

/// Set in a worker's environment. Its value is the memory limit in MiB.
const WORKER: &str = "HEW_COMPILER_WORKER";

/// Set in the environment of a worker that hands each compile to an installed
/// `hew`. Its value is the path of that program.
const INSTALLED: &str = "HEW_COMPILER_INSTALLED";

/// The exit status after going over the memory limit. `compiler.hew` names it.
#[cfg(all(unix, not(target_os = "linux")))]
const OUT_OF_MEMORY: i32 = 12;

/// Nested source uses stack in proportion to its depth.
const STACK: usize = 64 << 20;

/// Longer requests come from something other than the package.
const MAX_REQUEST: usize = 256 << 20;

#[derive(serde::Deserialize)]
struct Request {
    entry: String,
    paths: Vec<String>,
    texts: Vec<String>,
}

#[derive(serde::Serialize)]
struct Answer<D> {
    diagnostics: Vec<D>,
    files: Vec<String>,
}

#[cfg(unix)]
#[used]
#[cfg_attr(
    any(target_os = "linux", target_os = "freebsd"),
    link_section = ".init_array"
)]
#[cfg_attr(target_os = "macos", link_section = "__DATA,__mod_init_func")]
static ENTRY: extern "C" fn() = {
    extern "C" fn enter() {
        if let Some(memory) = std::env::var_os(WORKER) {
            let memory = memory.to_str().and_then(|text| text.parse().ok());
            work(memory.unwrap_or(256));
        }
    }
    enter
};

#[cfg(unix)]
fn work(memory_mb: u64) -> ! {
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
#[cfg(all(unix, not(target_os = "linux")))]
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
#[cfg(all(unix, not(all(target_os = "linux", target_env = "gnu"))))]
type Resource = libc::c_int;

#[cfg(unix)]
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

#[cfg(unix)]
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

#[cfg(unix)]
fn reply<D: serde::Serialize>(diagnostics: Vec<D>, files: Vec<String>, module: &[u8]) {
    let answer =
        serde_json::to_vec(&Answer { diagnostics, files }).expect("diagnostics are plain data");
    let head = format!("{} {}\n", answer.len(), module.len());
    send(&[head.as_bytes(), &answer, module]);
}

#[cfg(unix)]
fn send(parts: &[&[u8]]) {
    let mut output = std::io::stdout().lock();
    let sent = parts
        .iter()
        .try_for_each(|part| output.write_all(part))
        .and_then(|()| output.flush());
    if sent.is_err() {
        std::process::exit(0);
    }
}

#[cfg(unix)]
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

/// The program that a worker runs, which is this one. Empty where [`ENTRY`]
/// does not take over, so that a program never starts itself again and again.
#[no_mangle]
pub extern "C" fn hew_compiler_program() -> *mut HewString {
    if cfg!(not(unix)) || std::env::var_os(WORKER).is_some() {
        return string_from_str("");
    }
    if cfg!(target_os = "linux") {
        // Still this program after its file is replaced or deleted.
        return string_from_str("/proc/self/exe");
    }
    let path = std::env::current_exe().unwrap_or_default();
    string_from_str(&path.to_string_lossy())
}

/// Where a worker with an installed `hew` puts its files.
fn folder_of(worker: u32) -> std::path::PathBuf {
    std::env::temp_dir().join(format!("hew-compiler-{worker}"))
}

/// Delete the files of a worker that was stopped.
#[no_mangle]
pub extern "C" fn hew_compiler_tidy(worker: i64) {
    let Ok(worker) = u32::try_from(worker) else {
        return;
    };
    let folder = folder_of(worker);
    // A `hew` that is just ending can still add a file.
    for _ in 0..5 {
        match std::fs::remove_dir_all(&folder) {
            Err(error) if error.kind() != std::io::ErrorKind::NotFound => {
                std::thread::sleep(std::time::Duration::from_millis(5));
            }
            _ => break,
        }
    }
}

/// Hew's `bytes`, as `hew-runtime` lays it out.
#[derive(Debug)]
#[repr(C)]
pub struct Bytes {
    data: *mut u8,
    offset: u32,
    length: u32,
}

extern "C" {
    fn hew_bytes_literal_new(data: *const u8, length: u32, out: *mut Bytes);
}

/// A file a page needs to run compiled programs, or empty bytes.
///
/// # Safety
///
/// `name` must be a live Hew string.
///
/// # Panics
///
/// Never: the embedded files are far below 4 GiB.
#[no_mangle]
pub unsafe extern "C" fn hew_compiler_web_file(name: *const HewString) -> Bytes {
    // SAFETY: the caller passes a live Hew string.
    let file: &[u8] = match unsafe { string_as_str(name) } {
        "hew_runtime.wasm" => RUNTIME,
        "index.js" => include_bytes!(concat!(env!("OUT_DIR"), "/index.js")),
        "wasi.js" => include_bytes!(concat!(env!("OUT_DIR"), "/wasi.js")),
        "worker.js" => include_bytes!(concat!(env!("OUT_DIR"), "/worker.js")),
        _ => &[],
    };
    let length = u32::try_from(file.len()).expect("embedded files are small");
    let mut copy = Bytes {
        data: std::ptr::null_mut(),
        offset: 0,
        length: 0,
    };
    // SAFETY: the runtime copies `length` readable bytes into `copy`.
    unsafe { hew_bytes_literal_new(file.as_ptr(), length, &raw mut copy) };
    copy
}
