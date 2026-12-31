//! The native half of the `hew.compiler` package.
//!
//! A compile runs in a separate process: the program starts itself again with
//! `HEW_COMPILER_WORKER` set, and [`ENTRY`] takes over before `main`. A compile
//! cannot be stopped from inside, can run out of stack or memory, and could
//! crash, so only a process of its own keeps those away from the program.

#[cfg(unix)]
mod installed;
#[cfg(unix)]
mod worker;

use hew_cabi::string::{string_as_str, string_from_str, HewString};

const RUNTIME: &[u8] = include_bytes!(concat!(env!("OUT_DIR"), "/hew_runtime.wasm"));

/// Set in a worker's environment. Its value is the memory limit in MiB.
const WORKER: &str = "HEW_COMPILER_WORKER";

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
            worker::work(memory.unwrap_or(256));
        }
    }
    enter
};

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
        "stack.js" => include_bytes!(concat!(env!("OUT_DIR"), "/stack.js")),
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
