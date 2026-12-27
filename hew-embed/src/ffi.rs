//! The C interface apps call, declared in `include/hew_embed.h`.

use std::ffi::{c_char, CStr, CString};
use std::path::Path;

use crate::Compiler;

/// The answer to one compile. Release it with [`hew_embed_result_free`].
#[repr(C)]
#[derive(Debug)]
pub struct HewEmbedResult {
    /// `{"diagnostics": [...], "used_files": [...]}`, or `{"error": "..."}`.
    pub json: *mut c_char,
    /// The wasm module, or null when the program has errors.
    pub module: *mut u8,
    pub module_len: usize,
}

fn c_string(text: String) -> *mut c_char {
    CString::new(text.replace('\0', "\u{fffd}"))
        .expect("NULs were replaced")
        .into_raw()
}

/// One diagnostic as JSON, with the code `hew build --format json` reports.
fn coded(diagnostic: &hew_wasm::sandbox::Diagnostic) -> serde_json::Value {
    let (code, message) = hew_types::error::reported_code(&diagnostic.kind, &diagnostic.message);
    let mut json = serde_json::json!(diagnostic);
    json["code"] = code
        .map_or_else(|| diagnostic.kind.clone(), Into::into)
        .into();
    json["message"] = message.into();
    json
}

/// Run `body`, turning a compiler panic into an error the app can show.
fn guarded<T>(body: impl FnOnce() -> Result<T, String>) -> Result<T, String> {
    std::panic::catch_unwind(std::panic::AssertUnwindSafe(body)).unwrap_or_else(|panic| {
        let message = panic
            .downcast_ref::<String>()
            .map(String::as_str)
            .or_else(|| panic.downcast_ref::<&str>().copied())
            .unwrap_or("unknown cause");
        Err(format!("internal compiler error: {message}"))
    })
}

/// Prepare a compiler for one runtime module. Returns null on failure and
/// stores a message in `error`, to be released with [`hew_embed_string_free`].
///
/// # Safety
///
/// `runtime` must point to `runtime_len` readable bytes, `scratch_dir` to a
/// NUL-terminated string, and `error` to a writable pointer.
#[no_mangle]
pub unsafe extern "C" fn hew_embed_new(
    runtime: *const u8,
    runtime_len: usize,
    scratch_dir: *const c_char,
    error: *mut *mut c_char,
) -> *mut Compiler {
    let compiler = guarded(|| {
        // SAFETY: the caller promises both buffers.
        let (runtime, scratch) = unsafe {
            (
                std::slice::from_raw_parts(runtime, runtime_len),
                CStr::from_ptr(scratch_dir),
            )
        };
        let scratch = scratch.to_str().map_err(|error| error.to_string())?;
        Compiler::new(runtime, Path::new(scratch))
    });
    match compiler {
        Ok(compiler) => Box::into_raw(Box::new(compiler)),
        Err(message) => {
            // SAFETY: the caller promises a writable pointer.
            unsafe { *error = c_string(message) };
            std::ptr::null_mut()
        }
    }
}

/// Compile a JSON `{entry, files: [{path, source}]}` project. Calls may come
/// from any thread.
///
/// # Safety
///
/// `compiler` must come from [`hew_embed_new`], and `project` must be a
/// NUL-terminated string.
#[no_mangle]
pub unsafe extern "C" fn hew_embed_compile(
    compiler: *const Compiler,
    project: *const c_char,
) -> HewEmbedResult {
    let compiled = guarded(|| {
        // SAFETY: the caller promises both pointers.
        let (compiler, project) = unsafe { (&*compiler, CStr::from_ptr(project)) };
        compiler.compile(project.to_str().map_err(|error| error.to_string())?)
    });
    let (json, module) = match compiled {
        Ok(compiled) => (
            serde_json::json!({
                "diagnostics": compiled.diagnostics.iter().map(coded).collect::<Vec<_>>(),
                "used_files": compiled.used_files,
            }),
            compiled.module,
        ),
        Err(message) => (serde_json::json!({ "error": message }), None),
    };
    let (module, module_len) = module.map_or((std::ptr::null_mut(), 0), |module| {
        let module = module.into_boxed_slice();
        let len = module.len();
        (Box::into_raw(module).cast::<u8>(), len)
    });
    HewEmbedResult {
        json: c_string(json.to_string()),
        module,
        module_len,
    }
}

/// Release what [`hew_embed_compile`] returned.
///
/// # Safety
///
/// `result` must be an answer that has not been released.
#[no_mangle]
pub unsafe extern "C" fn hew_embed_result_free(result: HewEmbedResult) {
    // SAFETY: both pointers were made by `hew_embed_compile`.
    unsafe {
        hew_embed_string_free(result.json);
        if !result.module.is_null() {
            drop(Box::from_raw(std::ptr::slice_from_raw_parts_mut(
                result.module,
                result.module_len,
            )));
        }
    }
}

/// Release a message from [`hew_embed_new`].
///
/// # Safety
///
/// `text` must be null or a message that has not been released.
#[no_mangle]
pub unsafe extern "C" fn hew_embed_string_free(text: *mut c_char) {
    if !text.is_null() {
        // SAFETY: the caller promises the string came from this library.
        drop(unsafe { CString::from_raw(text) });
    }
}

/// Release a compiler. No compile may be running on it.
///
/// # Safety
///
/// `compiler` must be null or come from [`hew_embed_new`], unreleased.
#[no_mangle]
pub unsafe extern "C" fn hew_embed_free(compiler: *mut Compiler) {
    if !compiler.is_null() {
        // SAFETY: the caller promises sole ownership.
        drop(unsafe { Box::from_raw(compiler) });
    }
}
