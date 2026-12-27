//! Running `wasm-ld`, inside this process or as a child.

/// Run `wasm-ld` with `arguments`.
#[cfg(feature = "lld")]
pub(crate) fn wasm_ld(arguments: &[&str]) -> Result<(), String> {
    use std::ffi::{c_char, c_int, CStr, CString};
    use std::sync::Mutex;

    extern "C" {
        fn hew_embed_wasm_ld(
            args: *const *const c_char,
            count: usize,
            messages: *mut *mut c_char,
        ) -> c_int;
        fn free(pointer: *mut std::ffi::c_void);
    }

    // LLD keeps its state in one process-wide context.
    static USABLE: Mutex<bool> = Mutex::new(true);
    let mut usable = USABLE.lock().map_err(|_| "the linker is unavailable")?;
    if !*usable {
        return Err("the linker stopped after an internal error; restart the app".to_string());
    }

    let arguments = std::iter::once("wasm-ld")
        .chain(arguments.iter().copied())
        .map(CString::new)
        .collect::<Result<Vec<_>, _>>()
        .map_err(|error| error.to_string())?;
    let pointers: Vec<_> = arguments.iter().map(|argument| argument.as_ptr()).collect();
    let mut messages = std::ptr::null_mut();
    // SAFETY: `pointers` holds `len` NUL-terminated strings that outlive the
    // call, and the lock keeps other links out of LLD's global context.
    let status = unsafe { hew_embed_wasm_ld(pointers.as_ptr(), pointers.len(), &raw mut messages) };
    let text = if messages.is_null() {
        String::new()
    } else {
        // SAFETY: the shim returns a NUL-terminated string this side frees once.
        unsafe {
            let text = CStr::from_ptr(messages).to_string_lossy().into_owned();
            free(messages.cast());
            text
        }
    };
    *usable = status != 2;
    if status == 0 {
        Ok(())
    } else {
        Err(text)
    }
}

/// Run `wasm-ld` with `arguments`.
#[cfg(not(feature = "lld"))]
pub(crate) fn wasm_ld(arguments: &[&str]) -> Result<(), String> {
    let output = std::process::Command::new("wasm-ld")
        .args(arguments)
        .output()
        .map_err(|error| format!("cannot start wasm-ld: {error}"))?;
    if output.status.success() {
        Ok(())
    } else {
        Err(String::from_utf8_lossy(&output.stderr).into_owned())
    }
}
