//! Plan a native debugger session before handing it the terminal.

use std::path::{Path, PathBuf};

use hew_symbolize::DebuggerInfo;

pub(super) enum Session<'a> {
    Launch(&'a Path, &'a [String]),
    Attach(u32),
}

enum Debugger {
    Gdb,
    Lldb,
    #[cfg(any(windows, test))]
    Cdb,
}

impl Session<'_> {
    pub(super) fn resolve(&self) -> Result<(String, Vec<String>), String> {
        let path = match self {
            Self::Launch(path, _) => Some(path.to_path_buf()),
            Self::Attach(pid) => executable_path(*pid),
        };
        // Permission to inspect a process can differ from permission to
        // attach. Keep the debugger's usual behaviour if inspection fails.
        let breakpoint = path.as_deref().is_none_or(|path| {
            let Some(info) = DebuggerInfo::inspect(path) else {
                return true;
            };
            if !info.has_debug_info {
                explain_missing_debug_info(path, &info);
            }
            info.has_fault_raise
        });
        let debugger = Debugger::find()?;
        Ok(debugger.invocation(self, breakpoint))
    }
}

fn explain_missing_debug_info(path: &Path, info: &DebuggerInfo) {
    eprintln!(
        "warning: no debug information found for {}. Source lines and local variables are unavailable.",
        path.display()
    );
    let fault = if info.has_fault_raise {
        "The debugger can still stop on Hew failures."
    } else {
        "The debugger cannot stop automatically on Hew failures."
    };
    eprintln!("{fault} You can inspect registers and disassembly.");
    if let Some(source) = &info.main_source {
        eprintln!("Stop the program, rebuild from the source directory and restart it.");
        eprintln!(
            "  hew build -g {} -o {}",
            hew_pkg::cli::shell_word(source),
            hew_pkg::cli::shell_word(&path.to_string_lossy())
        );
    } else {
        eprintln!("Rebuild with debug information and restart the program. For example, run `hew build -g main.hew -o app`.");
    }
}

/// A double-quoted argument for the debugger's command interpreter.
pub(super) fn quoted_argument(text: &str) -> String {
    let mut escaped = String::with_capacity(text.len() + 2);
    escaped.push('"');
    for ch in text.chars() {
        match ch {
            '\\' => escaped.push_str("\\\\"),
            '"' => escaped.push_str("\\\""),
            '\n' => escaped.push_str("\\n"),
            '\r' => escaped.push_str("\\r"),
            '\0' => escaped.push_str("\\0"),
            _ => escaped.push(ch),
        }
    }
    escaped.push('"');
    escaped
}

impl Debugger {
    fn find() -> Result<Self, String> {
        #[cfg(windows)]
        if std::env::var_os("PATH").is_some_and(|path| {
            std::env::split_paths(&path).any(|directory| directory.join("cdb.exe").is_file())
        }) {
            return Ok(Self::Cdb);
        }
        if crate::which_exists("gdb") {
            Ok(Self::Gdb)
        } else if crate::which_exists("lldb") {
            Ok(Self::Lldb)
        } else {
            Err("no debugger found. Install gdb, lldb or cdb.".to_string())
        }
    }

    fn invocation(&self, session: &Session<'_>, breakpoint: bool) -> (String, Vec<String>) {
        let mut args = Vec::new();
        let (name, option, command, separator) = match self {
            Self::Gdb => {
                // The image names our script too. Load it explicitly to avoid
                // gdb's warning about the untrusted auto-loaded copy.
                args.extend(["-q", "-iex", "set auto-load python-scripts off"].map(str::to_owned));
                if let Some(script) = crate::find_debug_script("hew-gdb.py") {
                    args.extend(["-x".to_owned(), script]);
                }
                if let Session::Attach(pid) = session {
                    args.extend(["-ex".to_owned(), format!("attach {pid}")]);
                }
                ("gdb", "-ex", "break hew_fault_raise", Some("--args"))
            }
            Self::Lldb => {
                if let Some(script) = crate::find_debug_script("hew_lldb.py") {
                    args.extend([
                        "-o".to_owned(),
                        format!("command script import {}", quoted_argument(&script)),
                    ]);
                }
                if let Session::Attach(pid) = session {
                    args.extend(["-o".to_owned(), format!("process attach --pid {pid}")]);
                }
                (
                    "lldb",
                    "-o",
                    "breakpoint set --name hew_fault_raise",
                    Some("--"),
                )
            }
            #[cfg(any(windows, test))]
            Self::Cdb => {
                if let Session::Attach(pid) = session {
                    args.extend(["-p".to_owned(), pid.to_string()]);
                }
                ("cdb.exe", "-c", "bu hew_fault_raise", None)
            }
        };
        if breakpoint {
            args.extend([option.to_owned(), command.to_owned()]);
        }
        if let Session::Launch(program, program_args) = session {
            args.extend(separator.map(str::to_owned));
            args.push(program.display().to_string());
            args.extend(program_args.iter().cloned());
        }
        (name.to_owned(), args)
    }
}

#[cfg(target_os = "linux")]
fn executable_path(pid: u32) -> Option<PathBuf> {
    std::fs::read_link(format!("/proc/{pid}/exe")).ok()
}

#[cfg(target_os = "macos")]
fn executable_path(pid: u32) -> Option<PathBuf> {
    use std::os::unix::ffi::OsStrExt;
    let mut path = [0_u8; libc::PROC_PIDPATHINFO_MAXSIZE as usize];
    let pid = i32::try_from(pid).ok()?;
    let size = u32::try_from(path.len()).ok()?;
    // SAFETY: path is writable for size bytes. The result excludes the NUL.
    let len = unsafe { libc::proc_pidpath(pid, path.as_mut_ptr().cast(), size) };
    let len = usize::try_from(len).ok()?;
    (len > 0).then(|| PathBuf::from(std::ffi::OsStr::from_bytes(&path[..len])))
}

#[cfg(target_os = "freebsd")]
fn executable_path(pid: u32) -> Option<PathBuf> {
    use std::os::unix::ffi::OsStrExt;
    let mib = [
        libc::CTL_KERN,
        libc::KERN_PROC,
        libc::KERN_PROC_PATHNAME,
        i32::try_from(pid).ok()?,
    ];
    let mut path = [0_u8; libc::PATH_MAX as usize];
    let mut len = path.len();
    // SAFETY: the four-element query only reads the process path. The
    // output buffer holds len bytes and sysctl updates len on success.
    let status = unsafe {
        libc::sysctl(
            mib.as_ptr(),
            4,
            path.as_mut_ptr().cast(),
            &raw mut len,
            std::ptr::null(),
            0,
        )
    };
    if status != 0 || len == 0 {
        return None;
    }
    let name = std::ffi::CStr::from_bytes_until_nul(&path).ok()?;
    Some(PathBuf::from(std::ffi::OsStr::from_bytes(name.to_bytes())))
}

#[cfg(windows)]
fn executable_path(pid: u32) -> Option<PathBuf> {
    use std::os::windows::ffi::OsStringExt;
    use windows_sys::Win32::Foundation::CloseHandle;
    use windows_sys::Win32::System::Threading::{
        OpenProcess, QueryFullProcessImageNameW, PROCESS_QUERY_LIMITED_INFORMATION,
    };

    let mut path = vec![0_u16; 32_768];
    let mut len = u32::try_from(path.len()).ok()?;
    // SAFETY: request only the image query right. The live handle is closed
    // once on both outcomes and the buffer holds len UTF-16 code units.
    let status = unsafe {
        let handle = OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, 0, pid);
        if handle.is_null() {
            return None;
        }
        let result = QueryFullProcessImageNameW(handle, 0, path.as_mut_ptr(), &raw mut len);
        CloseHandle(handle);
        result
    };
    (status != 0).then(|| PathBuf::from(std::ffi::OsString::from_wide(&path[..len as usize])))
}

#[cfg(not(any(
    target_os = "linux",
    target_os = "macos",
    target_os = "freebsd",
    windows
)))]
fn executable_path(_pid: u32) -> Option<PathBuf> {
    None
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn debugger_commands_keep_attach_and_program_arguments_without_a_breakpoint() {
        for (debugger, attach, breakpoint, separator) in [
            (
                Debugger::Gdb,
                ["-ex", "attach 123"],
                ["-ex", "break hew_fault_raise"],
                Some("--args"),
            ),
            (
                Debugger::Lldb,
                ["-o", "process attach --pid 123"],
                ["-o", "breakpoint set --name hew_fault_raise"],
                Some("--"),
            ),
            (
                Debugger::Cdb,
                ["-p", "123"],
                ["-c", "bu hew_fault_raise"],
                None,
            ),
        ] {
            let launch_args = ["--argument".to_owned()];
            let launch = Session::Launch(Path::new("my program"), &launch_args);
            for enable in [true, false] {
                let (_, args) = debugger.invocation(&Session::Attach(123), enable);
                let mut expected = attach.to_vec();
                if enable {
                    expected.extend(breakpoint);
                }
                assert!(
                    args.iter()
                        .map(String::as_str)
                        .collect::<Vec<_>>()
                        .ends_with(&expected),
                    "{args:?}"
                );
                let (_, args) = debugger.invocation(&launch, enable);
                let mut expected = Vec::new();
                if enable {
                    expected.extend(breakpoint);
                }
                expected.extend(separator);
                expected.extend(["my program", "--argument"]);
                assert!(
                    args.iter()
                        .map(String::as_str)
                        .collect::<Vec<_>>()
                        .ends_with(&expected),
                    "{args:?}"
                );
                assert_eq!(
                    args.iter().any(|arg| arg.contains("hew_fault_raise")),
                    enable
                );
            }
        }
    }

    #[test]
    fn quoted_argument_escapes_quotes_backslashes_and_line_breaks() {
        assert_eq!(
            quoted_argument("/tmp/a b\\c\"d\ne\rf\0g"),
            "\"/tmp/a b\\\\c\\\"d\\ne\\rf\\0g\""
        );
        assert!(
            !quoted_argument("a\nb\rc").contains(['\n', '\r', '\0']),
            "quoted argument must remain single-line"
        );
    }
}
