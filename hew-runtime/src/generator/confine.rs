//! The system's own refusal of sockets and processes in a generator.
//!
//! It holds for code that never reaches [`super::host`], such as a library
//! that opens its own socket. Where the system has no such rule, or declines
//! to install it, the checks in [`super`] still stand.

/// Refuse sockets, new programs and signals to other processes for the rest of
/// this process, if it is a generator.
pub(crate) fn confine() {
    if super::enabled() {
        platform::confine();
    }
}

#[cfg(all(
    target_os = "linux",
    target_endian = "little",
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
mod platform {
    use libc::{
        c_long, c_ulong, sock_filter, sock_fprog, BPF_ABS, BPF_JEQ, BPF_JGE, BPF_JMP, BPF_K,
        BPF_LD, BPF_RET, BPF_W, SECCOMP_RET_ALLOW, SECCOMP_RET_ERRNO,
    };

    #[cfg(target_arch = "x86_64")]
    const ARCH: u32 = 0xC000_003E; // AUDIT_ARCH_X86_64
    #[cfg(target_arch = "aarch64")]
    const ARCH: u32 = 0xC000_00B7; // AUDIT_ARCH_AARCH64

    // Offsets in `struct seccomp_data`.
    const NUMBER: u32 = 0;
    const ARCHITECTURE: u32 = 4;
    const FIRST_ARGUMENT: u32 = 16;

    /// x86-64 numbers from here up are the x32 interface to the same calls.
    const X32: u32 = 0x4000_0000;

    /// `socketpair` stays, because it reaches no other process. `io_uring`
    /// goes, because it opens sockets without calling `socket`.
    const REFUSED: &[c_long] = &[
        libc::SYS_socket,
        libc::SYS_connect,
        libc::SYS_bind,
        libc::SYS_io_uring_setup,
        libc::SYS_execve,
        libc::SYS_execveat,
        libc::SYS_ptrace,
        libc::SYS_process_vm_readv,
        libc::SYS_process_vm_writev,
        libc::SYS_pidfd_open,
        libc::SYS_pidfd_getfd,
        libc::SYS_pidfd_send_signal,
        libc::SYS_tkill,
    ];

    fn step(code: u32, k: u32, jt: u8, jf: u8) -> sock_filter {
        sock_filter {
            code: u16::try_from(code).expect("a BPF opcode fits 16 bits"),
            jt,
            jf,
            k,
        }
    }

    fn load(offset: u32) -> sock_filter {
        step(BPF_LD | BPF_W | BPF_ABS, offset, 0, 0)
    }

    fn is(value: u32, jt: u8, jf: u8) -> sock_filter {
        step(BPF_JMP | BPF_JEQ | BPF_K, value, jt, jf)
    }

    fn call(number: c_long) -> u32 {
        u32::try_from(number).expect("a system call number fits 32 bits")
    }

    fn filter() -> Vec<sock_filter> {
        let allow = step(BPF_RET | BPF_K, SECCOMP_RET_ALLOW, 0, 0);
        let refuse = step(
            BPF_RET | BPF_K,
            SECCOMP_RET_ERRNO | libc::EPERM.cast_unsigned(),
            0,
            0,
        );
        let mut steps = vec![
            load(ARCHITECTURE),
            is(ARCH, 1, 0),
            refuse,
            load(NUMBER),
            step(BPF_JMP | BPF_JGE | BPF_K, X32, 0, 1),
            refuse,
        ];
        for &number in REFUSED {
            steps.extend([is(call(number), 0, 1), refuse]);
        }
        // `raise` and `abort` signal this process.
        steps.extend([
            is(call(libc::SYS_kill), 2, 0),
            is(call(libc::SYS_tgkill), 1, 0),
            allow,
            load(FIRST_ARGUMENT),
            is(std::process::id(), 0, 1),
            allow,
            refuse,
        ]);
        steps
    }

    pub(super) fn confine() {
        let mut steps = filter();
        let program = sock_fprog {
            len: u16::try_from(steps.len()).expect("the filter is short"),
            filter: steps.as_mut_ptr(),
        };
        let (on, unused): (c_ulong, c_ulong) = (1, 0);
        // SAFETY: neither call keeps `program`, which outlives both. The
        // filter applies to every thread, and an older kernel refuses it
        // without effect.
        unsafe {
            if libc::prctl(libc::PR_SET_NO_NEW_PRIVS, on, unused, unused, unused) == 0 {
                libc::syscall(
                    libc::SYS_seccomp,
                    libc::SECCOMP_SET_MODE_FILTER,
                    libc::SECCOMP_FILTER_FLAG_TSYNC,
                    &raw const program,
                );
            }
        }
    }
}

#[cfg(target_os = "macos")]
mod platform {
    use std::ffi::{c_char, c_int};

    // Deprecated since macOS 10.8 in favour of App Sandbox, which applies to
    // signed application bundles only; system tools still use this call.
    extern "C" {
        fn sandbox_init(profile: *const c_char, flags: u64, error: *mut *mut c_char) -> c_int;
        fn sandbox_free_error(error: *mut c_char);
    }

    pub(super) fn confine() {
        let profile = c"(version 1)(allow default)(deny network*)(deny process-fork)(deny process-exec*)(deny signal)(allow signal (target self))";
        let mut error = std::ptr::null_mut();
        // SAFETY: `profile` is a C string and `error` receives null or a
        // message this call owns.
        unsafe {
            if sandbox_init(profile.as_ptr(), 0, &raw mut error) != 0 && !error.is_null() {
                sandbox_free_error(error);
            }
        }
    }
}

#[cfg(not(any(
    target_os = "macos",
    all(
        target_os = "linux",
        target_endian = "little",
        any(target_arch = "x86_64", target_arch = "aarch64")
    )
)))]
mod platform {
    pub(super) fn confine() {}
}

#[cfg(all(
    test,
    any(
        target_os = "macos",
        all(
            target_os = "linux",
            target_endian = "little",
            any(target_arch = "x86_64", target_arch = "aarch64")
        )
    )
))]
mod tests {
    use std::io::{ErrorKind, Read as _, Write as _};

    /// The raw calls stand for code that never reaches [`super::super::host`].
    #[test]
    fn system_refuses_sockets_and_processes() {
        if std::env::var_os("HEW_GENERATE_POLICY").is_some() {
            // macOS looks a path up before it asks the sandbox, so a real one.
            let directory = tempfile::tempdir().unwrap();
            let local = directory.path().join("s");
            let _listener = std::os::unix::net::UnixListener::bind(&local).unwrap();
            // Threads that exist already are confined with the others.
            let (go, wait) = std::sync::mpsc::channel::<()>();
            let earlier = std::thread::spawn(move || {
                wait.recv().unwrap();
                std::net::TcpListener::bind("127.0.0.1:0").map(drop)
            });
            // The call every compiled program makes first.
            let no_table = std::ptr::null();
            // SAFETY: a null version and null tables register nothing.
            unsafe {
                crate::symtab_abi::hew_image_register(
                    std::ptr::null(),
                    no_table,
                    no_table,
                    no_table,
                    no_table,
                );
            }
            go.send(()).unwrap();
            let refusals = [
                ("earlier thread", earlier.join().unwrap()),
                (
                    "TCP listener",
                    std::net::TcpListener::bind("127.0.0.1:0").map(drop),
                ),
                (
                    "UDP socket",
                    std::net::UdpSocket::bind("127.0.0.1:0").map(drop),
                ),
                (
                    "local socket",
                    std::os::unix::net::UnixStream::connect(&local).map(drop),
                ),
                (
                    "process",
                    std::process::Command::new("/bin/sh")
                        .args(["-c", "exit 0"])
                        .status()
                        .map(drop),
                ),
                // SAFETY: signal 0 only asks whether the signal may be sent.
                ("signal to the parent", unsafe {
                    if libc::kill(libc::getppid(), 0) == 0 {
                        Ok(())
                    } else {
                        Err(std::io::Error::last_os_error())
                    }
                }),
            ];
            for (what, result) in refusals {
                let error = result.expect_err(what);
                assert_eq!(error.kind(), ErrorKind::PermissionDenied, "{what}");
            }

            // What the runtime itself needs still works.
            let (mut left, mut right) = std::os::unix::net::UnixStream::pair().unwrap();
            left.write_all(b"x").unwrap();
            right.read_exact(&mut [0]).unwrap();
            // SAFETY: signal 0 only asks whether the signal may be sent.
            assert_eq!(unsafe { libc::kill(libc::getpid(), 0) }, 0);
            return;
        }
        let output = std::process::Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "generator::confine::tests::system_refuses_sockets_and_processes",
                "--nocapture",
            ])
            // An unreadable record still marks the process as a generator.
            .env("HEW_GENERATE_POLICY", "{}")
            // LeakSanitizer stops a process through the calls that are refused here.
            .env("LSAN_OPTIONS", "detect_leaks=0")
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}\n{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
    }
}
