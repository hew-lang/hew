//! A peer waits for an acknowledgement before ending a one-byte transfer.
//! The reader therefore observes the data before either FIN or RST.
mod support;

use std::{fs, process::Command};
use support::{assert_success, bounded_hew_command, run_bounded_command, tempdir};

#[cfg(unix)]
mod tcp {
    use std::io::{Read, Write};
    use std::net::{TcpListener, TcpStream};
    use std::os::fd::AsRawFd;

    use super::*;

    fn reset_on_close(socket: &TcpStream) {
        let linger = libc::linger {
            l_onoff: 1,
            l_linger: 0,
        };
        assert_eq!(
            // SAFETY: the live socket borrows a correctly sized linger option.
            unsafe {
                libc::setsockopt(
                    socket.as_raw_fd(),
                    libc::SOL_SOCKET,
                    libc::SO_LINGER,
                    (&raw const linger).cast(),
                    std::mem::size_of_val(&linger).try_into().unwrap(),
                )
            },
            0
        );
    }

    fn exchange(socket: &mut TcpStream, byte: u8) {
        socket.write_all(&[byte]).unwrap();
        let mut ack = [0];
        socket.read_exact(&mut ack).unwrap();
        assert_eq!(ack, *b"x");
    }

    fn socket_runs(source: &str, expected: &[u8], serve: fn(TcpListener)) {
        support::require_codegen();
        let dir = tempdir();
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let source = source.replace("ADDRESS", &listener.local_addr().unwrap().to_string());
        fs::write(dir.path().join("socket.hew"), source).unwrap();
        for opt in ["0", "2"] {
            let binary = dir.path().join("socket");
            let build = bounded_hew_command(
                ["build", "socket.hew", "--opt-level", opt, "-o", "socket"],
                dir.path(),
                "build socket reads",
            );
            assert_success(&build, "build socket reads");
            for deterministic in [false, true] {
                let server = listener.try_clone().unwrap();
                let peer = std::thread::spawn(move || serve(server));
                let mut command = Command::new(&binary);
                if deterministic {
                    command.env("HEW_DETERMINISTIC", "seed=1");
                }
                let output = run_bounded_command(command, "socket reads");
                assert_success(&output, "socket reads");
                assert_eq!(output.stdout, expected);
                peer.join().unwrap();
            }
        }
    }

    #[test]
    fn socket_read_errors_are_terminal_items_and_leave_the_actor_alive() {
        socket_runs(
            include_str!("transport_reads/socket.hew"),
            b"alive\nalive\n",
            |server| {
                for reset in [false, true] {
                    for _ in 0..7 {
                        let (mut socket, _) = server.accept().unwrap();
                        exchange(&mut socket, b'\n');
                        if reset {
                            reset_on_close(&socket);
                        }
                    }
                }
            },
        );
    }

    #[test]
    fn losing_direct_receive_preserves_ready_bytes_and_reset() {
        socket_runs(
            include_str!("transport_reads/direct_select.hew"),
            b"preserved\n",
            |server| {
                for reset in [false, true] {
                    let (mut socket, _) = server.accept().unwrap();
                    let (mut barrier, _) = server.accept().unwrap();
                    exchange(&mut socket, b'a');
                    if reset {
                        reset_on_close(&socket);
                    } else {
                        socket.write_all(b"bbbb").unwrap();
                    }
                    // Follow the bytes with FIN so a lost read yields EOF instead of hanging.
                    drop(socket);
                    barrier.write_all(b"!").unwrap();
                }
            },
        );
    }
}

#[test]
fn wasi_preopened_directory_read_is_not_eof() {
    support::require_wasi_runner();
    let dir = tempdir();
    fs::create_dir(dir.path().join("folder")).unwrap();
    fs::write(dir.path().join("empty"), "").unwrap();
    fs::write(dir.path().join("data"), "ok").unwrap();
    for (name, source, expected) in [
        ("file", include_str!("transport_reads/file.hew"), "alive\n"),
        (
            "inherited",
            include_str!("transport_reads/inherited.hew"),
            "ready\nalive\n",
        ),
        (
            "pipe",
            include_str!("transport_reads/pipe.hew"),
            "accepted\n",
        ),
    ] {
        let path = dir.path().join(format!("{name}.hew"));
        fs::write(&path, source).unwrap();
        for opt in ["0", "2"] {
            let build = bounded_hew_command(
                [
                    "build",
                    path.to_str().unwrap(),
                    "--target",
                    "wasm32-wasi",
                    "--opt-level",
                    opt,
                    "-o",
                    "read.wasm",
                ],
                dir.path(),
                "build WASI read",
            );
            assert_success(&build, "build WASI read");
            let mut run = support::wasmtime::run_command().unwrap();
            run.current_dir(dir.path()).args([
                "--env",
                "HEW_DETERMINISTIC=schedule=fifo",
                "--dir",
                ".",
                "read.wasm",
            ]);
            let output = run_bounded_command(run, "preopened file read");
            check_read(name, &output, expected);
        }
    }
}

fn check_read(name: &str, output: &std::process::Output, expected: &str) {
    let crashed = name == "pipe";
    assert_eq!(
        output.status.code(),
        Some(i32::from(crashed)),
        "{}",
        support::describe_output(output)
    );
    assert_eq!(
        output.stdout,
        expected.as_bytes(),
        "{}",
        support::describe_output(output)
    );
    if crashed {
        assert!(
            String::from_utf8_lossy(&output.stderr).contains("pipe faulted"),
            "{}",
            support::describe_output(output)
        );
    }
}

#[test]
fn a_deadline_is_a_value_but_a_pipe_producer_crash_still_faults() {
    support::require_codegen();
    let dir = tempdir();
    fs::write(dir.path().join("data"), "ok").unwrap();
    for (name, source, expected) in [
        (
            "expired",
            include_str!("transport_reads/expired.hew"),
            "alive\n",
        ),
        (
            "deadline",
            include_str!("transport_reads/deadline.hew"),
            "alive\n",
        ),
        (
            "pipe",
            include_str!("transport_reads/pipe.hew"),
            "accepted\n",
        ),
        (
            "inherited",
            include_str!("transport_reads/inherited.hew"),
            "ready\nalive\n",
        ),
    ] {
        let path = dir.path().join(format!("{name}.hew"));
        fs::write(&path, source).unwrap();
        for opt in ["0", "2"] {
            let binary = hew_testutil::compiled_binary_path(dir.path(), name);
            let mut command = Command::new(support::hew_binary());
            command
                .arg("build")
                .arg(&path)
                .args(["--opt-level", opt, "-o"])
                .arg(&binary);
            let build = run_bounded_command(command, "build reader controls");
            assert_success(&build, "build reader controls");
            for deterministic in [false, true] {
                // Virtual time advances only after the reader parks on the gate.
                if matches!(name, "inherited" | "expired") && !deterministic {
                    continue;
                }
                let mut command = Command::new(&binary);
                command.current_dir(dir.path());
                if deterministic {
                    command.env("HEW_DETERMINISTIC", "schedule=fifo");
                }
                let output = run_bounded_command(command, "reader controls");
                check_read(name, &output, expected);
            }
        }
    }
}
