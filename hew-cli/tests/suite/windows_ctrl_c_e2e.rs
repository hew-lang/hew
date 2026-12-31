//! Ctrl-C from a real Windows console ends a compiled program's `main`.
#![cfg(windows)]

use crate::support;

use std::io::{BufRead, BufReader, Read};
use std::os::windows::process::CommandExt;
use std::process::{Command, Stdio};
use std::time::{Duration, Instant};

use support::{hew_binary, require_codegen, run_bounded_command, tempdir};
use windows_sys::Win32::System::Console::{
    AttachConsole, FreeConsole, GenerateConsoleCtrlEvent, SetConsoleCtrlHandler, CTRL_C_EVENT,
};
use windows_sys::Win32::System::Threading::CREATE_NEW_CONSOLE;

/// The status Windows gives a process that Ctrl-C ended.
const STATUS_CONTROL_C_EXIT: u32 = 0xC000_013A;

/// Press Ctrl-C in the console of process `pid`. This process joins that
/// console, which holds only the program, and ignores the event itself.
fn press_ctrl_c(pid: u32) {
    // SAFETY: plain console calls; every result that matters is checked.
    unsafe {
        FreeConsole();
        assert_ne!(
            AttachConsole(pid),
            0,
            "attach to the program's console: {}",
            std::io::Error::last_os_error()
        );
        assert_ne!(SetConsoleCtrlHandler(None, 1), 0);
        assert_ne!(GenerateConsoleCtrlEvent(CTRL_C_EVENT, 0), 0);
    }
}

fn ctrl_c_ends(work: &str, after: &[&str]) {
    ctrl_c_ends_program(
        &format!(
            r#"import std.os;

actor Saver {{
    receive fn ping() {{}}
    receive fn save() {{
        sleep(200ms);
        println("SAVED");
    }}
}}

fn main() {{
    let saver = spawn Saver;
    saver.ping().expect("ping");
    defer {{
        println("CLEANUP");
    }}
    println("READY");
    {work}
    println("END");
}}
"#
        ),
        after,
    );
}

fn ctrl_c_ends_program(program: &str, after: &[&str]) {
    require_codegen();
    let directory = tempdir();
    let source = directory.path().join("p.hew");
    std::fs::write(&source, program).unwrap();
    let binary = directory.path().join("p.exe");
    let mut build = Command::new(hew_binary());
    build.arg("build").arg(&source).arg("-o").arg(&binary);
    let output = run_bounded_command(build, "build Ctrl-C fixture");
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );

    let mut program = Command::new(&binary)
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .creation_flags(CREATE_NEW_CONSOLE)
        .spawn()
        .expect("start the program");
    let mut stdout = BufReader::new(program.stdout.take().unwrap());
    let mut ready = String::new();
    stdout.read_line(&mut ready).unwrap();
    assert_eq!(ready.trim_end(), "READY");
    press_ctrl_c(program.id());
    let deadline = Instant::now() + Duration::from_secs(20);
    let status = loop {
        if let Some(status) = program.try_wait().unwrap() {
            break status;
        }
        if Instant::now() > deadline {
            let _ = program.kill();
            panic!("Ctrl-C left the program running");
        }
        std::thread::sleep(Duration::from_millis(10));
    };
    let mut report = String::new();
    program
        .stderr
        .take()
        .unwrap()
        .read_to_string(&mut report)
        .unwrap();
    let mut rest: Vec<_> = stdout.lines().map(Result::unwrap).collect();
    // An accepted turn and the clean-up of `main` overlap.
    rest.sort();
    assert_eq!(rest, after, "{status} {report}");
    assert_eq!(
        status.code(),
        Some(STATUS_CONTROL_C_EXIT.cast_signed()),
        "{report}"
    );
}

#[test]
fn ctrl_c_ends_a_sleeping_main() {
    ctrl_c_ends("sleep(1h);", &["CLEANUP"]);
}

#[test]
fn ctrl_c_ends_a_computing_main() {
    ctrl_c_ends(
        "var x = 1; for i in 0..1000000000000 { x = (x * 31 + i) % 1000003; } println(f\"{x}\");",
        &["CLEANUP"],
    );
}

#[test]
fn ctrl_c_finishes_the_call_main_waits_for() {
    ctrl_c_ends("saver.save().expect(\"save\");", &["CLEANUP", "SAVED"]);
}

#[test]
fn ctrl_c_leaves_the_end_to_a_main_that_waits_for_it() {
    ctrl_c_ends(
        "os.wait_for_shutdown(); saver.save().expect(\"save\");",
        &["CLEANUP", "END", "SAVED"],
    );
}

#[test]
fn ctrl_c_runs_the_cleanup_of_a_program_without_actors() {
    for work in [
        "sleep(1h);",
        "var x = 1; for i in 0..1000000000000 { x = (x * 31 + i) % 1000003; } println(x);",
    ] {
        ctrl_c_ends_program(
            &format!(
                "fn main() {{ defer {{ println(\"CLEANUP\"); }} println(\"READY\"); {work} \
                 println(\"END\"); }}"
            ),
            &["CLEANUP"],
        );
    }
}
