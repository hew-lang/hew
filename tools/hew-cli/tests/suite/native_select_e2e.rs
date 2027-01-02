//! First-completion select publishes an ordinary error only after loser cleanup.

use crate::support;

use std::process::Command;
use support::{describe_output, hew_binary, require_codegen, run_bounded_command, tempdir};

fn run_select(source: &str, expected: &str) {
    check_select(source, |output| assert_eq!(output, expected));
}

fn check_select(source: &str, check: impl Fn(&str)) {
    require_codegen();
    let directory = tempdir();
    let input = directory.path().join("select.hew");
    std::fs::write(&input, source).unwrap();
    for opt in ["0", "2"] {
        let binary = hew_testutil::compiled_binary_path(directory.path(), &format!("select-{opt}"));
        let mut build = Command::new(hew_binary());
        build
            .args(["build", crate::support::LINK])
            .arg(&input)
            .args(["--opt-level", opt, "-o"])
            .arg(&binary);
        let output = run_bounded_command(build, format!("build select O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));
        let mut run = Command::new(binary);
        run.env("HEW_DETERMINISTIC", "schedule=fifo");
        let output = run_bounded_command(run, format!("run select O{opt} on the FIFO driver"));
        assert!(output.status.success(), "{}", describe_output(&output));
        assert!(output.stderr.is_empty(), "{}", describe_output(&output));
        check(&String::from_utf8_lossy(&output.stdout));
    }
}

#[test]
fn select_evaluates_inputs_in_order_and_drains_losers_before_an_err_result() {
    run_select(
        r#"import std.stream;

fn prepare(value: i64) -> i64 {
    println(value);
    value
}

fn wait(value: i64, start: stream.Sink<i64>, gate: stream.Stream<i64>) -> Result<i64, string> {
    defer println(100 + value);
    start.send(1).expect("started");
    gate.recv();
    Result.Ok(value)
}

fn fail(value: i64, started: stream.Stream<i64>) -> Result<i64, string> {
    defer println(100 + value);
    started.recv().expect("started");
    Result.Err("winner")
}

fn main() {
    let (start, started): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(0).expect("start");
    let (_hold, gate): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(0).expect("gate");
    let result = select {
        v from wait(prepare(1), start, gate) => v,
        v from fail(prepare(2), started) => v,
    };
    match result {
        .Ok(value) => println(value),
        .Err(message) => println(message),
    }
}
"#,
        "1\n2\n102\n101\nwinner\n",
    );
}

#[test]
fn select_closes_losing_generators_and_keeps_the_winner_usable() {
    run_select(
        include_str!("../../../../tests/core-acceptance/cases/select-loser-generator-cleanup.hew"),
        "closed loser\nselected\ndone\nclosed winner\n",
    );
}

#[test]
fn parent_deadline_drains_all_select_children_before_recovery() {
    check_select(
        r#"fn work(label: string) -> string {
    defer println(label);
    sleep(5s);
    "unreachable"
}

fn main() {
    scope within 20ms {
        let result = select {
            v from work("first") => v,
            v from work("second") => v,
        };
        println(result);
    } handle failure {
        match failure {
            .Deadline { message } => println("deadline"),
            .Fault { message } => panic(message),
        }
    };
    println("continued");
}
"#,
        |output| {
            let prefix = output
                .strip_suffix("deadline\ncontinued\n")
                .expect("cleanup must precede recovery");
            let mut children = prefix.lines().collect::<Vec<_>>();
            children.sort_unstable();
            assert_eq!(children, ["first", "second"]);
        },
    );
}

#[test]
fn loser_cleanup_fault_releases_the_selected_owner_before_recovery() {
    run_select(
        r#"import std.stream;

gen fn held(label: string) -> string {
    defer println(label);
    yield label;
    yield "again";
}

gen fn broken() -> string {
    defer panic("loser cleanup");
    yield "started";
}

fn slow(start: stream.Sink<i64>, gate: stream.Stream<i64>) -> Generator<string, ()> {
    let values = broken();
    let _first = values.next();
    start.send(1).expect("started");
    gate.recv();
    values
}

fn fast(started: stream.Stream<i64>) -> Generator<string, ()> {
    let values = held("winner cleanup");
    let _first = values.next();
    started.recv().expect("started");
    values
}

fn main() {
    scope {
        let (start, started): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(0).expect("start");
        let (_hold, gate): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(0).expect("gate");
        let _winner = select {
            v from slow(start, gate) => v,
            v from fast(started) => v,
        };
        println("unreachable");
    } handle failure {
        match failure {
            .Fault { message } => println(message.contains("loser cleanup")),
            .Deadline { message } => panic(message),
        }
        println("recovered");
    };
}
"#,
        "winner cleanup\ntrue\nrecovered\n",
    );
}

// Core acceptance ordinarily selects the driver after compilation. Run the
// same programs through the CLI so deterministic admission sees every call.
#[test]
fn deterministic_run_admits_first_ok_manifests() {
    require_codegen();
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/core-acceptance");
    for name in [
        "first-ok",
        "first-ok-owned",
        "first-ok-fault",
        "first-ok-divide",
        "first-ok-loser-fault",
    ] {
        let manifest = std::fs::read_to_string(root.join(format!("cases/{name}.toml"))).unwrap();
        let manifest: toml::Value = toml::from_str(&manifest).unwrap();
        let case = &manifest["case"][0];
        let mut command = Command::new(hew_binary());
        command
            .arg("run")
            .arg(root.join(case["source"].as_str().unwrap()))
            .env("HEW_DETERMINISTIC", case["deterministic"].as_str().unwrap());
        let output = run_bounded_command(command, format!("deterministic run of {name}"));
        assert!(output.status.success(), "{}", describe_output(&output));
        assert_eq!(
            String::from_utf8_lossy(&output.stdout),
            case["expected"]["stdout"].as_str().unwrap(),
            "{name}"
        );
    }
}
