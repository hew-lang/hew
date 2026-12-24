//! A seeded schedule can run the clock ahead of ready work, up to its `lag`.

mod support;

use std::process::Command;

use support::{describe_output, hew_binary, require_codegen, run_bounded_command, tempdir};

/// `main` asks `Worker` under a 10 ms deadline. The request is withdrawn when
/// the deadline passes before it dispatches, and answered otherwise.
const PROGRAM: &str = r#"
actor Worker {
    receive fn answer() -> i64 {
        println("dispatched");
        7
    }
}

fn main() {
    let worker = spawn Worker;
    scope within 10ms {
        println(worker.answer().expect("reply"));
    } handle failure {
        println(f"{failure}");
    };
}
"#;

const ANSWERED: &str = "dispatched\n7\n";
const WITHDRAWN: &str = "Deadline\n";

#[test]
fn a_seed_replays_a_deadline_that_passed_before_its_request_dispatched() {
    require_codegen();
    let directory = tempdir();
    let input = directory.path().join("lag.hew");
    std::fs::write(&input, PROGRAM).unwrap();
    for opt in ["0", "2"] {
        let binary = hew_testutil::compiled_binary_path(directory.path(), &format!("lag-{opt}"));
        let mut build = Command::new(hew_binary());
        build
            .arg("build")
            .arg(&input)
            .args(["--opt-level", opt, "-o"])
            .arg(&binary);
        let output = run_bounded_command(build, format!("build O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));

        let run = |seed: u64, lag_ms: u64| {
            let mut run = Command::new(&binary);
            run.env(
                "HEW_DETERMINISTIC",
                format!("schedule=random,seed={seed},lag={lag_ms}"),
            );
            let output = run_bounded_command(run, format!("run O{opt} seed {seed} lag {lag_ms}"));
            assert!(output.status.success(), "{}", describe_output(&output));
            String::from_utf8(output.stdout).unwrap()
        };
        let outcomes = |lag_ms| (1..=64).map(|seed| run(seed, lag_ms)).collect::<Vec<_>>();

        // The clock stands still, or cannot reach the deadline.
        for lag_ms in [0, 9] {
            assert!(outcomes(lag_ms).iter().all(|output| output == ANSWERED));
        }
        let lagging = outcomes(10);
        assert!(lagging.iter().any(|output| output == WITHDRAWN));
        assert!(lagging.iter().any(|output| output == ANSWERED));
        assert_eq!(lagging, outcomes(10), "a seed names one run");
    }
}
