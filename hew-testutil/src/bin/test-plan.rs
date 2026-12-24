//! Print the test plan for a change: `test-plan full`, or `test-plan paths`
//! with the changed files on standard input, one per line.

use std::io::Read;
use std::process::ExitCode;

use hew_testutil::test_plan::Plan;

fn main() -> ExitCode {
    let plan = match std::env::args().nth(1).as_deref() {
        Some("full") => Plan::full(),
        Some("paths") => {
            let mut paths = String::new();
            if let Err(error) = std::io::stdin().read_to_string(&mut paths) {
                eprintln!("test-plan: read changed paths: {error}");
                return ExitCode::FAILURE;
            }
            Plan::for_paths(paths.lines().filter(|path| !path.is_empty()))
        }
        _ => {
            eprintln!("usage: test-plan full | test-plan paths < CHANGED_FILES");
            return ExitCode::from(2);
        }
    };
    for path in plan.unknown() {
        eprintln!("test-plan: no rule for {path}; running everything");
    }
    print!("{plan}");
    ExitCode::SUCCESS
}
