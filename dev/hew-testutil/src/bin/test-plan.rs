//! Print the plan for a change: `test-plan full`, or `test-plan paths` or
//! `test-plan push` with the changed files on standard input, one per line.

use std::io::Read;
use std::path::Path;
use std::process::ExitCode;

use hew_testutil::push_plan::PushPlan;
use hew_testutil::test_plan::Plan;

fn main() -> ExitCode {
    let mode = std::env::args().nth(1).unwrap_or_default();
    if mode == "full" {
        print!("{}", Plan::full());
        return ExitCode::SUCCESS;
    }
    if !matches!(mode.as_str(), "paths" | "push") {
        eprintln!("usage: test-plan full | test-plan paths|push < CHANGED_FILES");
        return ExitCode::from(2);
    }
    let mut changed = String::new();
    if let Err(error) = std::io::stdin().read_to_string(&mut changed) {
        eprintln!("test-plan: read changed paths: {error}");
        return ExitCode::FAILURE;
    }
    let paths = changed.lines().filter(|path| !path.is_empty());
    if mode == "push" {
        print!("{}", PushPlan::for_paths(Path::new("."), paths));
        return ExitCode::SUCCESS;
    }
    let plan = Plan::for_paths(paths);
    for path in plan.unknown() {
        eprintln!("test-plan: no rule for {path}; running everything");
    }
    print!("{plan}");
    ExitCode::SUCCESS
}
