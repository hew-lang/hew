//! Runs a host's concurrent models.

use std::process::Command;

/// A named model. Scenarios of one model share its name.
pub(crate) type Model<'a> = (&'static str, Box<dyn FnOnce() + 'a>);

pub(crate) fn model<'a>(name: &'static str, check: impl FnOnce() + 'a) -> Model<'a> {
    (name, Box::new(check))
}

/// Run the model `selection` names. Without one, run every model in a process
/// of its own, so one that panics or aborts is named and the next still runs.
pub(crate) fn run(host: &str, selection: Option<&str>, models: Vec<Model<'_>>) {
    if let Some(selected) = selection {
        let mut known = false;
        for (name, check) in models {
            if name == selected {
                check();
                known = true;
            }
        }
        if !known {
            eprintln!("Unknown {host} model {selected}");
            std::process::exit(2);
        }
        println!("Verified {host} {selected}");
        return;
    }
    let mut names: Vec<_> = models.iter().map(|(name, _)| *name).collect();
    names.dedup();
    let host_binary = std::env::current_exe().expect("a running binary");
    let mut failed = 0;
    for name in &names {
        let status = Command::new(&host_binary).arg(name).status();
        if !status.expect("this binary starts again").success() {
            println!("FAILED {host} {name}");
            failed += 1;
        }
    }
    if failed > 0 {
        eprintln!("{failed} of {} {host} models failed", names.len());
        std::process::exit(1);
    }
}
