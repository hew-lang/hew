//! CI builds the compiler, the runtime archives and xtask with one Cargo
//! command. The compiler crates are dependencies of `hew-cli` and of its build
//! script, and Cargo compiles each once only if every use resolves to the same
//! features and profile, all the way down.

// Some of the features depend on the platform, and only the Linux jobs build
// everything at once.
#![cfg(target_os = "linux")]

use std::collections::{BTreeMap, BTreeSet};
use std::process::Command;

use serde_json::Value;

#[test]
fn each_hew_library_is_compiled_once() {
    let output = Command::new(env!("CARGO"))
        .args(["build", "--locked", "--unit-graph", "-Zunstable-options"])
        .args(["--config", ".github/ci-compiler.toml"])
        .args(["-p", "hew-runtime", "-p", "hew-native", "-p", "hew-cli"])
        .args(["-p", "xtask"])
        .current_dir(concat!(env!("CARGO_MANIFEST_DIR"), "/../.."))
        // The unit graph is the only listing that tells apart two builds of a
        // crate that differ below it. Cargo calls the format unstable.
        .env("RUSTC_BOOTSTRAP", "1")
        .output()
        .expect("run cargo build --unit-graph");
    assert!(
        output.status.success(),
        "cargo build --unit-graph: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let graph: Value = serde_json::from_slice(&output.stdout).expect("a JSON unit graph");
    let units = graph["units"].as_array().expect("a list of units");

    let mut hew = BTreeMap::<&str, Vec<usize>>::new();
    for (index, unit) in units.iter().enumerate() {
        let name = unit["target"]["name"].as_str().expect("a target name");
        if name.starts_with("hew_") && is_library(unit) {
            hew.entry(name).or_default().push(index);
        }
    }
    assert!(hew.len() > 15, "found only {:?}", hew.keys());

    let split = hew
        .iter()
        .filter(|(_, builds)| builds.len() > 1)
        .map(|(name, builds)| format!("\n  {name}:{}", differences(units, builds)))
        .collect::<Vec<_>>()
        .concat();
    assert!(
        split.is_empty(),
        "Cargo compiles these crates more than once, because packages below \
         them resolve to different features. Enable the larger set of each in \
         hew-cli's [build-dependencies]:{split}"
    );
}

fn is_library(unit: &Value) -> bool {
    unit["target"]["kind"]
        .as_array()
        .is_some_and(|kinds| kinds.iter().any(|kind| kind == "lib"))
}

/// The packages whose features are not the same below every one of `builds`.
fn differences(units: &[Value], builds: &[usize]) -> String {
    let resolved = builds
        .iter()
        .map(|&build| features_below(units, build))
        .collect::<Vec<_>>();
    let packages = resolved
        .iter()
        .flat_map(BTreeMap::keys)
        .collect::<BTreeSet<_>>();
    packages
        .into_iter()
        .filter(|package| {
            resolved
                .iter()
                .any(|r| r.get(*package) != resolved[0].get(*package))
        })
        .flat_map(|package| {
            let uses = resolved.iter().map(|below| match below.get(package) {
                Some(features) => format!("\n      {features:?}"),
                None => "\n      unused".to_owned(),
            });
            std::iter::once(format!("\n    {package}")).chain(uses)
        })
        .collect()
}

fn features_below(units: &[Value], root: usize) -> BTreeMap<&str, BTreeSet<String>> {
    let mut resolved = BTreeMap::<&str, BTreeSet<String>>::new();
    let mut pending = vec![root];
    let mut seen = BTreeSet::new();
    while let Some(index) = pending.pop() {
        if !seen.insert(index) {
            continue;
        }
        let unit = &units[index];
        if is_library(unit) {
            resolved
                .entry(unit["pkg_id"].as_str().expect("a package id"))
                .or_default()
                .insert(unit["features"].to_string());
        }
        let below = unit["dependencies"].as_array().expect("dependencies");
        pending.extend(below.iter().map(|dependency| {
            let index = dependency["index"].as_u64().expect("a unit index");
            usize::try_from(index).expect("a unit index")
        }));
    }
    resolved
}
