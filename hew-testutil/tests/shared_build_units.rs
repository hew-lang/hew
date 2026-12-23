//! The compiler crates are dependencies of `hew-cli` and of its build script.
//! Cargo compiles them once only if both uses resolve to the same features,
//! all the way down.

// `cargo tree` resolves a build script's packages for the host, so the
// feature list was only checked where the test can run: Linux and macOS.
#![cfg(unix)]

use std::collections::{BTreeMap, BTreeSet};
use std::process::Command;

/// A package name and version, and the features one use of it resolved to.
type Resolution = (String, String);

/// Every package below the shipped crates: its resolutions and its
/// dependencies, through both normal and build edges.
fn graph() -> (
    BTreeMap<String, BTreeSet<String>>,
    BTreeMap<String, BTreeSet<String>>,
) {
    let output = Command::new(env!("CARGO"))
        .args([
            "tree",
            "--color=never",
            "--locked",
            "--edges",
            "normal,build",
        ])
        .args(["--prefix", "depth", "--format", " {p}|{f}"])
        .args(["-p", "hew-runtime", "-p", "hew-lib", "-p", "hew-cli"])
        .current_dir(concat!(env!("CARGO_MANIFEST_DIR"), "/.."))
        .output()
        .expect("run cargo tree");
    assert!(
        output.status.success(),
        "cargo tree: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let mut features = BTreeMap::<String, BTreeSet<String>>::new();
    let mut dependencies = BTreeMap::<String, BTreeSet<String>>::new();
    let mut ancestors: Vec<String> = Vec::new();
    for line in String::from_utf8(output.stdout)
        .expect("UTF-8 package names")
        .lines()
    {
        // `DEPTH NAME VERSION (SOURCE)|FEATURES (*)`
        let Some((depth, (package, enabled))) = resolution(line) else {
            continue;
        };
        ancestors.truncate(depth);
        if let Some(parent) = ancestors.last() {
            dependencies
                .entry(parent.clone())
                .or_default()
                .insert(package.clone());
        }
        ancestors.push(package.clone());
        features.entry(package).or_default().insert(enabled);
    }
    (features, dependencies)
}

fn resolution(line: &str) -> Option<(usize, Resolution)> {
    let (depth, rest) = line.split_once(' ')?;
    let (package, features) = rest.split_once('|')?;
    let mut words = package.split_whitespace();
    let package = format!("{} {}", words.next()?, words.next()?);
    let features = features.trim_end_matches("(*)").trim().to_owned();
    Some((depth.parse().ok()?, (package, features)))
}

#[test]
fn the_build_script_shares_the_compiler_crates_with_the_cli() {
    let (features, dependencies) = graph();
    let compiler = features
        .keys()
        .find(|package| package.starts_with("hew-compile "))
        .expect("hew-cli depends on hew-compile");
    let mut pending = vec![compiler.clone()];
    let mut seen = BTreeSet::new();
    let mut split = Vec::new();
    while let Some(package) = pending.pop() {
        if !seen.insert(package.clone()) {
            continue;
        }
        if features[&package].len() > 1 {
            split.push(format!("{package}: {:?}", features[&package]));
        }
        pending.extend(dependencies.get(&package).into_iter().flatten().cloned());
    }
    assert!(seen.len() > 20, "found only {seen:?}");
    assert!(
        split.is_empty(),
        "hew-cli's build script compiles its own copy of the compiler. Enable \
         the larger feature set of each package in hew-cli's \
         [build-dependencies]:\n{}",
        split.join("\n")
    );
}
