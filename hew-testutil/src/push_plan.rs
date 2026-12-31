//! What to check on this machine before pushing a change, and which other
//! hew-lang repositories the change can break.

use std::collections::BTreeSet;
use std::fmt;
use std::path::Path;

/// Files whose change can alter any crate's Clippy result.
const EVERY_CRATE: &[&str] = &["Cargo.toml", "rust-toolchain.toml"];

/// Sources of the committed seeds that `make fuzz-seeds-check` compares.
const FUZZ_SEED_INPUTS: &[&str] = &[
    "hew-codec/src/",
    "hew-runtime/fuzz/",
    "hew-runtime/src/call_metadata",
    "hew-runtime/src/cluster",
    "hew-runtime/src/connection/",
    "hew-runtime/src/envelope",
    "hew-runtime/src/fuzzing",
    "hew-runtime/src/node_identity",
    "hew-runtime/src/node_protocol_generated",
    "hew-runtime/src/xnode_serial",
];

/// Repositories that consume something this one owns.
struct Consumers {
    prefixes: &'static [&'static str],
    what: &'static str,
    repositories: &'static [&'static str],
}

const CONSUMERS: &[Consumers] = &[
    Consumers {
        prefixes: &["hew-lexer/src/", "hew-parser/src/", "docs/syntax-data.json"],
        what: "syntax",
        repositories: &[
            "tree-sitter-hew",
            "vscode-hew",
            "hew-app-android",
            "hew-app-ios",
        ],
    },
    Consumers {
        prefixes: &["std/", "hew-std/src/"],
        what: "standard library",
        repositories: &["ecosystem", "examples"],
    },
    Consumers {
        prefixes: &["installers/"],
        what: "installers",
        repositories: &["hew.sh"],
    },
    Consumers {
        prefixes: &["hew-wasm/", "hew-sandbox-vm/", "hew-wasm-host/"],
        what: "browser packages",
        repositories: &[
            "playground",
            "playground-client",
            "playground-sandbox",
            "hew.run",
            "hew-studio",
            "hew.sh",
        ],
    },
    Consumers {
        prefixes: &["hew-observe-protocol/"],
        what: "Observe protocol",
        repositories: &["hew-app-observe"],
    },
    Consumers {
        prefixes: &["hew-runtime/src/connection/relay/", "hew-runtime/protocol/"],
        what: "relay and node protocol",
        repositories: &["hew-relay"],
    },
    Consumers {
        prefixes: &["hew-pkg/src/"],
        what: "package format and registry client",
        repositories: &["hew-registry", "ecosystem"],
    },
];

/// The local checks for one push.
#[derive(Debug, PartialEq, Eq)]
pub struct PushPlan {
    whole_workspace: bool,
    crates: BTreeSet<String>,
    fuzz_seeds: bool,
    /// Indices into [`CONSUMERS`].
    consumers: BTreeSet<usize>,
}

impl PushPlan {
    /// The plan for these paths, relative to the repository at `root`.
    pub fn for_paths<'a>(root: &Path, paths: impl IntoIterator<Item = &'a str>) -> Self {
        let mut plan = Self {
            whole_workspace: false,
            crates: BTreeSet::new(),
            fuzz_seeds: false,
            consumers: BTreeSet::new(),
        };
        for path in paths {
            plan.whole_workspace |= EVERY_CRATE.contains(&path);
            plan.crates.extend(changed_crate(root, path));
            plan.fuzz_seeds |= FUZZ_SEED_INPUTS.iter().any(|input| path.starts_with(input));
            plan.consumers.extend(
                CONSUMERS
                    .iter()
                    .enumerate()
                    .filter(|(_, entry)| entry.prefixes.iter().any(|p| path.starts_with(p)))
                    .map(|(index, _)| index),
            );
        }
        plan
    }

    /// Cargo's package selection, `None` when no crate changed.
    #[must_use]
    pub fn clippy(&self) -> Option<String> {
        if self.whole_workspace {
            return Some("--workspace".to_owned());
        }
        let selected: Vec<_> = self
            .crates
            .iter()
            .map(|name| format!("-p {name}"))
            .collect();
        (!selected.is_empty()).then(|| selected.join(" "))
    }
}

/// The workspace crate whose Rust code `path` belongs to. Fuzz crates are
/// workspaces of their own.
fn changed_crate(root: &Path, path: &str) -> Option<String> {
    let (package, rest) = path.split_once('/')?;
    let linted = Path::new(rest).extension().is_some_and(|ext| ext == "rs") || rest == "Cargo.toml";
    let member = !rest.starts_with("fuzz/") && root.join(package).join("Cargo.toml").is_file();
    (linted && member).then(|| package.to_owned())
}

/// `KEY=VALUE` lines for `scripts/pre-push-ci-preflight.sh`, with one
/// `consumers` line for each kind of consumer.
impl fmt::Display for PushPlan {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(f, "clippy={}", self.clippy().unwrap_or_default())?;
        writeln!(f, "fuzz_seeds={}", self.fuzz_seeds)?;
        for &index in &self.consumers {
            let entry = &CONSUMERS[index];
            writeln!(
                f,
                "consumers={}: {}",
                entry.what,
                entry.repositories.join(", ")
            )?;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn root() -> &'static Path {
        Path::new(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .expect("workspace root")
    }

    fn plan(paths: &[&str]) -> PushPlan {
        PushPlan::for_paths(root(), paths.iter().copied())
    }

    #[test]
    fn clippy_covers_the_workspace_crates_whose_code_changed() {
        let changed = plan(&[
            "hew-types/src/lib.rs",
            "hew-cli/tests/suite/await_e2e.rs",
            "hew-cli/tests/fixtures/a.hew",
            "hew-runtime/fuzz/tests/seeds.rs",
            "docs/diagrams.md",
        ]);
        assert_eq!(changed.clippy().unwrap(), "-p hew-cli -p hew-types");
        assert_eq!(plan(&["docs/diagrams.md"]).clippy(), None);
        assert_eq!(plan(&["removed-crate/src/lib.rs"]).clippy(), None);
        assert_eq!(
            plan(&["rust-toolchain.toml"]).clippy().unwrap(),
            "--workspace"
        );
    }

    #[test]
    fn a_wire_change_checks_the_seeds() {
        assert!(plan(&["hew-runtime/src/envelope.rs"]).fuzz_seeds);
        assert!(!plan(&["hew-runtime/src/scheduler.rs"]).fuzz_seeds);
    }

    #[test]
    fn a_change_names_the_repositories_that_consume_it() {
        assert!(plan(&["installers/install.sh"])
            .to_string()
            .contains("consumers=installers: hew.sh\n"));
        assert!(!plan(&["hew-mir/src/lib.rs"])
            .to_string()
            .contains("consumers"));
    }

    #[test]
    fn every_input_names_an_existing_path() {
        let consumed = CONSUMERS.iter().flat_map(|entry| entry.prefixes);
        for input in EVERY_CRATE.iter().chain(FUZZ_SEED_INPUTS).chain(consumed) {
            let path = root().join(input);
            assert!(
                path.exists()
                    || path.with_extension("rs").is_file()
                    || path.with_extension("hew").is_file(),
                "{input} matches nothing"
            );
        }
    }
}
