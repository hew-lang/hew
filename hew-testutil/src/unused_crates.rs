//! Which crates' tests a plan leaves out altogether, so that Cargo need not
//! build them. A nextest filterset only chooses among programs already built.

use std::collections::{BTreeMap, BTreeSet};
use std::process::Command;

use crate::test_plan::repo_root;

/// Crates that Cargo can leave out without giving a dependency of the others
/// different features. Such a change would miss the crates that CI has kept.
const REMOVABLE: &[&str] = &[
    "hew-lexer",
    "hew-parser",
    "hew-expand",
    "hew-types",
    "hew-hir",
    "hew-sir",
    "hew-mir",
    "hew-compile",
    "hew-analysis",
    "hew-codec",
    "hew-lsp",
    "hew-pkg",
    "hew-live",
    "hew-observe",
    "hew-wasm",
    "hew-testutil",
];

/// How many of one crate's test programs a filterset may select.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum Selects {
    None,
    Some,
    All,
}

/// The removable crates that `filterset`, which names whole test programs,
/// selects nothing from.
pub(crate) fn unused_crates(filterset: &str) -> Vec<&'static str> {
    let dependencies = dependencies();
    let selects = |package: &str| {
        let mut parser = Parser {
            rest: filterset,
            package,
            dependencies: &dependencies,
        };
        let selects = parser.union();
        assert!(parser.rest.trim().is_empty(), "unread: {}", parser.rest);
        selects
    };
    REMOVABLE
        .iter()
        .copied()
        .filter(|package| selects(package) == Selects::None)
        .collect()
}

/// Each workspace crate and the crates it depends on directly.
fn dependencies() -> BTreeMap<String, BTreeSet<String>> {
    let output = Command::new(std::env::var_os("CARGO").unwrap_or_else(|| "cargo".into()))
        .args(["metadata", "--no-deps", "--format-version=1"])
        .current_dir(repo_root())
        .output()
        .expect("run cargo metadata");
    assert!(
        output.status.success(),
        "cargo metadata: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let metadata: serde_json::Value =
        serde_json::from_slice(&output.stdout).expect("cargo metadata prints JSON");
    let name = |value: &serde_json::Value| value["name"].as_str().expect("a name").to_owned();
    let list = |value: &serde_json::Value| value.as_array().expect("a list").clone();
    list(&metadata["packages"])
        .iter()
        .map(|package| {
            let direct = list(&package["dependencies"]).iter().map(name).collect();
            (name(package), direct)
        })
        .collect()
}

/// Reads the part of nextest's filterset language that the test plan uses.
struct Parser<'a> {
    rest: &'a str,
    package: &'a str,
    dependencies: &'a BTreeMap<String, BTreeSet<String>>,
}

impl Parser<'_> {
    fn take(&mut self, symbol: char) -> bool {
        let rest = self.rest.trim_start();
        let found = rest.strip_prefix(symbol);
        self.rest = found.unwrap_or(rest);
        found.is_some()
    }

    fn union(&mut self) -> Selects {
        let mut selects = self.intersection();
        while self.take('|') {
            selects = selects.max(self.intersection());
        }
        selects
    }

    /// `&` and `-` bind equally, and tighter than `|`.
    fn intersection(&mut self) -> Selects {
        let mut selects = self.atom();
        loop {
            if self.take('&') {
                selects = selects.min(self.atom());
            } else if self.take('-') {
                selects = match self.atom() {
                    Selects::None => selects,
                    Selects::Some => selects.min(Selects::Some),
                    Selects::All => Selects::None,
                };
            } else {
                return selects;
            }
        }
    }

    fn atom(&mut self) -> Selects {
        if self.take('(') {
            let selects = self.union();
            assert!(self.take(')'), "expected `)` before {}", self.rest);
            return selects;
        }
        let (name, rest) = self.rest.split_once('(').expect("a filterset predicate");
        let (argument, rest) = rest.split_once(')').expect("a closed predicate");
        self.rest = rest;
        let all_if = |all| if all { Selects::All } else { Selects::None };
        match name {
            "all" => Selects::All,
            "none" => Selects::None,
            "package" => all_if(argument == self.package),
            "rdeps" => all_if(self.depends_on(argument)),
            "binary_id" if argument.split("::").next() != Some(self.package) => Selects::None,
            "binary_id" | "binary" | "kind" => Selects::Some,
            _ => panic!("unknown filterset predicate {name}"),
        }
    }

    fn depends_on(&self, dependency: &str) -> bool {
        let mut seen = BTreeSet::from([self.package]);
        let mut next = vec![self.package];
        while let Some(package) = next.pop() {
            if package == dependency {
                return true;
            }
            let direct = self.dependencies.get(package).into_iter().flatten();
            next.extend(direct.map(String::as_str).filter(|name| seen.insert(name)));
        }
        false
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_crate_is_unused_only_if_no_program_of_it_can_match() {
        let types_is_unused = |filterset| unused_crates(filterset).contains(&"hew-types");
        for unused in [
            "none()",
            "package(hew-hir)",
            "rdeps(hew-types) - (package(hew-lsp) | package(hew-types))",
            "package(hew-cli) & kind(lib)",
            "binary_id(hew-types-extra::suite)",
            "rdeps(hew-cli)",
        ] {
            assert!(types_is_unused(unused), "{unused}");
        }
        for used in [
            "all()",
            "rdeps(hew-types)",
            // Through hew-parser.
            "rdeps(hew-lexer)",
            "binary(suite)",
            "binary_id(hew-types::trait)",
            "rdeps(hew-types) - binary(suite)",
            "package(hew-types) - (package(hew-types) - kind(lib))",
            "package(hew-hir) | package(hew-types) & kind(lib)",
        ] {
            assert!(!types_is_unused(used), "{used}");
        }
    }
}
