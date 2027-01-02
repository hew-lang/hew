//! Moves the workspace's crates into the directories listed in [`MOVES`], and
//! corrects every reference to them.
//!
//! `layout apply` needs a clean checkout of any revision and changes only the
//! working tree and the index. A reference it can't resolve is printed, never
//! guessed. An entry in [`EDITS`] whose text is gone is an error, so a changed
//! source is noticed when the move is repeated.

use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write as _;
use std::fs;
use std::path::Path;
use std::process::Command;

use crate::Result;

/// The old and the new directory of each crate.
const MOVES: &[(&str, &str)] = &[
    ("hew-lexer", "compiler/hew-lexer"),
    ("hew-parser", "compiler/hew-parser"),
    ("hew-expand", "compiler/hew-expand"),
    ("hew-types", "compiler/hew-types"),
    ("hew-hir", "compiler/hew-hir"),
    ("hew-sir", "compiler/hew-sir"),
    ("hew-mir", "compiler/hew-mir"),
    ("hew-codegen-rs", "compiler/hew-codegen"),
    ("hew-codegen-wasm", "compiler/hew-codegen-wasm"),
    ("hew-wasm-ir", "compiler/hew-wasm-ir"),
    ("hew-compile", "compiler/hew-compile"),
    ("hew-runtime", "runtime/hew-runtime"),
    ("hew-std", "runtime/hew-std"),
    ("hew-lib", "runtime/hew-native"),
    ("hew-native", "runtime/hew-native"),
    ("hew-cabi", "runtime/hew-cabi"),
    ("hew-debug-abi", "runtime/hew-debug-abi"),
    ("hew-codec", "runtime/hew-codec"),
    ("hew-observe-protocol", "runtime/hew-observe-protocol"),
    ("hew-supervision", "runtime/hew-supervision"),
    ("hew-auth", "runtime/hew-auth"),
    ("hew-calendar", "runtime/hew-calendar"),
    ("hew-signature", "runtime/hew-signature"),
    ("hew-cli", "tools/hew-cli"),
    ("hew-lsp", "tools/hew-lsp"),
    ("hew-analysis", "tools/hew-analysis"),
    ("hew-pkg", "tools/hew-pkg"),
    ("hew-observe", "tools/hew-observe"),
    ("hew-symbolize", "tools/hew-symbolize"),
    ("hew-test-runner", "tools/hew-test-runner"),
    ("hew-wasm", "web/hew-wasm"),
    ("hew-wasm-host", "web/hew-wasm-host"),
    ("hew-browser-compiler", "web/hew-browser-compiler"),
    ("xtask", "dev/xtask"),
    ("hew-testutil", "dev/hew-testutil"),
    ("hew-capability-gen", "dev/hew-capability-gen"),
    ("hew-parity-gen", "dev/hew-parity-gen"),
    ("hew-live", "extras/hew-live"),
];

/// The old and the new name of each renamed package.
const PACKAGES: &[(&str, &str)] = &[
    ("hew-codegen-rs", "hew-codegen"),
    ("hew_codegen_rs", "hew_codegen"),
    ("hew-lib", "hew-native"),
];

/// Changes that follow no rule: a file by its old path, a text in it, and the
/// text that replaces every occurrence.
const EDITS: &[(&str, &str, &str)] = &[
    (".github/workflows/advisories.yml", "for dir in hew-wasm-host", "for dir in web/hew-wasm-host"),
    ("xtask/src/main.rs", "mod layout;\n", ""),
    (
        "xtask/src/main.rs",
        "        Some(\"layout\") => layout::run(&workspace_root()?, &args[1..]),\n",
        "",
    ),
    (
        "xtask/src/main.rs",
        "        \"  layout apply      move the crates into their directories and correct what refers to them\",\n",
        "",
    ),
    ("scripts/check-architecture-contracts.py", "        manifest = root / crate / \"Cargo.toml\"\n", "        manifest = crate_directory(root, crate) / \"Cargo.toml\"\n"),
    ("scripts/check-architecture-contracts.py", "def check_crate_dag(", "def crate_directory(root: Path, crate: str) -> Path:\n    return next(root.glob(f\"*/{crate}\"), root / crate)\n\n\ndef check_crate_dag("),
    ("scripts/check-architecture-contracts.py", "        for path in sorted((root / crate / \"src\").rglob(\"*.rs\")):", "        source = crate_directory(root, crate) / \"src\"\n        for path in sorted(source.rglob(\"*.rs\")):"),
    ("scripts/check-architecture-contracts.py", "        src = root / crate / \"src\"", "        src = crate_directory(root, crate) / \"src\""),
    ("scripts/check-architecture-contracts.py", "(?:hew-[a-z-]+|docs|scripts|rules|tools|tests|std|examples|xtask|proofs)", "(?:compiler|runtime|tools|web|dev|extras|docs|scripts|rules|tests|std|examples|proofs)"),
    ("scripts/tests/test_architecture_contracts.py", "            write(root, f\"{crate}/Cargo.toml\", f'[package]", "            directory = mod.crate_directory(ROOT, crate).relative_to(ROOT)\n            write(root, f\"{directory}/Cargo.toml\", f'[package]"),
    ("scripts/generate-cabi-surface.py", "(\"hew-runtime\", \"hew-std\")", "(\"runtime/hew-runtime\", \"runtime/hew-std\")"),
    ("scripts/lib/codegen_cabi.py", "(\"hew-runtime\", \"hew-cabi\", \"hew-std\")", "(\"runtime/hew-runtime\", \"runtime/hew-cabi\", \"runtime/hew-std\")"),
    ("scripts/verify-extern-string-abi.py", "RUST_CRATES = (\"hew-std\", \"hew-runtime\", \"hew-cabi\", \"hew-lib\")", "RUST_CRATES = (\n    \"runtime/hew-std\",\n    \"runtime/hew-runtime\",\n    \"runtime/hew-cabi\",\n    \"runtime/hew-native\",\n)"),
    ("scripts/build-npm-packages.mjs", "join(REPO_ROOT, crate, file)", "join(REPO_ROOT, \"web\", crate, file)"),
    ("hew-testutil/src/test_plan.rs", "    rule(\"hew-native/\", BACKEND, Tests::Filter(\"rdeps(hew-cli)\")),\n", ""),
    ("hew-cli/src/link.rs", "\"../../hew-runtime/target/release\"", "\"../../runtime/hew-runtime/target/release\""),
    ("hew-types/src/module_registry.rs", "manifest_dir.parent().unwrap_or(manifest_dir)", "manifest_dir.ancestors().nth(2).unwrap_or(manifest_dir)"),
    ("scripts/tests/test_build_version.py", "first / \"hew-compile\"", "first / \"compiler/hew-compile\""),
    ("scripts/tests/test_build_version.py", "first / \"hew-cli\"", "first / \"tools/hew-cli\""),
    ("scripts/tests/test_build_version.py", "members = [\"hew-compile\", \"hew-cli\"]", "members = [\"compiler/hew-compile\", \"tools/hew-cli\"]"),
    ("scripts/tests/test_build_version.py", "path = \"../hew-compile\"", "path = \"../../compiler/hew-compile\""),
    ("scripts/tests/test_build_version.py", "../../hew-compile/marker", "../../../compiler/hew-compile/marker"),
    ("scripts/tests/test_build_version.py", "\"hew-compile/marker\"", "\"compiler/hew-compile/marker\""),
    ("scripts/fuzz/build-programs.sh", "local crate=\"$1\" dir=\"$out/$1\" name names\n", "local crate dir=\"$out/$1\" name names\n    crate=\"$(dirname \"$(ls \"$root\"/*/\"$1\"/Cargo.toml)\")\"\n"),
    ("scripts/fuzz/build-programs.sh", "--fuzz-dir \"$root/$crate/fuzz\"", "--fuzz-dir \"$crate/fuzz\""),
    ("AGENTS.md", "The compiler pipeline, in order:\n", "Crates live in `compiler/`, `runtime/`, `tools/`, `web/` (what runs in a\nbrowser), `dev/` (what only this repository uses) and `extras/`, each in a\ndirectory with its package's name. The compiler pipeline, in order:\n"),
    (
        "AGENTS.md",
        "| `hew-codegen-rs`          |",
        "| `hew-codegen`             |",
    ),
    (
        "scripts/tests/test_build_version.py",
        "(base / \"hew-wasm-host\").mkdir()",
        "(base / \"web/hew-wasm-host\").mkdir(parents=True)",
    ),
    (
        "scripts/tests/test_stdlib_user_build_clean.py",
        "        xtask = ws / \"xtask\"\n",
        "        xtask = stub.with_name(\"xtask\")\n",
    ),
    ("hew-testutil/src/test_plan.rs", "/// The crate whose dependents a path selects.\nfn owner(path: &str) -> &str {\n    match path.split_once('/') {", "/// The directories that hold the crates.\nconst GROUPS: &[&str] = &[\"compiler\", \"runtime\", \"tools\", \"web\", \"dev\", \"extras\"];\n\n/// `path` from the directory that holds its crate.\nfn in_group(path: &str) -> &str {\n    path.split_once('/')\n        .filter(|(group, _)| GROUPS.contains(group))\n        .map_or(path, |(_, rest)| rest)\n}\n\n/// The crate whose dependents a path selects.\nfn owner(path: &str) -> &str {\n    match in_group(path).split_once('/') {"),
    ("hew-testutil/src/test_plan.rs", "if let Some((package, file)) = path\n", "if let Some((package, file)) = in_group(path)\n"),
    ("hew-testutil/src/test_plan.rs", "= integration_test(path)", "= integration_test(in_group(path))"),
    ("hew-testutil/src/test_plan.rs", "path.split_once(\"/tests/\")", "in_group(path).split_once(\"/tests/\")"),
    ("hew-testutil/src/test_plan.rs", "path.split_once(\"/src/\")", "in_group(path).split_once(\"/src/\")"),
    ("hew-testutil/src/test_plan.rs", "path.starts_with(\"hew-runtime\")", "path.starts_with(\"runtime/hew-runtime\")"),
    ("hew-testutil/src/test_plan.rs", "                    std::fs::read_dir(repo_root())\n                        .expect(\"workspace root\")\n", "                    GROUPS\n                        .iter()\n                        .flat_map(|group| std::fs::read_dir(repo_root().join(group)).expect(group))\n"),
    ("hew-testutil/src/push_plan.rs", "    let (package, rest) = path.split_once('/')?;\n", "    let (group, rest) = path.split_once('/')?;\n    let (package, rest) = rest.split_once('/')?;\n"),
    ("hew-testutil/src/push_plan.rs", "root.join(package).join(\"Cargo.toml\")", "root.join(group).join(package).join(\"Cargo.toml\")"),
    ("xtask/src/changes.rs", "docs/linking.md", "docs-linking.md"),
    ("scripts/build-npm-packages.mjs", "    \"scripts/build-wasm.py\",\n    crate,\n", "    \"scripts/build-wasm.py\",\n    `web/${crate}`,\n"),
    ("hew-types/tests/trait/iterator_trait_surface.rs", "    path.pop();\n    path.push(\"std/builtins.hew\");", "    path.pop();\n    path.pop();\n    path.push(\"std/builtins.hew\");"),
    ("hew-types/src/def_table.rs", "std.join(\"../std/option.hew\")", "std.join(\"net/../option.hew\")"),
];

/// Texts that look like a path to a crate and are something else.
const NOT_PATHS: &[&str] = &[
    "hew-lang/hew-wasm",
    "hew-live/component",
    "hew-runtime/std-locks",
    "hew-runtime/stall-dump",
    "hew-types/verify-machines",
    "hew-hir/hew-sir/hew-mir",
    "build/hew-types/0123abcd/out",
    "out/hew-native/fuzz_stdlib_text",
];

/// Records of earlier releases, in which only the targets of links change.
const RECORDS: &[&str] = &["CHANGELOG.md", "BREAKING.md", "docs/releases/"];

/// Other projects' text.
const LEFT_ALONE: &[&str] = &["THIRD-PARTY-LICENSES", "vendor/", SELF];

/// This file, which goes with the move.
const SELF: &str = "xtask/src/layout.rs";

pub(crate) fn run(root: &Path, args: &[String]) -> Result<()> {
    match args {
        [mode] if mode == "apply" => apply(root),
        _ => Err("layout requires apply".into()),
    }
}

fn apply(root: &Path) -> Result<()> {
    if !git(root, &["status", "--porcelain", "--untracked-files=no"])?.is_empty() {
        return Err("layout apply needs a checkout without changes".into());
    }
    let tree = Tree::new(
        git(root, &["ls-files", "-z"])?
            .split('\0')
            .filter(|path| !path.is_empty())
            .map(str::to_owned),
    );
    let mut report = String::new();
    let mut rewritten = BTreeMap::new();
    for path in &tree.files {
        if LEFT_ALONE.iter().any(|left| path.starts_with(left)) || path.ends_with("Cargo.lock") {
            continue;
        }
        let Ok(text) = fs::read_to_string(root.join(path)) else {
            continue;
        };
        let mut new = text.clone();
        for (_, from, to) in EDITS.iter().filter(|(file, ..)| file == path) {
            if !new.contains(from) {
                return Err(format!("{path} no longer contains {from:?}"));
            }
            new = new.replace(from, to);
        }
        let new = tree.rewrite(path, &new, &mut report);
        if new != text {
            rewritten.insert(path.as_str(), new);
        }
    }
    for (old, new) in MOVES {
        let directory = root.join(new);
        fs::create_dir_all(&directory)
            .map_err(|error| format!("{}: {error}", directory.display()))?;
        for entry in tree.entries(old) {
            git(
                root,
                &["mv", &format!("{old}/{entry}"), &format!("{new}/{entry}")],
            )?;
        }
    }
    for (path, text) in &rewritten {
        let path = root.join(moved(path));
        fs::write(&path, text).map_err(|error| format!("{}: {error}", path.display()))?;
    }
    git(root, &["rm", "-qf", &moved(SELF)])?;
    for manifest in tree
        .files
        .iter()
        .filter(|path| path.ends_with("Cargo.lock"))
    {
        let lock = root.join(moved(manifest));
        let lock =
            fs::read_to_string(&lock).map_err(|error| format!("{}: {error}", lock.display()))?;
        if rename_packages(&lock) == lock {
            continue;
        }
        let manifest = moved(&manifest.replace("Cargo.lock", "Cargo.toml"));
        let arguments = ["update", "--workspace", "--offline", "--manifest-path"];
        cargo(root, &[&arguments[..], &[&manifest]].concat())?;
    }
    cargo(root, &["fmt", "--all"])?;
    println!("rewrote {} files", rewritten.len());
    println!("next: make licenses, whose order follows the directories");
    print!("{report}");
    Ok(())
}

fn git(root: &Path, args: &[&str]) -> Result<String> {
    output("git", root, args)
}

fn cargo(root: &Path, args: &[&str]) -> Result<String> {
    output("cargo", root, args)
}

fn output(program: &str, root: &Path, args: &[&str]) -> Result<String> {
    let output = Command::new(program)
        .current_dir(root)
        .args(args)
        .output()
        .map_err(|error| format!("{program}: {error}"))?;
    if !output.status.success() {
        return Err(format!(
            "{program} {}: {}",
            args.join(" "),
            String::from_utf8_lossy(&output.stderr)
        ));
    }
    String::from_utf8(output.stdout).map_err(|error| format!("{program}: {error}"))
}

/// Where `path` is after the move.
fn moved(path: &str) -> String {
    let (first, rest) = path
        .split_once('/')
        .map_or((path, ""), |(first, _)| (first, &path[first.len()..]));
    MOVES
        .iter()
        .find(|(old, _)| *old == first)
        .map_or_else(|| path.to_owned(), |(_, new)| format!("{new}{rest}"))
}

fn is_moved(segment: &str) -> bool {
    MOVES.iter().any(|(old, _)| *old == segment)
}

fn in_path(c: char) -> bool {
    c.is_ascii_alphanumeric() || matches!(c, '_' | '.' | '*' | '-' | '/')
}

struct Tree {
    files: BTreeSet<String>,
}

impl Tree {
    fn new(files: impl IntoIterator<Item = String>) -> Self {
        Self {
            files: files.into_iter().collect(),
        }
    }

    fn under(&self, directory: &str) -> impl Iterator<Item = &String> {
        let prefix = format!("{directory}/");
        self.files
            .range(prefix.clone()..)
            .take_while(move |path| path.starts_with(&prefix))
    }

    /// The names directly inside `directory`.
    fn entries(&self, directory: &str) -> BTreeSet<&str> {
        self.under(directory)
            .filter_map(|path| path[directory.len() + 1..].split('/').next())
            .collect()
    }

    /// Whether `path`, which may end inside a name or hold a `*`, names
    /// something in the tree.
    fn names(&self, path: &str) -> bool {
        let fixed = path.split('*').next().unwrap_or(path);
        fixed.is_empty()
            || self
                .files
                .range(fixed.to_owned()..)
                .next()
                .is_some_and(|found| found.starts_with(fixed))
    }

    /// Whether `path` names something that a build or a test would put beside
    /// what is in the tree.
    fn names_new(&self, path: &str) -> bool {
        let segments = path.splitn(3, '/').collect::<Vec<_>>();
        match segments[..] {
            [_, "node_modules" | "index.js" | ".test-artifacts", ..] => true,
            [package, directory, _] if is_moved(package) => {
                self.names(&format!("{package}/{directory}/"))
            }
            _ => false,
        }
    }

    /// Directories that a relative path in `file` may start from, likeliest
    /// first. Rust resolves paths it includes from the file, and the rest of
    /// its paths are joined to the directory of the manifest.
    fn bases(&self, file: &str, before: &str) -> Vec<String> {
        let mut bases = Vec::new();
        let mut directory = file;
        while let Some((parent, _)) = directory.rsplit_once('/') {
            bases.push(parent.to_owned());
            directory = parent;
        }
        if bases.is_empty() {
            bases.push(String::new());
        }
        let included = before.trim_end().ends_with("include!(\"")
            || before.ends_with("include_str!(\"")
            || before.ends_with("include_bytes!(\"")
            || before.ends_with("#[path = \"");
        if included {
            bases.truncate(1);
        } else if Path::new(file)
            .extension()
            .is_some_and(|extension| extension == "rs")
        {
            if let Some(package) = bases
                .iter()
                .position(|base| self.files.contains(&format!("{base}/Cargo.toml")))
            {
                let package = bases.remove(package);
                bases.insert(0, package);
            }
        }
        bases
    }

    fn rewrite(&self, file: &str, text: &str, report: &mut String) -> String {
        let record = RECORDS.iter().any(|record| file.starts_with(record));
        let mut out = String::with_capacity(text.len());
        let mut rest = text;
        while let Some(start) = rest.find(in_path) {
            out.push_str(&rest[..start]);
            rest = &rest[start..];
            let end = rest.find(|c| !in_path(c)).unwrap_or(rest.len());
            let token = &rest[..end];
            let before = &text[..text.len() - rest.len()];
            let found = if record && !before.ends_with("](") {
                Found::Same
            } else {
                self.token(file, before, token, &rest[end..])
            };
            match found {
                Found::Same => out.push_str(token),
                Found::New(new) => out.push_str(&new),
                Found::Unclear => {
                    let line = before.matches('\n').count() + 1;
                    let _ = writeln!(report, "unclear: {file}:{line}: {token}");
                    out.push_str(token);
                }
            }
            rest = &rest[end..];
        }
        out.push_str(rest);
        if record {
            return out;
        }
        rename_packages(&if is_moved(file.split('/').next().unwrap_or(file)) {
            parent_of_manifest(&out)
        } else {
            out
        })
    }

    fn token(&self, file: &str, before: &str, token: &str, after: &str) -> Found {
        let lead = usize::from(token.starts_with('/'));
        let trail = token.len() - token.trim_end_matches('.').len();
        let trail = if token.ends_with("..") { 0 } else { trail };
        if lead + trail >= token.len() {
            return Found::Same;
        }
        let body = &token[lead..token.len() - trail];
        let wrap =
            |new: &str| Found::New([&token[..lead], new, &token[token.len() - trail..]].concat());
        let segments = body.split('/').collect::<Vec<_>>();

        let renamed = segments.windows(2).any(|pair| {
            MOVES
                .iter()
                .any(|(_, new)| new.split_once('/') == Some((pair[0], pair[1])))
        });
        // Relative to the built program, which does not move.
        let from_program = before.ends_with("bin.join(\"");
        if renamed || from_program {
            return Found::Same;
        }
        if segments[0] == ".." {
            return self.relative(file, before, body).map_or_else(
                || {
                    if segments.iter().any(|segment| is_moved(segment)) {
                        Found::Unclear
                    } else {
                        Found::Same
                    }
                },
                |new| {
                    if new == body {
                        Found::Same
                    } else {
                        wrap(&new)
                    }
                },
            );
        }
        if segments.ends_with(&["debug", "xtask"])
            || segments.ends_with(&["bin", "xtask"])
            || NOT_PATHS.contains(&body)
        {
            return Found::Same;
        }
        if segments[0] == "hew-*" && (segments.len() > 1 || before.ends_with("glob(\"")) {
            return wrap(&format!("*/{body}"));
        }
        let Some(at) = segments.iter().position(|segment| is_moved(segment)) else {
            return Found::Same;
        };
        let path = segments[at..].join("/");
        if segments.len() == 1 && lead == 0 {
            let quoted = [
                "/ \"",
                "join(\"",
                "path = \"",
                "glob(\"",
                "_ROOT, \"",
                "directory: \"",
                "\"directory\": \"",
                "build-wasm.py ",
                "members = [\"",
                "--prefix ",
                "\ncd ",
            ]
            .iter()
            .any(|context| before.ends_with(context))
                || (file == "Cargo.toml" && before.ends_with("  \"") && after.starts_with("\","));
            return if quoted {
                wrap(&moved(&path))
            } else {
                Found::Same
            };
        }
        if segments.len() == at + 1 {
            // A name at the end of a path is as likely a program or a package.
            return match &segments[..at] {
                [] => wrap(&moved(&path)),
                ["."] => wrap(&format!("./{}", moved(&path))),
                _ => Found::Unclear,
            };
        }
        if !self.names(&path) && !self.names_new(&path) {
            return Found::Unclear;
        }
        let mut new = segments[..at].join("/");
        if at > 0 {
            new.push('/');
        }
        new.push_str(&moved(&path));
        wrap(&new)
    }

    /// The path that reaches what `body` names in `file` after the move.
    fn relative(&self, file: &str, before: &str, body: &str) -> Option<String> {
        let only_up = body
            .split('/')
            .all(|segment| segment == ".." || segment.is_empty());
        if only_up
            && !before.rsplit('\n').take(4).any(|line| {
                line.contains("CARGO_MANIFEST_DIR")
                    || line.contains("dirname")
                    || line.contains("__file__")
                    || line.contains("import.meta")
            })
        {
            return None;
        }
        for base in self.bases(file, before) {
            let Some(target) = resolve(&base, body) else {
                continue;
            };
            if !(only_up || self.names(&target) || self.names_new(&target)) {
                continue;
            }
            let mut new = relative_path(&moved(&base), &moved(&target));
            if body.ends_with('/') && !new.ends_with('/') {
                new.push('/');
            }
            return Some(new);
        }
        None
    }
}

enum Found {
    Same,
    New(String),
    /// The token names a moved directory, but perhaps not as a path to it.
    Unclear,
}

/// `path` from `base`, or nothing where it leaves the repository.
fn resolve(base: &str, path: &str) -> Option<String> {
    let mut at = base
        .split('/')
        .filter(|segment| !segment.is_empty())
        .collect::<Vec<_>>();
    for segment in path.split('/') {
        match segment {
            ".." => {
                at.pop()?;
            }
            "." | "" => {}
            _ => at.push(segment),
        }
    }
    Some(at.join("/"))
}

fn relative_path(from: &str, to: &str) -> String {
    let parts = |path: &str| {
        path.split('/')
            .filter(|segment| !segment.is_empty())
            .map(str::to_owned)
            .collect::<Vec<_>>()
    };
    let (from, to) = (parts(from), parts(to));
    let shared = from.iter().zip(&to).take_while(|(a, b)| a == b).count();
    let mut path = vec!["..".to_owned(); from.len() - shared];
    path.extend_from_slice(&to[shared..]);
    path.join("/")
}

/// Every crate that moves is one directory further from the repository's root.
fn parent_of_manifest(text: &str) -> String {
    const MANIFEST: &str = "\"CARGO_MANIFEST_DIR\"";
    const PARENT: &str = ".parent()";
    let mut out = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(at) = rest.find(MANIFEST) {
        let (before, after) = rest.split_at(at + MANIFEST.len());
        out.push_str(before);
        rest = after;
        let statement = after.split(';').next().unwrap_or(after);
        if let Some(parent) = statement.find(PARENT) {
            let chained = &statement[..parent];
            if ![", ", "{", ".join("]
                .iter()
                .any(|text| chained.contains(text))
            {
                out.push_str(chained);
                out.push_str(".ancestors().nth(2)");
                rest = &after[parent + PARENT.len()..];
            }
        }
    }
    out.push_str(rest);
    let directories = out
        .split("let ")
        .filter_map(|binding| {
            let (name, value) = binding.split_once('=')?;
            let value = value.split(';').next()?;
            (value.contains("CARGO_MANIFEST_DIR")
                && !value.contains(".parent()")
                && !value.contains(".ancestors()"))
            .then(|| name.split(':').next().unwrap_or(name).trim().to_owned())
        })
        .collect::<BTreeSet<_>>();
    for name in directories {
        let mut text = String::with_capacity(out.len());
        let mut rest = out.as_str();
        while let Some(at) = rest.find(&name) {
            let (before, after) = rest.split_at(at + name.len());
            text.push_str(before);
            rest = after;
            if let Some(chained) = after.trim_start().strip_prefix(".parent()") {
                text.push_str(".ancestors().nth(2)");
                rest = chained;
            }
        }
        text.push_str(rest);
        out = text;
    }
    out
}

/// Replace whole package names. `hew-lib` is also the start of other names
/// and an option.
fn rename_packages(text: &str) -> String {
    let in_name = |c: char| c.is_ascii_alphanumeric() || matches!(c, '_' | '-');
    let mut text = text.to_owned();
    for (from, to) in PACKAGES {
        let mut out = String::with_capacity(text.len());
        let mut rest = text.as_str();
        while let Some(at) = rest.find(from) {
            let after = &rest[at + from.len()..];
            out.push_str(&rest[..at]);
            let whole = !out.ends_with(in_name) && !after.starts_with(in_name);
            out.push_str(if whole { to } else { from });
            rest = after;
        }
        out.push_str(rest);
        text = out;
    }
    text
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tree() -> Tree {
        Tree::new(
            [
                "Cargo.toml",
                "docs/guide.md",
                "hew-types/Cargo.toml",
                "hew-types/src/lib.rs",
                "hew-types/tests/a.rs",
                "hew-lib/Cargo.toml",
                "hew-live/src/lib.rs",
                "std/fs.hew",
                "xtask/Cargo.toml",
            ]
            .map(str::to_owned),
        )
    }

    fn rewrite(file: &str, text: &str) -> (String, String) {
        let mut report = String::new();
        let text = tree().rewrite(file, text, &mut report);
        (text, report)
    }

    #[test]
    fn references_follow_what_they_name() {
        for (file, from, to) in [
            (
                "docs/guide.md",
                "see hew-types/src/lib.rs.",
                "see compiler/hew-types/src/lib.rs.",
            ),
            (
                "docs/guide.md",
                "(../hew-types/src)",
                "(../compiler/hew-types/src)",
            ),
            (
                "hew-types/tests/a.rs",
                "include_str!(\"../../std/fs.hew\")",
                "include_str!(\"../../../std/fs.hew\")",
            ),
            (
                "hew-types/tests/a.rs",
                "join(\"../std/fs.hew\")",
                "join(\"../../std/fs.hew\")",
            ),
            (
                "hew-types/tests/a.rs",
                "include_str!(\"../src/lib.rs\")",
                "include_str!(\"../src/lib.rs\")",
            ),
            (
                "hew-types/Cargo.toml",
                "path = \"../hew-lib\"",
                "path = \"../../runtime/hew-native\"",
            ),
            ("Cargo.toml", "  \"hew-lib\",", "  \"runtime/hew-native\","),
            (
                "docs/guide.md",
                "cargo build -p hew-lib --hew-lib x",
                "cargo build -p hew-native --hew-lib x",
            ),
        ] {
            assert_eq!(
                rewrite(file, from),
                (to.to_owned(), String::new()),
                "{from}"
            );
        }
    }

    #[test]
    fn a_name_that_is_no_path_is_reported() {
        let text = "--features hew-live/other";
        let (same, report) = rewrite("docs/guide.md", text);
        assert_eq!(same, text);
        assert_eq!(report, "unclear: docs/guide.md:1: hew-live/other\n");
    }
}
