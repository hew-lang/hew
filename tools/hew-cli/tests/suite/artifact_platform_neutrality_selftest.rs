//! Registry selftest for platform-neutral byte-compare test artifacts.
//!
//! Every artifact class a byte-compare harness reads (MIR baselines,
//! checked-MIR goldens, and manifest TSVs) MUST
//! be pinned `text eol=lf` in `.gitattributes` and MUST contain no CRLF or
//! UTF-8 BOM bytes on disk. Without this, a Windows checkout (CRLF
//! `core.autocrlf`) silently corrupts the artifact and a byte-compare test
//! fails ONLY on Windows CI — the failure surfaces platforms and cycles
//! away from the change that caused it.
//!
//! This test walks the KNOWN artifact roots — the directories/files a
//! byte-compare or line-parsed harness actually reads today — rather than
//! the whole repository, so it stays fast and does not flag unrelated
//! source files. Walking whole directories (not a fixed extension list)
//! means a brand new file dropped into an existing artifact root — any
//! extension, any future class — is checked automatically: forgetting its
//! `.gitattributes` pin fails this test at commit time, not on Windows CI.
//! A genuinely new artifact root (a new top-level corpus directory outside
//! the list below) still needs a one-line addition to `ARTIFACT_ROOTS`.
//!
//! Kept deliberately as ONE test per the artifact-neutrality mandate: a
//! second selftest would just be a second place to forget to update.

use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};

/// Directories walked recursively; every file inside must be LF-pinned and
/// CRLF/BOM-free.
///
/// - `tools/hew-cli/tests/fixtures`: `.hew` compile fixtures and package fixtures.
const ARTIFACT_ROOTS: &[&str] = &["tools/hew-cli/tests/fixtures"];

/// Individual files outside the roots above, compared/parsed byte-for-byte.
const ARTIFACT_FILES: &[&str] = &[
    "wasm-capability-manifest.toml",
    "compiler/hew-types/src/wasm_capabilities_generated.rs",
    "examples/playground/wasm-capabilities.json",
];

fn repo_root() -> &'static Path {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .expect("hew-cli crate should live under the repo root")
}

fn collect_files(dir: &Path, out: &mut Vec<PathBuf>) {
    let entries = std::fs::read_dir(dir)
        .unwrap_or_else(|e| panic!("artifact root {} unreadable: {e}", dir.display()));
    for entry in entries {
        let entry = entry.expect("dir entry readable");
        let path = entry.path();
        let file_type = entry.file_type().expect("file type readable");
        if file_type.is_dir() {
            collect_files(&path, out);
        } else if file_type.is_file() {
            out.push(path);
        }
    }
}

/// The effective `.gitattributes` `eol` value of each file, in order. Asking
/// Git (rather than hand-parsing `.gitattributes`) is the ground truth it
/// applies on checkout: the same resolution a Windows clone gets. One process
/// answers for every file.
fn eol_attrs(root: &Path, files: &[&Path]) -> Vec<String> {
    let mut git = Command::new("git")
        .current_dir(root)
        .args(["check-attr", "-z", "--stdin", "eol"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .expect("git check-attr spawns");
    let mut paths = git.stdin.take().expect("git's input");
    let mut names = String::new();
    for path in files {
        names.push_str(path.to_str().expect("UTF-8 artifact path"));
        names.push('\0');
    }
    // Git answers while it reads, so the names need a thread of their own.
    let writer = std::thread::spawn(move || paths.write_all(names.as_bytes()));
    let output = git.wait_with_output().expect("git check-attr ends");
    writer
        .join()
        .expect("writer thread")
        .expect("send the file names to git");
    assert!(output.status.success(), "git check-attr failed");
    let answer = String::from_utf8(output.stdout).expect("UTF-8 attributes");
    // Each answer is "<path>\0eol\0<value>\0".
    let fields: Vec<&str> = answer.split_terminator('\0').collect();
    let values: Vec<String> = fields
        .chunks_exact(3)
        .zip(files)
        .map(|(answer, path)| {
            assert_eq!(Path::new(answer[0]), *path, "git answers in order");
            answer[2].to_owned()
        })
        .collect();
    assert_eq!(values.len(), files.len(), "git answers for every file");
    values
}

#[test]
fn committed_artifacts_are_lf_pinned_and_byte_clean() {
    let root = repo_root();
    let mut files = Vec::new();
    for rel_root in ARTIFACT_ROOTS {
        let dir = root.join(rel_root);
        assert!(
            dir.is_dir(),
            "artifact root `{rel_root}` no longer exists — update ARTIFACT_ROOTS in \
             tools/hew-cli/tests/suite/artifact_platform_neutrality_selftest.rs (a moved/renamed \
             corpus must not silently drop out of this gate)"
        );
        collect_files(&dir, &mut files);
    }
    for rel_file in ARTIFACT_FILES {
        let path = root.join(rel_file);
        assert!(
            path.is_file(),
            "artifact file `{rel_file}` no longer exists — update ARTIFACT_FILES in \
             tools/hew-cli/tests/suite/artifact_platform_neutrality_selftest.rs"
        );
        files.push(path);
    }
    assert!(
        !files.is_empty(),
        "zero artifact files discovered — the corpus roots collapsed or the selftest's \
         own registry is wrong; either way this test must not pass silently"
    );

    let mut unpinned = Vec::new();
    let mut dirty = Vec::new();
    let names: Vec<&Path> = files
        .iter()
        .map(|path| {
            path.strip_prefix(root)
                .expect("artifact file lives under repo root")
        })
        .collect();
    for ((path, rel), eol) in files.iter().zip(&names).zip(eol_attrs(root, &names)) {
        if eol != "lf" {
            unpinned.push(rel.display().to_string());
        }

        let bytes = std::fs::read(path)
            .unwrap_or_else(|e| panic!("artifact file {} unreadable: {e}", rel.display()));
        let has_crlf = bytes.windows(2).any(|w| w == b"\r\n");
        let has_bom = bytes.starts_with(&[0xEF, 0xBB, 0xBF]);
        if has_crlf || has_bom {
            let what = match (has_crlf, has_bom) {
                (true, true) => "CRLF and a UTF-8 BOM",
                (true, false) => "CRLF",
                (false, true) => "a UTF-8 BOM",
                (false, false) => unreachable!(),
            };
            dirty.push(format!("{} ({what})", rel.display()));
        }
    }

    assert!(
        unpinned.is_empty() && dirty.is_empty(),
        "artifact-platform-neutrality gate failed (rule: committed test artifacts are \
         platform-neutral by construction).\n\
         Missing `.gitattributes` `text eol=lf` pin ({} file(s)): {unpinned:#?}\n\
         CRLF/BOM bytes on disk ({} file(s)): {dirty:#?}\n\
         Add the missing pattern to `.gitattributes` (or, for a stray CRLF/BOM, \
         renormalize the file: `git add --renormalize -- <path>`) before committing.",
        unpinned.len(),
        dirty.len(),
    );
}
