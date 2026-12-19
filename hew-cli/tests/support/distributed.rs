//! Credentials shared by native distributed fixture consumers.

/// Install distinct node identities and operator-issued cluster enrolments.
pub fn credentials(roles: &[&str]) -> tempfile::TempDir {
    credentials_with_region(roles, None)
}

pub fn credentials_with_region(
    roles: &[&str],
    assignment: Option<(&str, &str)>,
) -> tempfile::TempDir {
    use hew_runtime::cluster_admission;
    let kx_dir = tempfile::tempdir().expect("create cluster directory");
    let authority = kx_dir.path().join("authority.key");
    let foreign = kx_dir.path().join("foreign.key");
    cluster_admission::authority_identity(&authority).expect("create authority");
    cluster_admission::authority_identity(&foreign).expect("create foreign authority");
    for role in roles {
        let region =
            assignment.and_then(|(assigned, region)| (assigned == *role).then_some(region));
        let key = kx_dir.path().join(format!("{role}.key"));
        let credential = hew_runtime::node_signer::NodeSigner::load_or_create(&key)
            .expect("create signing identity")
            .public();
        for (issuer, suffix) in [(&authority, "enrollment"), (&foreign, "foreign.enrollment")] {
            let bundle = cluster_admission::issue_with_region(issuer, &credential, region)
                .expect("issue enrolment");
            cluster_admission::write_bundle(
                &kx_dir.path().join(format!("{role}.{suffix}")),
                &bundle,
            )
            .expect("install enrolment");
        }
    }
    kx_dir
}

/// Compile a distributed fixture once and return its native executable.
///
/// Nextest runs every case in its own process, so a process-local cache would
/// compile the same fixture once per case. The executable is kept in the
/// target directory under a key that covers everything the compile reads: the
/// compiler and the runtime archives beside it, the standard library, the
/// fixture and the arguments. A process that finds the key reuses the
/// executable; a changed input misses and compiles afresh. One process
/// compiles a fixture at a time, and the rest wait for its executable.
///
/// `check` inspects a fresh compile's emit directory before it is published.
pub fn compiled_fixture(
    compiler: &std::path::Path,
    name: &str,
    args: &[&str],
    timeout: std::time::Duration,
    check: impl FnOnce(&std::path::Path),
) -> std::path::PathBuf {
    let source = super::repo_root()
        .join("hew-cli")
        .join("tests")
        .join("fixtures")
        .join("distributed")
        .join(format!("{name}.hew"));
    assert!(
        source.is_file(),
        "{name} fixture missing at {}",
        source.display()
    );

    // A concurrent O0 run must never evict an O2 executable between
    // scenarios. Keep the lock and stale-input cleanup local to each build.
    let (variant, key) = fixture_key(compiler, &source, args);
    let cache_root = std::path::Path::new(env!("CARGO_TARGET_TMPDIR"))
        .join(name)
        .join(format!("{variant:016x}"));
    let cached = cache_root.join(format!("{key:016x}"));
    let binary = hew_testutil::compiled_binary_path(&cached, name);
    if binary.is_file() {
        return binary;
    }

    std::fs::create_dir_all(&cache_root).expect("create fixture cache directory");
    // The cases of one binary start together. Without the lock each would
    // compile the same fixture at once, and those compiles slow each other
    // and the rest of the run past their deadlines. The first compiles; the
    // others wait for it and reuse its executable.
    let lock = std::fs::File::create(cache_root.join("compile.lock"))
        .expect("create fixture compile lock");
    lock.lock().expect("take fixture compile lock");
    if binary.is_file() {
        return binary;
    }
    let emit_dir = tempfile::tempdir_in(&cache_root).expect("create fixture compile directory");
    let mut command = std::process::Command::new(compiler);
    command
        .args(["tool", "compile"])
        .args(args)
        .arg("--emit-dir")
        .arg(emit_dir.path())
        .arg(&source)
        .env("HEW_STD", super::repo_root().join("std"))
        .current_dir(super::repo_root());
    let output = super::try_run_bounded_command(
        command,
        format!("hew tool compile {}", source.display()),
        timeout,
    )
    .unwrap_or_else(|error| panic!("{error}"));
    assert!(
        output.status.success(),
        "compiling {name}.hew failed\n{}",
        super::describe_output(&output)
    );
    let fresh = hew_testutil::compiled_binary_path(emit_dir.path(), name);
    assert!(
        fresh.is_file(),
        "compiled {name} binary missing at {}",
        fresh.display()
    );
    check(emit_dir.path());

    // Publish the emit directory under its key in one rename. If another
    // process published first, its executable came from the same inputs, so
    // this one is dropped.
    let staged = emit_dir.keep();
    if std::fs::rename(&staged, &cached).is_err() {
        let _ = std::fs::remove_dir_all(&staged);
    }
    // Executables from earlier inputs are never used again. Leave staging
    // directories alone: another process may still be compiling into one.
    if let Ok(entries) = std::fs::read_dir(&cache_root) {
        for entry in entries.flatten() {
            let entry_name = entry.file_name();
            let published = entry_name.len() == 16
                && entry_name
                    .to_string_lossy()
                    .bytes()
                    .all(|byte| byte.is_ascii_hexdigit());
            if published && entry.path() != cached {
                let _ = std::fs::remove_dir_all(entry.path());
            }
        }
    }
    assert!(
        binary.is_file(),
        "cached {name} binary missing at {}",
        binary.display()
    );
    binary
}

/// Hash every input of a fixture compile. Files are stamped by size and
/// modification time; the fixture itself by its text.
fn fixture_key(compiler: &std::path::Path, source: &std::path::Path, args: &[&str]) -> (u64, u64) {
    use std::hash::{DefaultHasher, Hash, Hasher};
    use std::path::{Path, PathBuf};

    fn stamp(hasher: &mut DefaultHasher, path: &Path) {
        path.hash(hasher);
        if let Ok(meta) = std::fs::metadata(path) {
            meta.len().hash(hasher);
            meta.modified().ok().hash(hasher);
        }
    }

    fn sorted_entries(dir: &Path) -> Vec<PathBuf> {
        let mut paths: Vec<PathBuf> = std::fs::read_dir(dir)
            .map(|entries| {
                entries
                    .filter_map(|entry| Some(entry.ok()?.path()))
                    .collect()
            })
            .unwrap_or_default();
        paths.sort();
        paths
    }

    fn stamp_tree(hasher: &mut DefaultHasher, dir: &Path) {
        for path in sorted_entries(dir) {
            if path.is_dir() {
                stamp_tree(hasher, &path);
            } else {
                stamp(hasher, &path);
            }
        }
    }

    let mut hasher = DefaultHasher::new();
    compiler.hash(&mut hasher);
    args.hash(&mut hasher);
    let variant = hasher.finish();
    stamp(&mut hasher, compiler);
    // The compiler links against the runtime archives staged beside it.
    if let Some(dir) = compiler.parent() {
        for path in sorted_entries(dir) {
            if path.is_file() {
                stamp(&mut hasher, &path);
            }
        }
    }
    stamp_tree(&mut hasher, &super::repo_root().join("std"));
    if source
        .file_stem()
        .is_some_and(|name| name == "service_server")
    {
        stamp_tree(&mut hasher, &source.with_file_name("revisions"));
    }
    std::fs::read(source)
        .expect("read fixture source")
        .hash(&mut hasher);
    (variant, hasher.finish())
}
