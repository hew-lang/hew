//! Exit-code contract for `hew pkg publish`'s fail-closed behaviour.
//!
//! `hew pkg publish`'s whole purpose is a remote side effect. Before this test
//! existed, missing credentials, an unreachable registry, and a remote
//! publish failure all exited 0 after silently writing the package into the
//! local registry — "Published" printed regardless of whether anything
//! reached a registry. These tests assert the corrected contract: the
//! remote leg either completes (exit 0) or the command exits nonzero with no
//! local copy ever written implicitly. `hew pkg publish --local` is the explicit,
//! opt-in local workflow (test 6); everything else here proves the remote
//! path never falls back to it.
//!
//! Every test relocates `$HOME` (and `$USERPROFILE`, for Windows parity) per
//! `Command`, never via `std::env::set_var` — see LESSONS
//! `global-test-isolation`. Every child is spawned through
//! `support::run_bounded_command` — see LESSONS `exec-test-must-bound-the-child`.
//!
//! Production-registry safety: no test here ever writes a `[registry]`
//! (default-registry) token into `credentials.toml`. Every test that
//! supplies a token uses a **named** registry pinned to `127.0.0.1`, and
//! every command without `--local` points `HEW_REGISTRY` at a loopback server, because
//! `hew pkg publish` queries the registry before it reads credentials. A bug
//! here can never address `https://registry.hewpkg.com`.
//!
//! A successful remote publish, with read-back verification, is covered by
//! `hew-pkg/tests/test_publish.rs` against a registry that stores real
//! records.
mod support;

use std::fs;
use std::net::TcpListener;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

use support::http_canned::spawn_canned_response_server;

const PKG_NAME: &str = "repro_pkg";
const PKG_VERSION: &str = "0.1.0";

/// Write a minimal publishable manifest plus one source file into `project`.
///
/// Exactly the five fields `manifest::validate_for_publish` requires
/// (`name`, `version`, `description`, `license`, `authors`); `edition` is
/// included even though `manifest::default_edition` covers its absence.
/// Dependency-free, since path dependencies are also rejected by
/// `validate_for_publish`.
fn write_publishable_manifest(project: &Path) {
    fs::write(
        project.join("hew.toml"),
        format!(
            "[package]\n\
             name = \"{PKG_NAME}\"\n\
             version = \"{PKG_VERSION}\"\n\
             description = \"repro\"\n\
             license = \"MIT\"\n\
             authors = [\"a\"]\n\
             edition = \"2026\"\n"
        ),
    )
    .expect("write hew.toml");
    fs::write(project.join("main.hew"), "fn main() {}\n").expect("write main.hew");
}

/// Generate a signing keypair under `home/.hew/keys` via `hew pkg key generate`.
fn generate_signing_key(home: &Path) {
    let mut cmd = support::hew_command();
    cmd.arg("pkg")
        .arg("key")
        .arg("generate")
        .env("HOME", home)
        .env("USERPROFILE", home);
    let output = support::run_bounded_command(cmd, "hew pkg key generate");
    assert!(
        output.status.success(),
        "hew pkg key generate failed\n{}",
        support::describe_output(&output)
    );
}

/// Write `home/.hew/config.toml` with a single named registry pointed at
/// `api_url`.
fn write_named_registry_config(home: &Path, registry_name: &str, api_url: &str) {
    let hew_dir = home.join(".hew");
    fs::create_dir_all(&hew_dir).expect("create .hew dir");
    fs::write(
        hew_dir.join("config.toml"),
        format!(
            "[registries.{registry_name}]\n\
             index = \"http://127.0.0.1:9/index\"\n\
             api = \"{api_url}\"\n"
        ),
    )
    .expect("write config.toml");
}

/// Write `home/.hew/credentials.toml` with a token for the **named**
/// registry only — never the default `[registry]` table, which would point
/// a bug at the real `registry.hewpkg.com`.
fn write_named_registry_token(home: &Path, registry_name: &str, token: &str) {
    let hew_dir = home.join(".hew");
    fs::create_dir_all(&hew_dir).expect("create .hew dir");
    fs::write(
        hew_dir.join("credentials.toml"),
        format!("[registries.{registry_name}]\ntoken = \"{token}\"\ngithub_user = \"tester\"\n"),
    )
    .expect("write credentials.toml");
}

/// Where `hew pkg publish --local` puts the package: the default registry's
/// namespaced slot, the one `--locked`/`--offline` resolution reads.
fn local_package_dir(home: &Path) -> PathBuf {
    hew_pkg::registry::Registry::with_root(home.join(".hew").join("packages")).package_dir_for(
        &hew_pkg::config::default_registry_identity(),
        PKG_NAME,
        PKG_VERSION,
    )
}

/// Whether the local cache holds the package under any registry's name.
fn has_local_copy(home: &Path) -> bool {
    fs::read_dir(home.join(".hew/packages/.registries"))
        .into_iter()
        .flatten()
        .any(|scope| scope.unwrap().path().join(PKG_NAME).exists())
}

fn publish_command(project: &Path, home: &Path, args: &[&str]) -> Command {
    // The default registry lacks the package, so publish proceeds to read
    // credentials, which is what these tests observe.
    let absent = spawn_canned_response_server("404 Not Found", r#"{"error":"not_found"}"#);
    let mut cmd = support::hew_command();
    cmd.arg("pkg")
        .arg("publish")
        .args(args)
        .current_dir(project)
        .env("HOME", home)
        .env("USERPROFILE", home);
    if args.contains(&"--local") {
        cmd.env_remove("HEW_REGISTRY");
    } else {
        cmd.env("HEW_REGISTRY", format!("http://127.0.0.1:{absent}/api/v1"));
    }
    cmd
}

fn run_publish(project: &Path, home: &Path, args: &[&str]) -> Output {
    support::run_bounded_command(publish_command(project, home, args), "hew pkg publish")
}

fn stderr_of(output: &Output) -> String {
    String::from_utf8_lossy(&output.stderr).into_owned()
}

fn stdout_of(output: &Output) -> String {
    String::from_utf8_lossy(&output.stdout).into_owned()
}

// ── 1. no credentials at all ────────────────────────────────────────────────

#[test]
fn publish_without_credentials_writes_no_local_copy() {
    let home = support::tempdir();
    let project = support::tempdir();
    generate_signing_key(home.path());
    write_publishable_manifest(project.path());
    // No config.toml, no credentials.toml.

    let output = run_publish(project.path(), home.path(), &[]);

    assert_eq!(
        output.status.code(),
        Some(5),
        "expected exit 5\n{}",
        support::describe_output(&output)
    );
    let stderr = stderr_of(&output);
    assert!(
        stderr.contains("run `hew pkg login`"),
        "stderr missing login hint:\n{stderr}"
    );
    assert!(
        stderr.contains("--local"),
        "stderr missing --local hint:\n{stderr}"
    );
    assert!(
        !has_local_copy(home.path()),
        "no local copy should be written when credentials are missing"
    );
}

// ── 1b. corrupt credentials.toml — parse error, not "not logged in" ────────

#[test]
fn publish_corrupt_credentials_file_gives_parse_diagnostic() {
    let home = support::tempdir();
    let project = support::tempdir();
    generate_signing_key(home.path());
    write_publishable_manifest(project.path());
    let hew_dir = home.path().join(".hew");
    fs::create_dir_all(&hew_dir).expect("create .hew dir");
    fs::write(
        hew_dir.join("credentials.toml"),
        "this is not valid toml {{{",
    )
    .expect("write corrupt credentials.toml");

    let output = run_publish(project.path(), home.path(), &[]);

    assert_eq!(
        output.status.code(),
        Some(5),
        "expected exit 5\n{}",
        support::describe_output(&output)
    );
    let stderr = stderr_of(&output);
    assert!(
        stderr.contains("invalid credentials file"),
        "stderr missing parse-error diagnostic:\n{stderr}"
    );
    assert!(
        !stderr.contains("not logged in"),
        "a corrupt credentials file must not be misreported as not-logged-in:\n{stderr}"
    );
    assert!(
        !has_local_copy(home.path()),
        "no local copy should be written when credentials.toml is corrupt"
    );
}

// ── 2. named registry, no token for it (Arm C: has_token hardcoded true) ───

#[test]
fn publish_named_registry_without_token_fails() {
    let home = support::tempdir();
    let project = support::tempdir();
    generate_signing_key(home.path());
    write_publishable_manifest(project.path());
    // The named registry lacks the package, so publish reaches token lookup.
    let port = spawn_canned_response_server("404 Not Found", r#"{"error":"not_found"}"#);
    write_named_registry_config(
        home.path(),
        "testreg",
        &format!("http://127.0.0.1:{port}/api/v1"),
    );
    // No credentials.toml at all — not even for the default registry.

    let output = run_publish(project.path(), home.path(), &["--registry", "testreg"]);

    assert_eq!(
        output.status.code(),
        Some(5),
        "expected exit 5\n{}",
        support::describe_output(&output)
    );
    let stderr = stderr_of(&output);
    assert!(
        stderr.contains("error[E_NOT_LOGGED_IN]: not logged in"),
        "stderr missing not-logged-in diagnostic:\n{stderr}"
    );
    assert!(
        !has_local_copy(home.path()),
        "no local copy should be written when the named registry has no token"
    );
}

// ── 2b. --registry names a registry absent from config.toml ────────────────
//
// `make_client` validates the name before the registry query and credential
// lookup, so a typo'd `--registry` name must still surface its precise
// unknown-registry diagnostic rather than being misreported as "not logged
// in" — no stored token is ever found for a registry name that doesn't
// exist, so a naive `.Err(_) => not-logged-in` classification would shadow
// this diagnostic entirely.

#[test]
fn publish_unknown_registry_name_gives_precise_diagnostic() {
    let home = support::tempdir();
    let project = support::tempdir();
    generate_signing_key(home.path());
    write_publishable_manifest(project.path());
    // No config.toml at all, and no credentials.toml — the unknown-registry
    // check must fire before any credential lookup.

    let output = run_publish(project.path(), home.path(), &["--registry", "typoreg"]);

    assert_eq!(
        output.status.code(),
        Some(2),
        "expected exit 2\n{}",
        support::describe_output(&output)
    );
    let stderr = stderr_of(&output);
    assert!(
        stderr.contains("error[E_USAGE]: unknown registry 'typoreg'"),
        "stderr missing precise unknown-registry diagnostic:\n{stderr}"
    );
    assert!(
        stderr.contains("[registries.typoreg]"),
        "stderr missing config-hint for the unknown registry:\n{stderr}"
    );
    assert!(
        !stderr.contains("not logged in"),
        "unknown-registry diagnostic must not be shadowed by the not-logged-in message:\n{stderr}"
    );
    assert!(
        !has_local_copy(home.path()),
        "no local copy should be written when the named registry is unknown"
    );
}

// ── 3. the registry returns an error ────────────────────────────────────────

#[test]
fn publish_registry_error_writes_no_local_copy() {
    let home = support::tempdir();
    let project = support::tempdir();
    generate_signing_key(home.path());
    write_publishable_manifest(project.path());

    let port =
        spawn_canned_response_server("500 Internal Server Error", r#"{"error":"registry down"}"#);
    write_named_registry_config(
        home.path(),
        "testreg",
        &format!("http://127.0.0.1:{port}/api/v1"),
    );
    write_named_registry_token(home.path(), "testreg", "tok_fake");

    let output = run_publish(project.path(), home.path(), &["--registry", "testreg"]);

    assert_eq!(
        output.status.code(),
        Some(5),
        "expected exit 5\n{}",
        support::describe_output(&output)
    );
    let stderr = stderr_of(&output);
    assert!(
        stderr.contains("error[E_REGISTRY]: registry query failed:"),
        "stderr missing registry-failure prefix:\n{stderr}"
    );
    assert!(
        !stderr.contains("Falling back"),
        "stderr must not mention a local fallback:\n{stderr}"
    );
    assert!(
        !has_local_copy(home.path()),
        "no local copy should be written when the remote publish fails"
    );
}

// ── 4. registry unreachable (connection refused) ────────────────────────────

#[test]
fn publish_unreachable_registry_fails() {
    let home = support::tempdir();
    let project = support::tempdir();
    generate_signing_key(home.path());
    write_publishable_manifest(project.path());

    // Bind, record the port, then drop the listener so the port is refusing
    // connections without a live server.
    let listener = TcpListener::bind("127.0.0.1:0").expect("bind ephemeral port");
    let port = listener.local_addr().expect("local_addr").port();
    drop(listener);

    write_named_registry_config(
        home.path(),
        "testreg",
        &format!("http://127.0.0.1:{port}/api/v1"),
    );
    write_named_registry_token(home.path(), "testreg", "tok_fake");

    let output = run_publish(project.path(), home.path(), &["--registry", "testreg"]);

    assert_eq!(
        output.status.code(),
        Some(5),
        "expected exit 5\n{}",
        support::describe_output(&output)
    );
    assert!(
        !has_local_copy(home.path()),
        "no local copy should be written when the registry is unreachable"
    );
}

// ── 6. --local: explicit local workflow ─────────────────────────────────────

#[test]
fn publish_local_flag_exits_zero_and_writes_local_copy() {
    let home = support::tempdir();
    let project = support::tempdir();
    generate_signing_key(home.path());
    write_publishable_manifest(project.path());
    let manifest_path = project.path().join("hew.toml");
    let manifest = fs::read_to_string(&manifest_path).unwrap();
    fs::write(&manifest_path, manifest + "exclude = [\"private.txt\"]\n").unwrap();
    fs::write(project.path().join("private.txt"), "local notes").unwrap();
    // No credentials.toml, no config.toml — --local must need neither.

    let output = run_publish(project.path(), home.path(), &["--local"]);

    assert_eq!(
        output.status.code(),
        Some(0),
        "expected exit 0\n{}",
        support::describe_output(&output)
    );
    let stdout = stdout_of(&output);
    assert!(
        stdout.contains("local registry only"),
        "stdout missing local-only annotation:\n{stdout}"
    );
    assert!(
        local_package_dir(home.path()).join("hew.toml").exists(),
        "--local must write the package into the local registry"
    );
    assert!(
        !local_package_dir(home.path()).join("private.txt").exists(),
        "local publication must use the same filtered archive as remote publication"
    );

    fs::remove_file(project.path().join("main.hew")).unwrap();
    fs::write(project.path().join("replacement.hew"), "fn main() {}\n").unwrap();
    let manifest = fs::read_to_string(&manifest_path).unwrap();
    fs::write(&manifest_path, manifest + "main = \"replacement.hew\"\n").unwrap();
    let replacement = run_publish(project.path(), home.path(), &["--local"]);
    assert!(
        replacement.status.success(),
        "{}",
        support::describe_output(&replacement)
    );
    let installed = local_package_dir(home.path());
    assert!(installed.join("replacement.hew").exists());
    assert!(
        !installed.join("main.hew").exists(),
        "republishing must retire deleted files"
    );

    // The local generation must also become the exact source-namespaced
    // generation read by locked installation, including after republication.
    let consumer = support::tempdir();
    fs::write(
        consumer.path().join("hew.toml"),
        format!(
            "[package]\nname = 'consumer'\nversion = '1.0.0'\n[dependencies]\n'{PKG_NAME}' = '{PKG_VERSION}'\n"
        ),
    )
    .unwrap();
    for flag in ["--offline", "--locked"] {
        let mut cmd = support::hew_command();
        cmd.arg("pkg")
            .arg("install")
            .arg(flag)
            .current_dir(consumer.path())
            .env("HOME", home.path())
            .env("USERPROFILE", home.path());
        let result = support::run_bounded_command(cmd, "install locally published archive");
        assert!(
            result.status.success(),
            "{}",
            support::describe_output(&result)
        );
    }
    let dependency = consumer
        .path()
        .join(".hew/packages")
        .join(PKG_NAME.replace('.', "/"));
    assert!(dependency.join("replacement.hew").exists());
    assert!(!dependency.join("main.hew").exists());
}

// ── 7. --local --registry is a usage error ──────────────────────────────────

#[test]
fn publish_local_with_registry_flag_is_usage_error() {
    let home = support::tempdir();
    let project = support::tempdir();
    generate_signing_key(home.path());
    write_publishable_manifest(project.path());

    let output = run_publish(
        project.path(),
        home.path(),
        &["--local", "--registry", "testreg"],
    );

    assert_eq!(
        output.status.code(),
        Some(2),
        "expected clap usage error (exit 2)\n{}",
        support::describe_output(&output)
    );
    assert!(
        !has_local_copy(home.path()),
        "a usage error must not write a local copy"
    );
}
