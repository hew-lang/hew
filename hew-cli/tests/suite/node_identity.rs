//! Operator credentials share node identity storage without allocating sessions.

use std::process::Command;

#[test]
fn identity_is_stable_and_does_not_create_session_state() {
    let directory = tempfile::tempdir().expect("identity directory");
    let key = directory.path().join("node.key");
    let invoke = || {
        Command::new(env!("CARGO_BIN_EXE_hew"))
            .args(["node", "identity", "--key"])
            .arg(&key)
            .output()
            .expect("run identity command")
    };
    let first = invoke();
    assert!(first.status.success(), "{first:?}");
    assert!(first.stderr.is_empty(), "{first:?}");
    let bytes = std::fs::read(&key).expect("stored key");
    let second = invoke();
    assert!(second.status.success(), "{second:?}");
    assert_eq!(first.stdout, second.stdout);
    assert_eq!(bytes, std::fs::read(&key).expect("unchanged key"));
    let signer = hew_runtime::node_signer::NodeSigner::load_or_create(&key).expect("node identity");
    let expected = hew_runtime::peer_binding::hex_lower(signer.public().as_bytes());
    assert_eq!(first.stdout, format!("{expected}\n").as_bytes());
    let report = Command::new(env!("CARGO_BIN_EXE_hew"))
        .args(["node", "identity", "--format", "json", "--key"])
        .arg(&key)
        .output()
        .expect("machine-readable identity");
    assert!(report.status.success(), "{report:?}");
    assert_eq!(
        serde_json::from_slice::<serde_json::Value>(&report.stdout).unwrap(),
        serde_json::json!({
            "node_id": signer.node_id().to_string(),
            "credential": expected,
        })
    );
    assert_eq!(std::fs::read_dir(directory.path()).unwrap().count(), 1);
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        assert_eq!(
            std::fs::metadata(&key).unwrap().permissions().mode() & 0o777,
            0o600
        );
    }
}

#[test]
fn invalid_existing_identity_is_reported_without_replacement() {
    let directory = tempfile::tempdir().expect("identity directory");
    let key = directory.path().join("invalid.key");
    std::fs::write(&key, b"invalid identity").unwrap();
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(&key, std::fs::Permissions::from_mode(0o600)).unwrap();
    }
    let output = Command::new(env!("CARGO_BIN_EXE_hew"))
        .args(["node", "identity", "--key"])
        .arg(&key)
        .output()
        .expect("run identity command");
    assert!(!output.status.success());
    assert!(output.stdout.is_empty());
    assert!(String::from_utf8_lossy(&output.stderr).contains("node identity:"));
    assert_eq!(std::fs::read(&key).unwrap(), b"invalid identity");
}

#[test]
fn authority_enrols_the_same_signer_by_public_key_or_key_file() {
    let directory = tempfile::tempdir().expect("enrolment directory");
    let authority = directory.path().join("authority.key");
    let first = Command::new(env!("CARGO_BIN_EXE_hew"))
        .args(["node", "authority", "--key"])
        .arg(&authority)
        .output()
        .expect("authority");
    assert!(first.status.success(), "{first:?}");
    assert_eq!(
        first.stdout.len(),
        2 * hew_runtime::node_signer::PUBLIC_KEY_LEN + 1
    );
    let key = directory.path().join("node.key");
    let bundle = directory.path().join("node.enrollment");
    let local = Command::new(env!("CARGO_BIN_EXE_hew"))
        .args(["node", "admit", "--authority"])
        .arg(&authority)
        .arg("--key")
        .arg(&key)
        .arg("--output")
        .arg(&bundle)
        .output()
        .expect("enrol local key");
    assert!(local.status.success(), "{local:?}");
    let loaded = hew_runtime::cluster_admission::Admission::load(&bundle).expect("bundle");
    let identity = Command::new(env!("CARGO_BIN_EXE_hew"))
        .args(["node", "identity", "--key"])
        .arg(&key)
        .output()
        .expect("identity");
    assert!(identity.status.success(), "{identity:?}");
    let credential = String::from_utf8(identity.stdout).expect("public key");
    assert_eq!(
        hew_runtime::peer_binding::hex_lower(loaded.signer().as_bytes()),
        credential.trim()
    );
    let remote_bundle = directory.path().join("remote.enrollment");
    let remote = Command::new(env!("CARGO_BIN_EXE_hew"))
        .args(["node", "admit", "--authority"])
        .arg(&authority)
        .args(["--credential", credential.trim(), "--output"])
        .arg(&remote_bundle)
        .output()
        .expect("enrol public key");
    assert!(remote.status.success(), "{remote:?}");
    assert!(remote.stdout.is_empty());
    let remote_loaded = hew_runtime::cluster_admission::Admission::load(&remote_bundle).unwrap();
    assert_eq!(remote_loaded.signer(), loaded.signer());
    loaded
        .verify_peer(remote_loaded.bundle(), loaded.signer())
        .expect("both enrolments admit the node");
    let regional = directory.path().join("eu.enrollment");
    let result = Command::new(env!("CARGO_BIN_EXE_hew"))
        .args(["node", "admit", "--authority"])
        .arg(&authority)
        .args([
            "--credential",
            credential.trim(),
            "--region",
            "eu",
            "--output",
        ])
        .arg(&regional)
        .output()
        .expect("enrol with region");
    assert!(result.status.success(), "{result:?}");
    assert_eq!(
        loaded
            .verify_peer_region(&std::fs::read(regional).unwrap(), loaded.signer())
            .unwrap(),
        "eu"
    );
    assert_eq!(std::fs::read_dir(directory.path()).unwrap().count(), 5);
}

#[test]
fn admission_refuses_malformed_keys_without_creating_files() {
    let directory = tempfile::tempdir().expect("enrolment directory");
    let authority = directory.path().join("authority.key");
    let output = directory.path().join("enrollment");
    let digits = 2 * hew_runtime::node_signer::PUBLIC_KEY_LEN;
    for (key, reason) in [
        ("+1".repeat(digits / 2), "3968 hexadecimal digits"),
        ("ab".repeat(digits / 2 - 1), "1984"),
        ("00".repeat(digits / 2 + 1), "1984"),
        ("ab".repeat(32), "holds only Ed25519"),
    ] {
        let result = Command::new(env!("CARGO_BIN_EXE_hew"))
            .args(["node", "admit", "--authority"])
            .arg(&authority)
            .args(["--credential", &key, "--output"])
            .arg(&output)
            .output()
            .expect("admit");
        assert!(!result.status.success());
        let stderr = String::from_utf8_lossy(&result.stderr);
        assert!(stderr.contains(reason), "{stderr}");
    }
    assert_eq!(
        std::fs::read_dir(directory.path())
            .expect("directory")
            .count(),
        0
    );
}

#[test]
fn a_refused_admission_leaves_no_node_key() {
    let directory = tempfile::tempdir().expect("enrolment directory");
    let authority = directory.path().join("authority.key");
    let old = directory.path().join("old.key");
    let node = directory.path().join("node.key");
    let output = directory.path().join("enrollment");
    let created = Command::new(env!("CARGO_BIN_EXE_hew"))
        .args(["node", "authority", "--key"])
        .arg(&authority)
        .output()
        .expect("authority");
    assert!(created.status.success(), "{created:?}");
    // The key file of Hew 0.14 and earlier. A copy keeps the owner-only access.
    std::fs::copy(&authority, &old).unwrap();
    std::fs::write(&old, [b"HEW-CA01".as_slice(), &[7; 32]].concat()).unwrap();

    let missing = directory.path().join("missing.key");
    for (authority, region) in [(&old, "eu"), (&missing, "eu"), (&authority, "")] {
        let result = Command::new(env!("CARGO_BIN_EXE_hew"))
            .args(["node", "admit", "--authority"])
            .arg(authority)
            .arg("--key")
            .arg(&node)
            .args(["--region", region, "--output"])
            .arg(&output)
            .output()
            .expect("admit");
        assert!(!result.status.success(), "{result:?}");
        assert!(!node.exists(), "{result:?}");
        assert!(!output.exists(), "{result:?}");
    }
}

#[test]
fn identity_and_admission_reject_transport_selection_before_creating_files() {
    let directory = tempfile::tempdir().expect("identity directory");
    for command in ["identity", "admit"] {
        let mut invocation = Command::new(env!("CARGO_BIN_EXE_hew"));
        invocation
            .current_dir(directory.path())
            .args(["node", command, "--key", "node.key"])
            .args(["--transport", "tcp"]);
        if command == "admit" {
            invocation
                .args(["--authority", "authority.key"])
                .args(["--output", "node.enrollment"]);
        }
        let result = invocation.output().expect("run node command");
        assert_eq!(result.status.code(), Some(2), "{command}: {result:?}");
        assert!(
            String::from_utf8_lossy(&result.stderr).contains("--transport"),
            "{command}: {result:?}"
        );
        assert_eq!(std::fs::read_dir(directory.path()).unwrap().count(), 0);
    }
}

#[test]
fn admission_takes_exactly_one_of_credential_and_key() {
    let directory = tempfile::tempdir().expect("enrolment directory");
    for extra in [vec![], vec!["--credential", "00", "--key", "node.key"]] {
        let result = Command::new(env!("CARGO_BIN_EXE_hew"))
            .args([
                "node",
                "admit",
                "--authority",
                "authority.key",
                "--output",
                "out",
            ])
            .args(&extra)
            .current_dir(directory.path())
            .output()
            .expect("admit");
        assert!(!result.status.success(), "{extra:?}");
    }
    assert_eq!(
        std::fs::read_dir(directory.path())
            .expect("directory")
            .count(),
        0
    );
}
