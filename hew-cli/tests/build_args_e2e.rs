mod support;

use std::process::Command;

use support::{describe_output, hew_binary, repo_root};

const START_NODE: &str = r#"
fn start() {
    var config = NodeConfig.at("tcp://127.0.0.1:0");
    config.key = "probe.key";
    match Node.start(config) {
        .Ok(_) => {
            println("started");
            Node.shutdown();
        }
        .Err(_) => println("refused"),
    }
}
"#;

#[test]
fn single_process_checks_reachable_node_startup_before_emitting_an_object() {
    let directory = support::tempdir();
    let source = directory.path().join("probe.hew");
    let compile = || {
        support::bounded_hew_command(
            [
                "build",
                "--emit-obj",
                "--transports=none",
                "probe.hew",
                "-o",
                "probe.o",
            ],
            directory.path(),
            "single process object",
        )
    };
    std::fs::write(&source, format!("{START_NODE}\nfn main() {{ start(); }}")).unwrap();
    let denied = compile();
    assert!(!denied.status.success(), "{}", describe_output(&denied));
    assert!(
        String::from_utf8_lossy(&denied.stderr).contains("--transports"),
        "{}",
        describe_output(&denied)
    );
    assert!(!directory.path().join("probe.o").exists());
    std::fs::write(&source, format!("{START_NODE}\nfn main() {{ }}")).unwrap();
    support::assert_success(&compile(), "an unused helper does not start a node");
}

/// Inspect the actual linked image. An object-only test would miss an
/// indirect reference from common admission code to an unused driver.
#[cfg(target_os = "linux")]
#[test]
fn static_node_images_only_link_selected_drivers() {
    use object::{Object, ObjectSymbol};
    support::require_codegen();
    let directory = support::tempdir();
    let active = format!("{START_NODE}\nfn main() {{ start(); }}");
    let actor = r#"actor Worker { receive fn answer() -> i64 { 42 } }
        fn main() { let worker = spawn Worker; println(worker.answer().expect("reply")); }"#;
    for (source, selection, drivers) in [
        (actor, "auto", [false, false, false]),
        (active.as_str(), "auto", [false, true, false]),
        (active.as_str(), "unix", [true, false, false]),
        (active.as_str(), "quic", [false, false, true]),
        (active.as_str(), "all", [true, true, true]),
    ] {
        std::fs::write(directory.path().join("probe.hew"), source).unwrap();
        let output = support::bounded_hew_command(
            [
                "build",
                "--release",
                "-g",
                "--link",
                "static",
                "--transports",
                selection,
                "probe.hew",
                "-o",
                "probe",
            ],
            directory.path(),
            "inspect linked transport selection",
        );
        support::assert_success(&output, "link node probe");
        let bytes = std::fs::read(directory.path().join("probe")).unwrap();
        let image = object::File::parse(bytes.as_slice()).unwrap();
        let defines = |name: &str| {
            image
                .symbols()
                .any(|s| s.is_definition() && s.name().ok() == Some(name))
        };
        assert!(defines("hew_image_register"), "probe lost its symbol table");
        assert_eq!(
            defines("hew_node_api_start_config"),
            drivers.iter().any(|&v| v)
        );
        assert_eq!(
            [
                "hew_transport_unix_new",
                "hew_transport_tcp_new",
                "hew_transport_quic_mesh_new"
            ]
            .map(defines),
            drivers,
            "{selection}: {source}"
        );
    }
}

#[test]
fn transports_restrict_runtime_selection_before_key_creation() {
    support::require_codegen();
    let directory = support::tempdir();
    let source = directory.path().join("probe.hew");
    let dynamic = START_NODE.replace(
        "\"tcp://127.0.0.1:0\"",
        "os.env(\"HEW_LISTEN\").expect(\"listen\")",
    );
    std::fs::write(
        source,
        format!("import std.os;\n{dynamic}\nfn main() {{ start(); }}"),
    )
    .unwrap();
    let run = |build, runtime| {
        let mut command = support::hew_command();
        command
            .args(["run", "--transports", build, "probe.hew"])
            .current_dir(directory.path())
            .env("HEW_LISTEN", "tcp://127.0.0.1:0")
            .env("HEW_TRANSPORTS", runtime);
        let output = support::run_bounded_command(command, "node support policy");
        support::assert_success(&output, "run with node support");
        String::from_utf8(output.stdout).unwrap().trim().to_owned()
    };
    assert_eq!(run("unix", "all"), "refused");
    assert_eq!(run("tcp,quic", "none"), "refused");
    assert!(!directory.path().join("probe.key").exists());
    assert_eq!(run("tcp,quic", "tcp"), "started");
    assert_eq!(run("auto", "all"), "started");
}

#[test]
fn wasm_rejects_native_node_transport_requests() {
    let directory = support::tempdir();
    std::fs::write(directory.path().join("probe.hew"), "fn main() {}").unwrap();
    for command in ["build", "run"] {
        let output = support::bounded_hew_command(
            [
                command,
                "--target",
                "wasm32-wasip1",
                "--transports=unix",
                "probe.hew",
            ],
            directory.path(),
            "WASI node support",
        );
        assert_eq!(
            output.status.code(),
            Some(2),
            "{}",
            describe_output(&output)
        );
        assert!(
            String::from_utf8_lossy(&output.stderr).contains("--transports"),
            "{}",
            describe_output(&output)
        );
    }
}

/// `--link-lib` must accept values that begin with a dash, such as `-lMagickWand-7.Q16`.
///
/// Before the fix, clap interpreted the leading `-` as an unknown flag and
/// rejected the argument before the file was even opened. The test uses a
/// non-existent input path so it never reaches the linker, but the error must
/// be about the missing file, not about an unexpected argument or unknown flag.
#[test]
fn link_lib_hyphen_value_is_not_rejected_as_unknown_flag() {
    for command in ["run", "debug", "build"] {
        let output = Command::new(hew_binary())
            .args([
                command,
                "--link-lib",
                "-lMagickWand-7.Q16",
                "placeholder.hew",
            ])
            .current_dir(repo_root())
            .output()
            .unwrap();

        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !stderr.contains("unexpected argument")
                && !stderr.contains("unknown flag")
                && !stderr.contains("invalid value")
                && !stderr.contains("unrecognized"),
            "`hew {command} --link-lib -lMagickWand-7.Q16` was rejected by clap as a flag: {stderr}",
        );
    }
}

#[test]
fn werror_flag_is_accepted_by_build_style_commands() {
    // --Werror must stay accepted by the build-style commands even when the
    // input itself is otherwise invalid.
    for command in ["check", "run", "debug"] {
        let output = Command::new(hew_binary())
            .args([command, "--Werror", "placeholder.hew"])
            .current_dir(repo_root())
            .output()
            .unwrap();

        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !stderr.contains("Unknown option: --Werror") && !stderr.contains("unexpected argument"),
            "{command} rejected --Werror flag: {stderr}",
        );
    }
}

#[test]
fn net_parameter_surface_fixture_checks_clean_after_resource_qualification() {
    let source = repo_root().join("hew-types/tests/fixtures/net_parameter_surfaces_typecheck.hew");
    let source_arg = source.to_str().expect("source path should be valid UTF-8");

    let output = Command::new(hew_binary())
        .args(["check", source_arg])
        .current_dir(repo_root())
        .output()
        .expect("run hew check");
    let stderr = String::from_utf8_lossy(&output.stderr);

    // This fixture exercises a wide net parameter surface (tls, smtp,
    // websocket, quic, net.connect_timeout). It is valid Hew — it typechecks,
    // compiles, and runs. Historically `hew check` still rejected it at a deep
    // gate: smtp and websocket each define a distinct `Conn` type with a
    // `close` method, and once both became close resources those two impls
    // lowered to the same unqualified `Conn::close` symbol, tripping the #2400
    // duplicate-unqualified-symbol fail-closed guard at codegen-front. That was
    // a compiler limitation, not a defect in this program.
    //
    // The free->close migration qualifies colliding resource wrappers, so the
    // two `Conn::close` impls now lower to distinct symbols and the fixture
    // checks clean. The resource-wrapper case of #2400 is closed by that
    // qualification; the guard itself still fences other same-name collisions.
    assert!(
        output.status.success(),
        "net parameter surface fixture should now check clean after resource \
         wrappers are qualified\n{}",
        describe_output(&output),
    );
    // Teeth: if the qualification regresses, the #2400 collision comes back and
    // the check fails on the duplicate symbol again — guard against that here so
    // the failure names the actual cause instead of a bare non-zero exit.
    assert!(
        !stderr.contains("duplicate function symbol"),
        "resource wrapper qualification regressed — smtp/websocket `Conn::close` \
         collided at codegen-front again:\n{stderr}",
    );
    assert!(
        !stderr.contains("type errors found"),
        "net parameter surface fixture should pass the frontend typecheck:\n{stderr}",
    );
}
