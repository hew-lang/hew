use crate::support;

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
/// The input path does not exist, so the error must be about the missing
/// file, not an unexpected argument or unknown flag.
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
    let source =
        repo_root().join("compiler/hew-types/tests/fixtures/net_parameter_surfaces_typecheck.hew");
    let source_arg = source.to_str().expect("source path should be valid UTF-8");

    let output = Command::new(hew_binary())
        .args(["check", source_arg])
        .current_dir(repo_root())
        .output()
        .expect("run hew check");
    let stderr = String::from_utf8_lossy(&output.stderr);

    // A wide net parameter surface (tls, smtp, websocket, quic,
    // net.connect_timeout). smtp and websocket each define a `Conn` with a
    // `close` method; colliding resource wrappers are qualified so the two
    // impls lower to distinct symbols rather than tripping the
    // duplicate-unqualified-symbol guard (#2400).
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

fn write_one_and_two(dir: &std::path::Path) {
    for name in ["one", "two"] {
        std::fs::write(
            dir.join(format!("{name}.hew")),
            format!("fn main() {{ println(\"{name}\"); }}\n"),
        )
        .unwrap();
    }
}

fn build_in(dir: &std::path::Path, args: &[&str]) {
    let output = support::bounded_hew_command(args, dir, args.join(" "));
    support::assert_success(&output, "build");
}

fn assert_no_build_directory_left(dir: &std::path::Path) {
    let left = std::fs::read_dir(dir)
        .unwrap()
        .map(|entry| entry.unwrap().file_name().to_string_lossy().into_owned())
        .filter(|name| name.starts_with(".hew-build-"))
        .collect::<Vec<_>>();
    assert!(left.is_empty(), "{left:?}");
}

fn assert_prints(mut command: Command, expected: &str) {
    let output = command.output().unwrap();
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        expected,
        "{}",
        describe_output(&output)
    );
}

/// Outputs with one stem, such as `program` and `program.one`, once shared
/// the intermediate object `program.o`, so one build could link another's
/// program or delete an object that an earlier `--emit-obj` was asked for.
#[test]
fn builds_of_outputs_with_one_stem_keep_each_others_artefacts() {
    support::require_codegen();
    let directory = support::tempdir();
    let dir = directory.path();
    write_one_and_two(dir);
    let exe = |stem: &str| format!("{stem}{}", std::env::consts::EXE_SUFFIX);
    let (two, one) = (exe("program"), exe("program.one"));
    build_in(dir, &["build", "one.hew", "--emit-obj", "-o", "program.o"]);
    let object = std::fs::read(dir.join("program.o")).unwrap();
    build_in(dir, &["build", "two.hew", "-o", &two]);
    build_in(dir, &["build", "one.hew", "-o", &one]);
    build_in(
        dir,
        &["build", "two.hew", "--emit-obj", "-o", "program.obj"],
    );
    assert_eq!(std::fs::read(dir.join("program.o")).unwrap(), object);
    assert!(dir.join("program.obj").is_file());
    assert_prints(Command::new(dir.join(&two)), "two\n");
    assert_prints(Command::new(dir.join(&one)), "one\n");
    assert_no_build_directory_left(dir);
}

/// The WASI build named its object `<stem>.wasm.o` beside the module, and
/// removed it after linking, whatever `--emit-obj` had written there.
#[test]
fn wasi_builds_of_outputs_with_one_stem_keep_each_others_artefacts() {
    support::require_wasi_runner();
    let directory = support::tempdir();
    let dir = directory.path();
    write_one_and_two(dir);
    let wasi = ["--target", "wasm32-wasip1"];
    let build = |rest: &[&str]| build_in(dir, &[&["build"][..], &wasi, rest].concat());
    build(&["one.hew", "--emit-obj", "-o", "program.wasm.o"]);
    let object = std::fs::read(dir.join("program.wasm.o")).unwrap();
    build(&["two.hew", "-o", "program.wasm"]);
    build(&["one.hew", "-o", "program.one.wasm"]);
    assert_eq!(std::fs::read(dir.join("program.wasm.o")).unwrap(), object);
    for (module, expected) in [("program.wasm", "two\n"), ("program.one.wasm", "one\n")] {
        let mut run = support::wasmtime::run_command().unwrap();
        run.arg(dir.join(module));
        assert_prints(run, expected);
    }
    assert_no_build_directory_left(dir);
}

/// Ctrl-C during a build removes its intermediate directory; the default
/// disposition used to end the build and leave the directory behind.
#[cfg(unix)]
#[test]
fn an_interrupted_build_leaves_no_intermediate_directory() {
    use std::fmt::Write as _;
    support::require_codegen();
    let directory = support::tempdir();
    let dir = directory.path();
    // Enough code that the debug compiler spends a visible while on it.
    let mut text = String::new();
    for index in 0..4000 {
        let _ = writeln!(
            text,
            "fn step{index}(x: i64) -> i64 {{\n    if x > {index} {{ x - 1 }} else {{ x + {index} }}\n}}"
        );
    }
    text.push_str("fn main() {\n    println(step0(1));\n}\n");
    std::fs::write(dir.join("large.hew"), text).unwrap();
    let out = dir.join("out");
    let builds = || {
        std::fs::read_dir(&out).map_or_else(
            |_| Vec::new(),
            |entries| {
                entries
                    .map(|entry| entry.unwrap().file_name().to_string_lossy().into_owned())
                    .filter(|name| name.starts_with(".hew-build-"))
                    .collect::<Vec<_>>()
            },
        )
    };
    let build = support::hew_command()
        .args(["build", "large.hew", "-o", "out/large"])
        .current_dir(dir)
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    let started = std::time::Instant::now();
    while builds().is_empty() {
        assert!(
            started.elapsed() < std::time::Duration::from_mins(1),
            "the build never made its directory"
        );
        std::thread::sleep(std::time::Duration::from_millis(20));
    }
    // SAFETY: the build is an unreaped child of this test.
    let sent = unsafe { libc::kill(build.id().cast_signed(), libc::SIGINT) };
    assert_eq!(sent, 0);
    let output = build.wait_with_output().unwrap();
    assert_eq!(
        std::os::unix::process::ExitStatusExt::signal(&output.status),
        Some(libc::SIGINT),
        "{}",
        describe_output(&output)
    );
    assert_eq!(builds(), Vec::<String>::new());
    assert!(!out.join("large").exists());
}

#[test]
fn build_output_errors_name_the_file_the_cause_and_a_remedy() {
    let directory = support::tempdir();
    let dir = directory.path();
    write_one_and_two(dir);
    std::fs::write(dir.join("blocked"), "keep").unwrap();
    std::fs::create_dir(dir.join("folder")).unwrap();
    let file = dir.join("existing");
    std::fs::write(&file, "keep").unwrap();
    let writable = file.metadata().unwrap().permissions();
    let mut readonly = writable.clone();
    readonly.set_readonly(true);
    std::fs::set_permissions(&file, readonly).unwrap();
    let blocked = std::fs::create_dir_all(dir.join("blocked"))
        .unwrap_err()
        .to_string();
    for (destination, cause) in [
        ("blocked/app", blocked.as_str()),
        ("folder", "directory"),
        ("existing", "read-only"),
    ] {
        let output = support::bounded_hew_command(
            ["build", "one.hew", "-o", destination],
            dir,
            "invalid output path",
        );
        assert_eq!(
            output.status.code(),
            Some(5),
            "{}",
            describe_output(&output)
        );
        let error = String::from_utf8_lossy(&output.stderr);
        assert!(
            error.contains("E_FILE_ACCESS") && error.contains(destination),
            "{error}"
        );
        assert!(
            error.lines().next().unwrap().contains(cause)
                && error.contains("help:")
                && error.contains("-o"),
            "{error}"
        );
    }
    std::fs::set_permissions(&file, writable).unwrap();
    assert_eq!(std::fs::read(&file).unwrap(), b"keep");
    assert_eq!(std::fs::read(dir.join("blocked")).unwrap(), b"keep");
    assert!(dir.join("folder").is_dir());
    assert_no_build_directory_left(dir);
}

#[test]
fn build_creates_missing_output_directories() {
    let directory = support::tempdir();
    let dir = directory.path();
    write_one_and_two(dir);
    build_in(
        dir,
        &["build", "one.hew", "--emit-obj", "-o", "out/nested/app.o"],
    );
    assert!(dir.join("out/nested/app.o").is_file());
    assert_no_build_directory_left(&dir.join("out/nested"));
}

/// A build that fails leaves no output directory that it made itself.
#[test]
fn a_failed_build_leaves_no_output_directory_behind() {
    let directory = support::tempdir();
    let dir = directory.path();
    std::fs::write(
        dir.join("bad.hew"),
        "fn main() { let x: i64 = \"text\"; }\n",
    )
    .unwrap();
    let output = support::bounded_hew_command(
        ["build", "bad.hew", "-o", "out/nested/bad"],
        dir,
        "failed build",
    );
    assert!(!output.status.success(), "{}", describe_output(&output));
    assert!(!dir.join("out").exists(), "{}", describe_output(&output));
}
