use std::path::Path;

use hew_compile::{
    run_file_frontend_to_typecheck, FrontendDiagnosticKind, FrontendOptions, Session,
};
use hew_sir::{SemTerminator, SuspendKind};
use hew_types::check::effects::SuspensionEffect;
use hew_types::runtime_call::{AsyncIoOp, SemaphoreOp, TcpOp};
use hew_types::{CallTarget, MethodCallRewrite, RuntimeCallFamily};

const SOURCE: &str = r#"
import std.fs;
import std.net;

fn files(path: string, bytes: bytes) {
    let _ = fs.read(path);
    let _ = fs.read_bytes(path);
    let _ = fs.write(path, "text");
    let _ = fs.write(path, bytes);
    let _ = fs.exists(path);
}
fn sockets(listener: net.Listener, conn: net.Connection, bytes: bytes) {
    let _ = listener.accept();
    let _ = conn.recv();
    let _ = conn.send(bytes);
}
fn main() {}
"#;

#[test]
fn canonical_io_wrappers_propagate_checked_native_operation_effects() {
    let directory = tempfile::tempdir().unwrap();
    let input = directory.path().join("main.hew");
    std::fs::write(&input, SOURCE).unwrap();
    let options = FrontendOptions {
        module_search_paths: Some(vec![Path::new(env!("CARGO_MANIFEST_DIR"))
            .ancestors()
            .nth(2)
            .unwrap()
            .to_path_buf()]),
        project_dir: Some(directory.path().to_path_buf()),
        ..FrontendOptions::default()
    };
    let state = run_file_frontend_to_typecheck(input.to_str().unwrap(), &options)
        .unwrap_or_else(|error| panic!("{error:#?}"));
    let output = state.typecheck_result.tco.expect("checked source output");
    // Connection.recv borrows a typed read stream and suspends on its receive.
    // The raw TcpRead operation returns bytes and cannot carry an IoError.
    let effects = &output.suspension_effects;
    let read = output
        .direct_call_targets
        .iter()
        .find_map(|(site, target)| {
            (*target == CallTarget::Runtime(RuntimeCallFamily::Tcp(TcpOp::ReadStream)))
                .then(|| &effects.call_owners[site])
        })
        .expect("missing typed TCP read");
    assert!(
        output.method_call_rewrites.iter().any(|(site, rewrite)| {
            matches!(
                rewrite,
                MethodCallRewrite::RewriteToFunction {
                    target: CallTarget::Runtime(RuntimeCallFamily::StreamNextLayout),
                    ..
                }
            ) && effects.call_owners.get(site) == Some(read)
                && effects.calls.get(site) == Some(&SuspensionEffect::MaySuspend)
        }),
        "missing suspending receive in the TCP read wrapper"
    );
    assert!(output.direct_call_targets.values().any(|target| {
        *target == CallTarget::Runtime(RuntimeCallFamily::AsyncIo(AsyncIoOp::TcpAccept))
    }));
    // File operations are `#[offload]` externs, not native I/O operations.
    assert!(output.direct_call_targets.values().any(|target| matches!(
        target,
        CallTarget::Extern { declaration, .. } if output.extern_contracts.is_offload(*declaration)
    )));
    for call in [
        "fs.exists(path)",
        "fs.read(path)",
        "fs.read_bytes(path)",
        "fs.write(path, \"text\")",
        "fs.write(path, bytes)",
        "listener.accept()",
        "conn.recv()",
        "conn.send(bytes)",
    ] {
        let start = SOURCE.find(call).unwrap();
        assert!(
            output
                .suspension_effects
                .calls
                .iter()
                .any(|(key, effect)| key.module_idx == 0
                    && key.start == start
                    && *effect == SuspensionEffect::MaySuspend),
            "missing checked effect: {call}"
        );
    }
    // A plain call suspends on its own, so `await` on it is refused.
    let awaited = SOURCE.replace("fs.read(path)", "await fs.read(path)");
    std::fs::write(&input, &awaited).unwrap();
    let start = awaited.find("fs.read(path)").unwrap();
    let diagnostics = match run_file_frontend_to_typecheck(input.to_str().unwrap(), &options) {
        Ok(state) => state.diagnostics,
        Err(failure) => failure.diagnostics,
    };
    assert!(
        diagnostics.iter().any(|diagnostic| {
            matches!(&diagnostic.kind, FrontendDiagnosticKind::Type(error)
            if error.severity == hew_types::error::Severity::Error
                && error.kind == hew_types::error::TypeErrorKind::InvalidAwait
                && error.span == (start..start + "fs.read(path)".len()))
        }),
        "missing redundant await refusal: {diagnostics:#?}"
    );
}

#[test]
fn raw_tcp_read_still_records_the_native_read_and_suspends() {
    let directory = tempfile::tempdir().unwrap();
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .unwrap();
    let mut documents = hew_compile::SourceSet::new();
    // Exercise the raw ABI in its declaring module without making it part of
    // the public typed wrapper.
    let mut net = include_str!("../../../std/net/net.hew").to_owned();
    net.push_str(
        r#"
extern "C" { fn hew_tcp_read(conn: Connection) -> bytes; }
pub fn raw_read(conn: Connection) -> bytes { unsafe { hew_tcp_read(conn) } }
"#,
    );
    documents.insert(root.join("std/net/net.hew"), net);
    let input = directory.path().join("main.hew");
    std::fs::write(&input, "import std.net; fn main() {}").unwrap();
    let options = FrontendOptions {
        module_search_paths: Some(vec![root.to_path_buf()]),
        documents,
        project_dir: Some(directory.path().to_path_buf()),
        ..FrontendOptions::default()
    };
    let state = run_file_frontend_to_typecheck(input.to_str().unwrap(), &options)
        .unwrap_or_else(|error| panic!("{error:#?}"));
    let output = state.typecheck_result.tco.expect("checked source output");
    assert!(output.direct_call_targets.iter().any(|(site, target)| {
        *target == CallTarget::Runtime(RuntimeCallFamily::AsyncIo(AsyncIoOp::TcpRead))
            && output.suspension_effects.calls.get(site) == Some(&SuspensionEffect::MaySuspend)
    }));
}

#[test]
fn http_accept_and_semaphore_calls_lower_to_resumable_operations() {
    let directory = tempfile::tempdir().unwrap();
    let input = directory.path().join("main.hew");
    std::fs::write(
        &input,
        r"
import std.net.http.server as http;
import std.semaphore;

pub fn accept(server: http.Server) {
    let _ = server.accept();
}

pub fn acquire(sem: semaphore.Semaphore) -> bool {
    sem.acquire();
    sem.acquire_timeout(1ms)
}

fn main() {}
",
    )
    .unwrap();
    let options = FrontendOptions {
        module_search_paths: Some(vec![Path::new(env!("CARGO_MANIFEST_DIR"))
            .ancestors()
            .nth(2)
            .unwrap()
            .to_path_buf()]),
        project_dir: Some(directory.path().to_path_buf()),
        ..FrontendOptions::default()
    };
    let state = run_file_frontend_to_typecheck(input.to_str().unwrap(), &options)
        .unwrap_or_else(|error| panic!("{error:#?}"));
    let output = state.typecheck_result.tco.expect("checked source output");
    let lowered = Session::from_frontend_options(&options)
        .lower_program(&state.program, &output)
        .unwrap_or_else(|error| panic!("{error:#?}"));
    let suspends = |expected| {
        lowered.semantics().module.functions.iter().any(|function| {
            function.blocks.iter().any(|block|
                matches!(block.terminator, SemTerminator::Suspend { kind, .. } if kind == expected))
        })
    };
    for kind in [
        SuspendKind::NativeIo {
            operation: AsyncIoOp::HttpAccept,
        },
        SuspendKind::SemaphoreAcquire {
            operation: SemaphoreOp::Acquire,
        },
        SuspendKind::SemaphoreAcquire {
            operation: SemaphoreOp::AcquireTimeout,
        },
    ] {
        assert!(suspends(kind), "missing SIR suspension {kind:?}");
    }
}

#[test]
fn semaphore_timeout_resumes_with_bool_for_an_i32_extern() {
    let directory = tempfile::tempdir().unwrap();
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .unwrap();
    let mut documents = hew_compile::SourceSet::new();
    let semaphore = include_str!("../../../std/semaphore.hew").replace(
        "hew_semaphore_acquire_timeout(sem: SemaphoreHandle, timeout_ms: i64) -> bool;",
        "hew_semaphore_acquire_timeout(sem: SemaphoreHandle, timeout_ms: i64) -> i32;",
    );
    let call = "hew_semaphore_acquire_timeout(self.handle, wait_ms as i64)";
    let semaphore = semaphore.replace(&format!("{call}\n"), &format!("{call} != 0\n"));
    documents.insert(root.join("std/semaphore.hew"), semaphore);

    let input = directory.path().join("main.hew");
    std::fs::write(
        &input,
        r"
import std.semaphore;
pub fn acquire(sem: semaphore.Semaphore) -> bool {
    sem.acquire_timeout(1ms)
}
fn main() {}
",
    )
    .unwrap();
    let options = FrontendOptions {
        module_search_paths: Some(vec![root.to_path_buf()]),
        documents,
        project_dir: Some(directory.path().to_path_buf()),
        ..FrontendOptions::default()
    };
    let state = run_file_frontend_to_typecheck(input.to_str().unwrap(), &options)
        .unwrap_or_else(|error| panic!("{error:#?}"));
    let output = state.typecheck_result.tco.expect("checked source output");
    assert!(output.direct_call_targets.iter().any(|(site, target)| {
        *target == CallTarget::Runtime(RuntimeCallFamily::Semaphore(SemaphoreOp::AcquireTimeout))
            && output.expr_types.get(site) == Some(&hew_types::Ty::I32)
    }));
    let lowered = Session::from_frontend_options(&options)
        .lower_program(&state.program, &output)
        .unwrap_or_else(|error| panic!("{error:#?}"));
    assert!(lowered.semantics().module.functions.iter().any(|function| {
        function.blocks.iter().any(|block| {
            matches!(&block.terminator,
                SemTerminator::Suspend {
                    kind: SuspendKind::SemaphoreAcquire { operation: SemaphoreOp::AcquireTimeout },
                    result: hew_sir::CallResult::Value(value),
                    ..
                } if value.ty == hew_types::ResolvedTy::Bool)
        })
    }));
}
