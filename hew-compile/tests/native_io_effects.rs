use std::path::Path;

use hew_compile::{
    run_file_frontend_to_typecheck, FrontendDiagnosticKind, FrontendOptions, Session,
};
use hew_sir::{SemTerminator, SuspendKind};
use hew_types::check::effects::SuspensionEffect;
use hew_types::runtime_call::{AsyncIoOp, SemaphoreOp};
use hew_types::{CallTarget, RuntimeCallFamily};

const SOURCE: &str = r#"
import std.fs;
import std.net;

fn files(path: string, bytes: bytes) {
    let _ = fs.read(path);
    let _ = fs.read_bytes(path);
    let _ = fs.write(path, "text");
    let _ = fs.write_bytes(path, bytes);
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
            .parent()
            .unwrap()
            .to_path_buf()]),
        project_dir: Some(directory.path().to_path_buf()),
        ..FrontendOptions::default()
    };
    let state = run_file_frontend_to_typecheck(input.to_str().unwrap(), &options)
        .unwrap_or_else(|error| panic!("{error:#?}"));
    let output = state.typecheck_result.tco.expect("checked source output");
    for op in [AsyncIoOp::TcpRead, AsyncIoOp::TcpAccept] {
        assert!(
            output
                .direct_call_targets
                .values()
                .any(|target| *target == CallTarget::Runtime(RuntimeCallFamily::AsyncIo(op))),
            "missing {op:?}"
        );
    }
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
        "fs.write_bytes(path, bytes)",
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
                && error.kind == hew_types::error::TypeErrorKind::InvalidOperation
                && error.span == (start..start + "fs.read(path)".len()))
        }),
        "missing redundant await refusal: {diagnostics:#?}"
    );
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
            .parent()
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
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    let mut documents = hew_compile::SourceSet::new();
    let semaphore = include_str!("../../std/semaphore.hew").replace(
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
