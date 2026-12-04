#![cfg(not(target_arch = "wasm32"))]

#[test]
fn resume_destroy() {
    hew_runtime_protocol_verification::verify_executor(Some("resume_destroy"));
}

#[test]
fn two_resumes() {
    hew_runtime_protocol_verification::verify_executor(Some("two_resumes"));
}

#[test]
fn semaphore_abandonment() {
    hew_runtime_protocol_verification::semaphore_abandonment();
}

#[test]
fn semaphore_blocking_acquire_release_cancel() {
    hew_runtime_protocol_verification::semaphore_blocking_acquire_release_cancel();
}

#[test]
fn executor_park_wake() {
    hew_runtime_protocol_verification::park_wake();
}

#[test]
fn channel_send_close_recv() {
    hew_runtime_protocol_verification::channel_send_close_recv();
}
