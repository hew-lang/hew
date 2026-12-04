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
