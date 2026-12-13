/// Whether this target supports the pooled stack and poll-slot ABI.
/// Both Cargo's runtime build and LLVM lowering use the target triple.
/// Apple and FreeBSD LLVM triples can include an OS version.
#[must_use]
pub fn stackful_polls(triple: &str) -> bool {
    let mut parts = triple.split('-');
    matches!(parts.next(), Some("x86_64" | "aarch64" | "arm64"))
        && parts.any(|part| {
            part.starts_with("linux")
                || part.starts_with("darwin")
                || part.starts_with("macos")
                || part.starts_with("freebsd")
        })
}

#[test]
fn stack_switch_support_matches_the_native_targets() {
    for triple in [
        "x86_64-unknown-linux-gnu",
        "aarch64-unknown-linux-musl",
        "arm64-apple-macosx13.0.0",
        "aarch64-apple-darwin",
        "x86_64-unknown-freebsd15.1",
    ] {
        assert!(stackful_polls(triple), "{triple}");
    }
    for triple in [
        "x86_64-pc-windows-msvc",
        "riscv64gc-unknown-linux-gnu",
        "wasm32-wasip1",
    ] {
        assert!(!stackful_polls(triple), "{triple}");
    }
}
