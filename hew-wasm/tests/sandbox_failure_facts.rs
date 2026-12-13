//! Browser packages retain the descriptors needed on failure paths.

#[test]
fn actor_call_retains_failure_declaration_facts() {
    let source = "actor Worker { receive fn run() -> i64 { 1 } } fn main() { let w = spawn Worker; let _ = w.run(); }";
    let output = hew_wasm::sandbox::compile_to_sandbox_bytecode(source, Some("sandbox-vm-export"))
        .expect("compile source");
    let Some(package) = output.bytecode else {
        panic!("{:?}", output.diagnostics);
    };
    let info = package
        .aggregates
        .iter()
        .find(|shape| shape.name.ends_with("CrashInfo"))
        .expect("the actor error retains its checked CrashInfo shape");
    assert!(package.managed_types.iter().any(|managed| matches!(
        &managed.layout,
        hew_wasm::sandbox::package::ManagedLayout::Aggregate { shape: Some(id), .. } if *id == info.id
    )), "managed layout names the same checked CrashInfo shape");
}

#[test]
fn failed_open_keeps_the_unread_stream_payload() {
    use hew_wasm::sandbox::package::{ManagedLayout, ManagedProvider};

    let source =
        include_str!("../../tests/vertical-slice/accept/stream_last_error_drops_cleanly.hew");
    let output = hew_wasm::sandbox::compile_to_sandbox_bytecode(source, Some("sandbox-vm-export"))
        .expect("emit the file error path without a read operation");
    let package = output
        .bytecode
        .unwrap_or_else(|| panic!("{:?}", output.diagnostics));
    let descriptors = &package.managed_types;
    assert!(descriptors.iter().any(|entry| {
        let ManagedLayout::Provider { provider: ManagedProvider::Stream, children, .. } = &entry.layout else {
            return false;
        };
        matches!(children.as_slice(), [id] if descriptors.iter().any(|child| child.id == *id && matches!(child.layout, ManagedLayout::Bytes)))
    }));
}
