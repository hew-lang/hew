//! Isolated low-level nodes always default to TCP. Launch the test in a
//! child process so neither scheduler nor test threads race environment writes.

#![cfg(not(target_family = "wasm"))]

use hew_runtime::hew_node::{hew_node_free, hew_node_new, hew_node_start};

#[test]
fn low_level_default_ignores_stale_transport_settings() {
    const TEST: &str = "low_level_default_ignores_stale_transport_settings";
    if std::env::var("HEW_DEATH_TEST").as_deref() != Ok(TEST) {
        for stale in ["quic-mesh", "bogus"] {
            let output = std::process::Command::new(std::env::current_exe().unwrap())
                .args(["--exact", TEST, "--nocapture"])
                .env("HEW_WORKERS", "1")
                .env("HEW_DEATH_TEST", TEST)
                .env("HEW_TRANSPORT", stale)
                .output()
                .unwrap();
            assert!(output.status.success(), "stale {stale}: {output:?}");
            assert!(String::from_utf8_lossy(&output.stdout).contains("started TCP"));
        }
        return;
    }

    let stale = std::env::var_os("HEW_TRANSPORT");
    hew_runtime::scheduler::hew_sched_init();
    // SAFETY: this process owns the fresh node and its static bind string.
    unsafe {
        let node = hew_node_new(601, c"127.0.0.1:0".as_ptr());
        assert!(!node.is_null());
        assert_eq!(hew_node_start(node), 0);
        assert!(!(*node).transport.is_null());
        #[cfg(feature = "quic")]
        assert!(!hew_runtime::quic_mesh::hew_transport_is_quic_mesh(
            (*node).transport
        ));
        hew_node_free(node);
    }
    assert_eq!(std::env::var_os("HEW_TRANSPORT"), stale);
    println!("started TCP");
}
