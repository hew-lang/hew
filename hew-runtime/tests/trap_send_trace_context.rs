//! A system message sent from a trap carries no trace context; an ordinary
//! external send under the same conditions starts a sampled trace.

#![allow(
    clippy::undocumented_unsafe_blocks,
    reason = "Integration test — mailbox FFI is inherently raw"
)]

#[path = "common/testkit.rs"]
mod testkit;

use hew_runtime::deterministic::hew_deterministic_reset;
use hew_runtime::mailbox::{
    hew_mailbox_free, hew_mailbox_new, hew_mailbox_send, hew_mailbox_send_sys,
    hew_mailbox_try_recv, hew_mailbox_try_recv_sys, hew_msg_node_free,
};
use hew_runtime::mailbox_header::HewSysMsg;
use hew_runtime::tracing::{hew_trace_enable, hew_trace_reset};
use testkit::ensure_scheduler;

/// Global lock — these tests share mutable global state (the trace
/// ring buffer).
static TEST_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());

/// A crash is reported while the crashing actor's execution context is already
/// torn down, so nothing may start a trace there: a system message sent
/// without an installed context carries none. This thread has no context
/// either.
///
/// The contrast assertion shows a normal `hew_mailbox_send` under identical
/// conditions still starts a sampled trace.
#[test]
fn trap_originated_system_send_carries_zero_context_at_send_time() {
    let _guard = TEST_LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    ensure_scheduler();
    hew_deterministic_reset();

    // Tracing ON, ring cleared — and crucially NO execution context installed on
    // this thread, mirroring the post-teardown trap signal context.
    hew_trace_reset();
    hew_trace_enable(1);

    // SAFETY: mailbox FFI; nodes are freed before the mailbox.
    unsafe {
        let mb = hew_mailbox_new();
        assert!(!mb.is_null(), "mailbox allocation failed");

        let sys_val: i32 = 7;
        // The exact FFI seam the trap path drives.
        hew_mailbox_send_sys(
            mb,
            HewSysMsg::Exit.as_i32(),
            (&raw const sys_val).cast_mut().cast(),
            std::mem::size_of::<i32>(),
        );

        let sys_node = hew_mailbox_try_recv_sys(mb);
        assert!(!sys_node.is_null(), "system message must enqueue");
        let sys_ctx = (*sys_node).trace_context;
        assert_eq!(
            (
                sys_ctx.trace_id_hi,
                sys_ctx.trace_id_lo,
                sys_ctx.span_id,
                sys_ctx.parent_span_id,
                sys_ctx.flags
            ),
            (0, 0, 0, 0, 0),
            "a system message sent without a context must carry no trace; got {sys_ctx:?}"
        );
        hew_msg_node_free(sys_node);

        // Contrast: a normal external user send under the SAME no-context,
        // tracing-on conditions DOES mint a sampled root — the S3 external-send
        // seam is preserved, not disabled.
        let user_val: i32 = 11;
        let rc = hew_mailbox_send(
            mb,
            1,
            (&raw const user_val).cast_mut().cast(),
            std::mem::size_of::<i32>(),
        );
        assert_eq!(rc, 0, "user send should enqueue");
        let user_node = hew_mailbox_try_recv(mb);
        assert!(!user_node.is_null(), "user message must enqueue");
        let user_ctx = (*user_node).trace_context;
        assert!(
            user_ctx.trace_id_hi != 0 || user_ctx.trace_id_lo != 0,
            "external user send must MINT a sampled trace root (S3 external-send seam intact); \
             got {user_ctx:?}"
        );
        assert_eq!(
            user_ctx.flags & 1,
            1,
            "external-send minted root must be sampled; got flags={}",
            user_ctx.flags
        );
        hew_msg_node_free(user_node);

        hew_mailbox_free(mb);
    }

    hew_trace_enable(0);
    hew_trace_reset();
    hew_deterministic_reset();
}
