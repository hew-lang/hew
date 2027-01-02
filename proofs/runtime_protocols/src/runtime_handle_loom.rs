//! Race balanced owner acquisitions and releases through the host ABI.

use std::sync::atomic::Ordering;

use loom::thread;

#[path = "../../../runtime/hew-runtime/src/runtime_handle.rs"]
mod runtime_handle;

// The scheduler callbacks observe the installed resource. Their activity
// counter spans shutdown and cleanup, just as detaching the runtime ends the
// real teardown body. No callback serializes callers.
mod scheduler {
    use super::Ordering;
    use loom::sync::atomic::{AtomicBool, AtomicUsize};

    loom::lazy_static! {
        pub(super) static ref INSTALLED: AtomicBool = AtomicBool::new(false);
        pub(super) static ref ACTIVE: AtomicUsize = AtomicUsize::new(0);
        pub(super) static ref OVERLAPPED: AtomicBool = AtomicBool::new(false);
        pub(super) static ref DOUBLE_TEARDOWN: AtomicBool = AtomicBool::new(false);
        pub(super) static ref TEARDOWNS: AtomicUsize = AtomicUsize::new(0);
    }

    fn enter() {
        if ACTIVE.fetch_add(1, Ordering::Relaxed) != 0 {
            OVERLAPPED.store(true, Ordering::Relaxed);
        }
    }

    pub(super) fn hew_sched_init() -> i32 {
        enter();
        INSTALLED.store(true, Ordering::Relaxed);
        ACTIVE.fetch_sub(1, Ordering::Relaxed);
        0
    }

    pub(super) fn hew_sched_shutdown() {
        enter();
    }

    pub(super) fn hew_runtime_cleanup() {
        if !INSTALLED.swap(false, Ordering::Relaxed) {
            DOUBLE_TEARDOWN.store(true, Ordering::Relaxed);
        }
        TEARDOWNS.fetch_add(1, Ordering::Relaxed);
        ACTIVE.fetch_sub(1, Ordering::Relaxed);
    }
}

pub fn runtime_handle_revive_release() {
    crate::loom_model(Some(2)).check(|| {
        fn own_then_release() {
            let handle = runtime_handle::hew_runtime_new();
            assert!(
                scheduler::INSTALLED.load(Ordering::Relaxed),
                "live owner lost its runtime"
            );
            // SAFETY: release this thread's single owner exactly once.
            unsafe { runtime_handle::hew_runtime_release(handle) };
        }

        let worker = thread::spawn(own_then_release);
        own_then_release();
        worker.join().unwrap();

        assert_eq!(runtime_handle::owner_count(), 0);
        assert_eq!(scheduler::ACTIVE.load(Ordering::Relaxed), 0);
        assert!(
            !scheduler::OVERLAPPED.load(Ordering::Relaxed),
            "runtime lifecycle callbacks overlapped"
        );
        assert!(
            !scheduler::DOUBLE_TEARDOWN.load(Ordering::Relaxed),
            "runtime detached twice"
        );
        assert!(
            !scheduler::INSTALLED.load(Ordering::Relaxed),
            "last release left the runtime installed"
        );
        assert!((1..=2).contains(&scheduler::TEARDOWNS.load(Ordering::Relaxed)));
    });
}
