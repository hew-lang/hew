/* The stack limit read by the entry check of every Hew function
 * (HEW-SPEC-2026 §2.2). One slot per thread, shared by every image the
 * thread runs, so the runtime can retarget it when a thread changes stacks.
 * It starts at the all-ones sentinel: no frame lies above it, so each
 * thread's first check reaches `hew_stack_check`, which installs the limit.
 * Stable Rust cannot define an exported thread-local, hence this file. */

#if !defined(__wasm__)
typedef __UINTPTR_TYPE__ hew_word;

#if defined(_MSC_VER)
__declspec(thread) hew_word hew_stack_limit = (hew_word)-1;
#else
__thread hew_word hew_stack_limit = (hew_word)-1;
#endif

/* The calling thread's slot. */
hew_word *hew_stack_limit_slot(void) { return &hew_stack_limit; }

/* The poll state of the turn running on this thread. A poll in an ordinary
 * function counts `budget` down and calls `hew_stackful_poll` when it runs
 * out. `suppressed` counts the deferred regions of ordinary functions that
 * are open, in which a poll neither parks nor cancels. `state` is the
 * innermost resumable invocation running, whose cancellation and deferred
 * regions also apply to the ordinary functions it calls. The runtime saves
 * all three when it parks a turn and restores them when it resumes it. */
struct hew_poll {
    int budget;
    unsigned suppressed;
    void *state;
};

#ifndef HEW_SAFEPOINT_BUDGET
#error "HEW_SAFEPOINT_BUDGET must be supplied by runtime/hew-runtime/build.rs"
#endif

#if defined(_MSC_VER)
__declspec(thread) struct hew_poll hew_poll = {HEW_SAFEPOINT_BUDGET, 0, 0};
#else
__thread struct hew_poll hew_poll = {HEW_SAFEPOINT_BUDGET, 0, 0};
#endif

/* The calling thread's poll state. */
struct hew_poll *hew_poll_slots(void) { return &hew_poll; }
#endif
