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
#endif
