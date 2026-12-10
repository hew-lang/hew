//! Stack pool and context switch for x86-64 and `AArch64` Unix targets.

use std::cell::RefCell;
use std::mem::MaybeUninit;
use std::panic::{self, AssertUnwindSafe};
use std::ptr;

use crate::signal::stack::{self as thread_stack, StackBounds};
use crate::stack_limit::{self, SavedLimits};

/// Usable bytes of each pooled stack: the same depth a scheduler worker's own
/// stack offers, so HEW-SPEC-2026 §2.2's call-depth floor holds on either.
pub(crate) const STACK_BYTES: usize = crate::stack_limit::HEW_STACK_BYTES;

/// Pooled stacks a thread keeps for reuse. A thread needs one per level of
/// nesting; more than this are unmapped when released.
const POOL_DEPTH: usize = 4;

fn page_size() -> usize {
    // SAFETY: sysconf has no preconditions.
    let size = unsafe { libc::sysconf(libc::_SC_PAGESIZE) };
    usize::try_from(size)
        .ok()
        .filter(|size| *size > 0)
        .unwrap_or(4096)
}

/// One mapped stack: a guard page at `base`, usable memory above it.
struct Stack {
    base: *mut u8,
    guard: usize,
}

impl Stack {
    fn map() -> Self {
        let guard = page_size();
        let len = STACK_BYTES + guard;
        #[cfg(target_os = "linux")]
        let flags = libc::MAP_PRIVATE | libc::MAP_ANONYMOUS | libc::MAP_NORESERVE | libc::MAP_STACK;
        // FreeBSD's MAP_STACK makes a grow-down region with its own guard
        // rules, so other systems take a plain anonymous mapping.
        #[cfg(not(target_os = "linux"))]
        let flags = libc::MAP_PRIVATE | libc::MAP_ANON;
        // SAFETY: an anonymous private mapping with no address hint.
        let base = unsafe {
            libc::mmap(
                ptr::null_mut(),
                len,
                libc::PROT_READ | libc::PROT_WRITE,
                flags,
                -1,
                0,
            )
        };
        // Running Hew code without a stack is impossible, and an unguarded
        // stack could overflow into another mapping: both are fatal.
        if base == libc::MAP_FAILED {
            std::process::abort();
        }
        // SAFETY: the guard page is the first page of the mapping just made.
        if unsafe { libc::mprotect(base, guard, libc::PROT_NONE) } != 0 {
            std::process::abort();
        }
        Self {
            base: base.cast(),
            guard,
        }
    }

    /// Lowest usable address.
    fn low(&self) -> usize {
        self.base as usize + self.guard
    }

    /// One past the highest usable address, 16-byte aligned.
    fn high(&self) -> usize {
        self.low() + STACK_BYTES
    }

    fn bounds(&self) -> StackBounds {
        StackBounds {
            low: self.low(),
            high: self.high(),
            guard: self.guard,
        }
    }
}

impl Drop for Stack {
    fn drop(&mut self) {
        // SAFETY: `base` is this stack's whole mapping, and no frame lives on
        // a stack that has been released to the pool.
        unsafe { libc::munmap(self.base.cast(), STACK_BYTES + self.guard) };
    }
}

thread_local! {
    static POOL: RefCell<Vec<Stack>> = const { RefCell::new(Vec::new()) };
}

fn take() -> Stack {
    POOL.with(|pool| pool.borrow_mut().pop())
        .unwrap_or_else(Stack::map)
}

fn give(stack: Stack) {
    POOL.with(|pool| {
        let mut pool = pool.borrow_mut();
        if pool.len() < POOL_DEPTH {
            pool.push(stack);
        }
    });
}

// ── Context switch ─────────────────────────────────────────────────────────
//
// `hew_fiber_switch(save, to)` pushes the callee-saved state of the calling
// ABI, stores the stack pointer in `*save`, loads `to` and pops the state
// found there. A fresh stack is laid out so that its first switch "returns"
// into `hew_fiber_trampoline`, which calls `entry(arg)`. The trampoline marks
// its return address undefined, so unwinders and fault-frame capture stop at
// the base of a pooled stack.

#[cfg(all(target_arch = "x86_64", target_vendor = "apple"))]
macro_rules! sym {
    ($name:literal) => {
        concat!("_", $name)
    };
}
#[cfg(all(target_arch = "aarch64", target_vendor = "apple"))]
macro_rules! sym {
    ($name:literal) => {
        concat!("_", $name)
    };
}
#[cfg(not(target_vendor = "apple"))]
macro_rules! sym {
    ($name:literal) => {
        $name
    };
}

#[cfg(target_arch = "x86_64")]
std::arch::global_asm!(
    ".text",
    ".p2align 4",
    concat!(".globl ", sym!("hew_fiber_switch")),
    concat!(sym!("hew_fiber_switch"), ":"),
    ".cfi_startproc",
    "push rbp",
    "push rbx",
    "push r12",
    "push r13",
    "push r14",
    "push r15",
    "sub rsp, 8",
    "stmxcsr [rsp]",
    "fnstcw [rsp + 4]",
    "mov [rdi], rsp",
    "mov rsp, rsi",
    "ldmxcsr [rsp]",
    "fldcw [rsp + 4]",
    "add rsp, 8",
    "pop r15",
    "pop r14",
    "pop r13",
    "pop r12",
    "pop rbx",
    "pop rbp",
    "ret",
    ".cfi_endproc",
    ".p2align 4",
    concat!(".globl ", sym!("hew_fiber_trampoline")),
    concat!(sym!("hew_fiber_trampoline"), ":"),
    ".cfi_startproc",
    ".cfi_undefined rip",
    "mov rdi, r12",
    "call r13",
    "ud2",
    ".cfi_endproc",
);

#[cfg(target_arch = "aarch64")]
std::arch::global_asm!(
    ".text",
    ".p2align 4",
    concat!(".globl ", sym!("hew_fiber_switch")),
    concat!(sym!("hew_fiber_switch"), ":"),
    ".cfi_startproc",
    "sub sp, sp, #160",
    "stp x19, x20, [sp, #0]",
    "stp x21, x22, [sp, #16]",
    "stp x23, x24, [sp, #32]",
    "stp x25, x26, [sp, #48]",
    "stp x27, x28, [sp, #64]",
    "stp x29, x30, [sp, #80]",
    "stp d8, d9, [sp, #96]",
    "stp d10, d11, [sp, #112]",
    "stp d12, d13, [sp, #128]",
    "stp d14, d15, [sp, #144]",
    "mov x2, sp",
    "str x2, [x0]",
    "mov sp, x1",
    "ldp x19, x20, [sp, #0]",
    "ldp x21, x22, [sp, #16]",
    "ldp x23, x24, [sp, #32]",
    "ldp x25, x26, [sp, #48]",
    "ldp x27, x28, [sp, #64]",
    "ldp x29, x30, [sp, #80]",
    "ldp d8, d9, [sp, #96]",
    "ldp d10, d11, [sp, #112]",
    "ldp d12, d13, [sp, #128]",
    "ldp d14, d15, [sp, #144]",
    "add sp, sp, #160",
    "ret",
    ".cfi_endproc",
    ".p2align 4",
    concat!(".globl ", sym!("hew_fiber_trampoline")),
    concat!(sym!("hew_fiber_trampoline"), ":"),
    ".cfi_startproc",
    ".cfi_undefined x30",
    "mov x0, x19",
    "blr x20",
    "brk #1",
    ".cfi_endproc",
);

extern "C" {
    fn hew_fiber_switch(save: *mut *mut u8, to: *mut u8);
    fn hew_fiber_trampoline();
}

type Entry = unsafe extern "C" fn(*mut u8) -> !;

/// Lay out a fresh stack so that switching to the returned pointer calls
/// `entry(arg)` from the trampoline.
///
/// # Safety
/// `top` is the 16-byte-aligned top of a writable stack with room for the
/// initial frame.
unsafe fn prepare(top: usize, entry: Entry, arg: *mut u8) -> *mut u8 {
    let trampoline = hew_fiber_trampoline as *const () as usize;
    #[cfg(target_arch = "x86_64")]
    {
        // Word slots below `top`, highest first: a zero return address the
        // trampoline's CFI reads as the end of the stack (16-byte aligned so
        // the trampoline's call enters `entry` with the ABI's alignment), the
        // trampoline as the switch's return address, rbp, rbx, r12 = arg,
        // r13 = entry, r14, r15, then MXCSR and the x87 control word.
        let words: [usize; 10] = [
            0,
            0,
            trampoline,
            0,
            0,
            arg as usize,
            entry as usize,
            0,
            0,
            0x037F_usize << 32 | 0x1F80,
        ];
        let sp = (top - words.len() * 8) as *mut usize;
        for (index, word) in words.iter().rev().enumerate() {
            // SAFETY: every slot lies within the caller's writable stack.
            unsafe { sp.add(index).write(*word) };
        }
        sp.cast()
    }
    #[cfg(target_arch = "aarch64")]
    {
        // The switch's 160-byte save area: x19 = arg, x20 = entry, x29 = 0
        // (no caller frame), x30 = the trampoline; everything else zero.
        let sp = (top - 160) as *mut usize;
        for index in 0..20 {
            let word = match index {
                0 => arg as usize,
                1 => entry as usize,
                11 => trampoline,
                _ => 0,
            };
            // SAFETY: every slot lies within the caller's writable stack.
            unsafe { sp.add(index).write(word) };
        }
        sp.cast()
    }
}

/// State shared between [`on_pooled_stack`] and the code it runs.
struct Run<F, R> {
    body: Option<F>,
    result: MaybeUninit<std::thread::Result<R>>,
    back: *mut u8,
}

unsafe extern "C" fn enter<F: FnOnce() -> R, R>(arg: *mut u8) -> ! {
    // SAFETY: `arg` is the `Run` that `on_pooled_stack` keeps alive until
    // this function switches back for the last time.
    let run = unsafe { &mut *arg.cast::<Run<F, R>>() };
    sanitizer::arrived();
    let body = run.body.take().expect("a pooled stack runs its body once");
    run.result
        .write(panic::catch_unwind(AssertUnwindSafe(body)));
    sanitizer::leave_for_good();
    let mut abandoned = ptr::null_mut();
    // SAFETY: `back` is the suspended caller's stack pointer. Nothing on this
    // stack is used after the switch; the stack returns to the pool.
    unsafe { hew_fiber_switch(&raw mut abandoned, run.back) };
    // Nothing switches back to a finished stack.
    std::process::abort();
}

/// Run `body` on a pooled stack and return its result.
///
/// A panic in `body` is caught on the pooled stack and resumed here, so it
/// unwinds through the caller's frames as if `body` had run in place.
pub(crate) fn on_pooled_stack<F: FnOnce() -> R, R>(body: F) -> R {
    let stack = take();
    let mut run = Run {
        body: Some(body),
        result: MaybeUninit::uninit(),
        back: ptr::null_mut(),
    };
    let entry: Entry = enter::<F, R>;
    // SAFETY: `high()` is the 16-byte-aligned top of the stack just taken.
    let start = unsafe { prepare(stack.high(), entry, (&raw mut run).cast()) };
    let saved = Handoff::enter(&stack);
    sanitizer::enter(&stack);
    // SAFETY: `start` is a prepared stack. The entry function switches back
    // to `run.back` exactly once, after storing the result.
    unsafe { hew_fiber_switch(&raw mut run.back, start) };
    sanitizer::returned();
    saved.leave();
    give(stack);
    // SAFETY: the entry function wrote the result before switching back.
    match unsafe { run.result.assume_init() } {
        Ok(value) => value,
        Err(payload) => panic::resume_unwind(payload),
    }
}

/// The thread's stack bookkeeping saved while it runs on a pooled stack.
struct Handoff {
    limits: SavedLimits,
    bounds: StackBounds,
}

impl Handoff {
    fn enter(stack: &Stack) -> Self {
        Self {
            limits: stack_limit::enter_stack(stack.low()),
            bounds: thread_stack::replace_current(stack.bounds()),
        }
    }

    fn leave(self) {
        thread_stack::replace_current(self.bounds);
        stack_limit::leave_stack(self.limits);
    }
}

/// Fiber annotations for sanitizer builds, which track each stack's extent.
#[cfg(hew_asan)]
mod sanitizer {
    use std::cell::Cell;
    use std::ffi::c_void;

    extern "C" {
        fn __sanitizer_start_switch_fiber(
            fake: *mut *mut c_void,
            bottom: *const c_void,
            size: usize,
        );
        fn __sanitizer_finish_switch_fiber(
            fake: *mut c_void,
            bottom: *mut *const c_void,
            size: *mut usize,
        );
    }

    thread_local! {
        /// The caller's fake stack, and the caller's stack extent as seen
        /// from the pooled stack.
        static FAKE: Cell<*mut c_void> = const { Cell::new(std::ptr::null_mut()) };
        static CALLER: Cell<(*const c_void, usize)> = const { Cell::new((std::ptr::null(), 0)) };
    }

    /// Caller side, before switching onto `stack`.
    pub(super) fn enter(stack: &super::Stack) {
        let mut fake = std::ptr::null_mut();
        // SAFETY: announces the switch to the stack the next switch lands on.
        unsafe {
            __sanitizer_start_switch_fiber(
                &raw mut fake,
                stack.low() as *const c_void,
                super::STACK_BYTES,
            );
        }
        FAKE.with(|slot| slot.set(fake));
    }

    /// Pooled side, first thing after the switch.
    pub(super) fn arrived() {
        let mut bottom = std::ptr::null();
        let mut size = 0;
        // SAFETY: completes the switch, recording the caller's extent.
        unsafe {
            __sanitizer_finish_switch_fiber(std::ptr::null_mut(), &raw mut bottom, &raw mut size);
        }
        CALLER.with(|caller| caller.set((bottom, size)));
    }

    /// Pooled side, before the final switch back.
    pub(super) fn leave_for_good() {
        let (bottom, size) = CALLER.with(Cell::get);
        // SAFETY: a null fake-stack slot tells ASan this stack is finished.
        unsafe { __sanitizer_start_switch_fiber(std::ptr::null_mut(), bottom, size) };
    }

    /// Caller side, after the switch back.
    pub(super) fn returned() {
        let fake = FAKE.with(Cell::get);
        // SAFETY: completes the switch back onto the caller's stack.
        unsafe {
            __sanitizer_finish_switch_fiber(fake, std::ptr::null_mut(), std::ptr::null_mut());
        }
    }
}

#[cfg(hew_tsan)]
mod sanitizer {
    use std::cell::Cell;
    use std::ffi::c_void;

    extern "C" {
        fn __tsan_get_current_fiber() -> *mut c_void;
        fn __tsan_create_fiber(flags: u32) -> *mut c_void;
        fn __tsan_destroy_fiber(fiber: *mut c_void);
        fn __tsan_switch_to_fiber(fiber: *mut c_void, flags: u32);
    }

    thread_local! {
        static STATE: Cell<(*mut c_void, *mut c_void)> =
            const { Cell::new((std::ptr::null_mut(), std::ptr::null_mut())) };
    }

    pub(super) fn enter(_stack: &super::Stack) {
        // SAFETY: TSan's fiber API; the new fiber is destroyed once its stack
        // has switched back for the last time.
        unsafe {
            let caller = __tsan_get_current_fiber();
            let fiber = __tsan_create_fiber(0);
            STATE.with(|state| state.set((caller, fiber)));
            __tsan_switch_to_fiber(fiber, 0);
        }
    }

    pub(super) fn arrived() {}

    pub(super) fn leave_for_good() {
        let (caller, _) = STATE.with(Cell::get);
        // SAFETY: switches TSan back to the caller's fiber before the stack
        // switch that returns to it.
        unsafe { __tsan_switch_to_fiber(caller, 0) };
    }

    pub(super) fn returned() {
        let (_, fiber) = STATE.with(Cell::get);
        // SAFETY: the pooled stack's fiber has finished.
        unsafe { __tsan_destroy_fiber(fiber) };
    }
}

#[cfg(not(any(hew_asan, hew_tsan)))]
mod sanitizer {
    pub(super) fn enter(_stack: &super::Stack) {}
    pub(super) fn arrived() {}
    pub(super) fn leave_for_good() {}
    pub(super) fn returned() {}
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn runs_on_a_separate_stack_and_returns_its_value() {
        let outer = thread_stack::live_stack_address();
        let (inner, value) = on_pooled_stack(|| (thread_stack::live_stack_address(), 41 + 1));
        assert_eq!(value, 42);
        let bounds = POOL
            .with(|pool| pool.borrow().last().map(Stack::bounds))
            .unwrap();
        assert!(bounds.contains(inner), "the body ran on the pooled stack");
        assert!(!bounds.contains(outer));
    }

    #[test]
    fn stacks_are_reused() {
        on_pooled_stack(|| ());
        let first = POOL
            .with(|pool| pool.borrow().last().map(Stack::low))
            .unwrap();
        on_pooled_stack(|| ());
        let second = POOL
            .with(|pool| pool.borrow().last().map(Stack::low))
            .unwrap();
        assert_eq!(first, second);
    }

    #[test]
    fn nested_runs_take_their_own_stacks() {
        let (outer, inner) = on_pooled_stack(|| {
            let outer = thread_stack::live_stack_address();
            (outer, on_pooled_stack(thread_stack::live_stack_address))
        });
        assert!(outer.abs_diff(inner) > STACK_BYTES / 2);
    }

    #[test]
    fn a_panic_resumes_in_the_caller() {
        let caught = panic::catch_unwind(|| on_pooled_stack(|| panic!("inside")));
        let payload = caught.expect_err("the panic reaches the caller");
        assert_eq!(payload.downcast_ref::<&str>(), Some(&"inside"));
        assert_eq!(on_pooled_stack(|| 7), 7, "the pool still works afterwards");
    }

    #[test]
    fn stack_bookkeeping_follows_the_switch_and_is_restored() {
        std::thread::spawn(|| {
            thread_stack::register_current_thread(thread_stack::ThreadLabel::Other);
            let before_bounds = thread_stack::current();
            let mut probe = usize::MAX;
            let here = thread_stack::live_stack_address();
            // SAFETY: `probe` stands in for an image's limit slot.
            let fits = unsafe { stack_limit::hew_stack_check(&raw mut probe, here) };
            assert_eq!(fits, 0);
            let before_slot = stack_limit::thread_slot_value();
            let (inside_bounds, inside_slot, overflow) = on_pooled_stack(|| {
                let bounds = thread_stack::current();
                let slot = stack_limit::thread_slot_value();
                let mut probe = usize::MAX;
                // SAFETY: as above; an address just above the pooled stack's
                // floor lies below its soft limit.
                let overflow =
                    unsafe { stack_limit::hew_stack_check(&raw mut probe, bounds.low + 1) };
                stack_limit::rearm();
                (bounds, slot, overflow)
            });
            assert!(
                inside_bounds.contains(inside_slot),
                "the slot moved to the pooled stack"
            );
            assert_ne!(inside_bounds, before_bounds);
            assert_eq!(overflow, 1, "a frame near the pooled floor overflows");
            assert_eq!(thread_stack::current(), before_bounds);
            assert_eq!(stack_limit::thread_slot_value(), before_slot);
        })
        .join()
        .unwrap();
    }

    #[test]
    fn deep_recursion_fits_the_call_depth_floor() {
        #[inline(never)]
        fn walk(n: u64) -> u64 {
            let pad = std::hint::black_box([n; 16]);
            if n == 0 {
                pad[0]
            } else {
                walk(n - 1) + std::hint::black_box(pad[15]) - n + 1
            }
        }
        assert_eq!(on_pooled_stack(|| walk(10_000)), 10_000);
    }
}
