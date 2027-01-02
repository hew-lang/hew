//! Stack pool and context switch for x86-64 and `AArch64` Unix targets.

use std::cell::RefCell;
use std::panic::{self, AssertUnwindSafe};
use std::ptr;
use std::sync::atomic::{AtomicUsize, Ordering};

use crate::util::MutexExt;

use crate::signal::stack::{self as thread_stack, StackBounds};
use crate::stack_limit::{self, SavedLimits};

/// Usable bytes of each pooled stack: the same depth a scheduler worker's own
/// stack offers, so HEW-SPEC-2026 §2.2's call-depth floor holds on either.
pub(crate) const STACK_BYTES: usize = crate::stack_limit::HEW_STACK_BYTES;

/// Pooled stacks a thread keeps for reuse without returning their memory.
/// A thread needs one per level of nesting and one per turn it has parked;
/// a stack released beyond these gives its memory back and is shared.
const POOL_DEPTH: usize = 8;

/// Untouched bytes below each stack's usable memory. Generated code stops
/// [`stack_limit`]'s reserves above the usable floor, so only runtime code
/// running past them reaches the moat, and it would have to cross all of it
/// to reach the stack beneath. Its first page is a guard, so such code faults
/// there; see [`guard`] for the one exception.
const MOAT_BYTES: usize = 1024 * 1024;

/// Stacks carved from one reservation. Reserving them together keeps the
/// process's mapping count proportional to reservations, not stacks, on
/// kernels whose guard pages need no mapping.
const REGION_STACKS: usize = 64;

static PAGE_SIZE: std::sync::OnceLock<usize> = std::sync::OnceLock::new();

fn page_size() -> usize {
    *PAGE_SIZE.get_or_init(|| {
        // SAFETY: sysconf has no preconditions.
        let size = unsafe { libc::sysconf(libc::_SC_PAGESIZE) };
        usize::try_from(size)
            .ok()
            .filter(|size| *size > 0)
            .unwrap_or(4096)
    })
}

/// Bytes below a pooled stack's top within which a parked turn may defer
/// stack trimming. Entering a clean stack arms the thread's stack-limit slot
/// at `high - SHALLOW_LIMIT_BYTES`; the first Hew frame below it trips
/// `hew_stack_check` once to mark the stack deep and restore the real soft
/// limit. Runtime and C frames do not check the slot, so a turn parked with
/// `sp` itself below the shallow limit is caught directly on park.
const SHALLOW_LIMIT_BYTES: usize = 16 * 1024;

/// The bytes one stack occupies in a reservation: its moat, then its usable
/// memory.
const SLOT_BYTES: usize = MOAT_BYTES + STACK_BYTES;

/// One pooled stack: a moat at `base`, usable memory above it.
struct Stack {
    base: *mut u8,
    /// Whether any run on this stack has crossed below [`Self::shallow_limit`]
    /// since the stack was freshly allocated or trimmed up to the shallow zone.
    /// The flag belongs to the stack so a dirty stack returned to the local
    /// pool trims when a later shallow turn parks on it.
    used_below_shallow: std::cell::Cell<bool>,
    /// Sanitizer state the stack keeps from one run to the next.
    kept: sanitizer::Kept,
}

impl Stack {
    fn carve(base: usize) -> Self {
        Self {
            base: base as *mut u8,
            used_below_shallow: std::cell::Cell::new(false),
            kept: sanitizer::Kept::new(),
        }
    }

    /// Lowest usable address.
    fn low(&self) -> usize {
        self.base as usize + MOAT_BYTES
    }

    /// One past the highest usable address, 16-byte aligned.
    fn high(&self) -> usize {
        self.low() + STACK_BYTES
    }

    /// Watermark separating shallow turns from deep turns.
    fn shallow_limit(&self) -> usize {
        self.high() - SHALLOW_LIMIT_BYTES
    }

    fn is_deep(&self) -> bool {
        self.used_below_shallow.get()
    }

    fn mark_deep(&self) {
        self.used_below_shallow.set(true);
    }

    #[cfg(not(hew_asan))]
    fn clear_deep(&self) {
        self.used_below_shallow.set(false);
    }

    fn bounds(&self) -> StackBounds {
        StackBounds {
            low: self.low(),
            high: self.high(),
            guard: MOAT_BYTES,
        }
    }
}

impl Drop for Stack {
    fn drop(&mut self) {
        self.kept.discard(self.low());
        // SAFETY: no frame lives on a stack that has been released, so its
        // usable memory may read back as zero pages.
        unsafe { libc::madvise(self.low() as *mut libc::c_void, STACK_BYTES, RELEASE) };
        SHARED.lock_or_recover().released.push(self.base as usize);
    }
}

#[cfg(target_os = "linux")]
const RELEASE: libc::c_int = libc::MADV_DONTNEED;
#[cfg(not(target_os = "linux"))]
const RELEASE: libc::c_int = libc::MADV_FREE;

/// Stacks any thread may take, by base address.
struct Shared {
    /// Used before and given back, each with its guard in place.
    released: Vec<usize>,
    /// The part of the newest reservation no stack has been carved from.
    fresh: std::ops::Range<usize>,
}

static SHARED: std::sync::Mutex<Shared> = std::sync::Mutex::new(Shared {
    released: Vec::new(),
    fresh: 0..0,
});

/// Make the first page of a new stack's moat fault. The guard outlives every
/// run on the stack, since releasing a stack's memory leaves its moat alone.
///
/// Linux 6.13 and later install a guard that needs no mapping of its own.
/// Elsewhere it takes a protected page, which splits the reservation. Linux
/// limits a process's mappings, and a turn that cannot wait is worse than one
/// that waits on an unguarded stack, so there protected pages stop at
/// [`mapped_guard_limit`] and later stacks keep only their moat.
fn guard(base: usize) {
    #[cfg(target_os = "linux")]
    if guard_region(base) {
        return;
    }
    guard_mapping(base, &MAPPED_GUARDS, mapped_guard_limit());
}

#[cfg(target_os = "linux")]
fn guard_region(base: usize) -> bool {
    const MADV_GUARD_INSTALL: libc::c_int = 102;
    // SAFETY: the page is the moat's first, inside a live reservation, and
    // nothing has used it.
    unsafe { libc::madvise(base as *mut libc::c_void, page_size(), MADV_GUARD_INSTALL) == 0 }
}

/// Guard pages that hold a mapping of their own.
static MAPPED_GUARDS: AtomicUsize = AtomicUsize::new(0);

fn guard_mapping(base: usize, count: &AtomicUsize, limit: usize) -> bool {
    if count
        .fetch_update(Ordering::Relaxed, Ordering::Relaxed, |count| {
            (count < limit).then_some(count + 1)
        })
        .is_err()
    {
        return false;
    }
    // SAFETY: as in `guard_region`.
    let guarded =
        unsafe { libc::mprotect(base as *mut libc::c_void, page_size(), libc::PROT_NONE) == 0 };
    if !guarded {
        count.fetch_sub(1, Ordering::Relaxed);
    }
    guarded
}

/// How many stacks may hold a mapped guard page: each adds two mappings, the
/// page and what lies above it, and together they may take a quarter of the
/// process's allowance.
#[cfg(target_os = "linux")]
fn mapped_guard_limit() -> usize {
    /// The kernel's default `vm.max_map_count`.
    const DEFAULT_MAPPINGS: usize = 65_530;
    static LIMIT: std::sync::OnceLock<usize> = std::sync::OnceLock::new();
    *LIMIT.get_or_init(|| {
        std::fs::read_to_string("/proc/sys/vm/max_map_count")
            .ok()
            .and_then(|count| count.trim().parse().ok())
            .unwrap_or(DEFAULT_MAPPINGS)
            / 8
    })
}

/// These systems do not limit a process's mappings by number.
#[cfg(not(target_os = "linux"))]
fn mapped_guard_limit() -> usize {
    usize::MAX
}

/// Reserve [`REGION_STACKS`] more stacks and return where they lie.
fn reserve() -> std::ops::Range<usize> {
    let guard = page_size();
    let len = guard + REGION_STACKS * SLOT_BYTES;
    #[cfg(target_os = "linux")]
    let flags = libc::MAP_PRIVATE | libc::MAP_ANONYMOUS | libc::MAP_NORESERVE | libc::MAP_STACK;
    // FreeBSD's MAP_STACK makes a grow-down region with its own guard
    // rules, so other systems take a plain anonymous mapping.
    #[cfg(not(target_os = "linux"))]
    let flags = libc::MAP_PRIVATE | libc::MAP_ANON;
    // SAFETY: an anonymous private mapping with no address hint.
    let region = unsafe {
        libc::mmap(
            ptr::null_mut(),
            len,
            libc::PROT_READ | libc::PROT_WRITE,
            flags,
            -1,
            0,
        )
    };
    // Running Hew code without a stack is impossible, and a reservation
    // without its floor guard could overflow into another mapping.
    if region == libc::MAP_FAILED {
        std::process::abort();
    }
    // Keep sparse pooled-stack tops on base pages so transparent huge pages
    // or khugepaged never inflate parked turns past the per-turn budget.
    #[cfg(target_os = "linux")]
    // SAFETY: `region..region+len` is the live anonymous mapping just created.
    unsafe {
        libc::madvise(region, len, libc::MADV_NOHUGEPAGE);
    }
    // SAFETY: the guard page is the first page of the mapping just made.
    if unsafe { libc::mprotect(region, guard, libc::PROT_NONE) } != 0 {
        std::process::abort();
    }
    let first = region as usize + guard;
    first..first + REGION_STACKS * SLOT_BYTES
}

thread_local! {
    static POOL: RefCell<Vec<Stack>> = const { RefCell::new(Vec::new()) };
}

fn take() -> Stack {
    POOL.with(|pool| pool.borrow_mut().pop())
        .unwrap_or_else(take_shared)
}

fn take_shared() -> Stack {
    let mut shared = SHARED.lock_or_recover();
    if let Some(base) = shared.released.pop() {
        return Stack::carve(base);
    }
    if shared.fresh.is_empty() {
        shared.fresh = reserve();
    }
    let base = shared.fresh.start;
    shared.fresh.start += SLOT_BYTES;
    drop(shared);
    guard(base);
    Stack::carve(base)
}

/// Return a stack nothing runs on. The pool keeps the memory of one deep run,
/// for programs that recurse in turn after turn; a further deep stack gives
/// its memory back here.
fn give(stack: Stack) {
    POOL.with(|pool| {
        let mut pool = pool.borrow_mut();
        if pool.len() < POOL_DEPTH {
            #[cfg(not(hew_asan))]
            if stack.is_deep() && pool.iter().any(Stack::is_deep) {
                trim_stack_below(&stack, stack.high());
            }
            pool.push(stack);
        }
    });
}

/// Give back the memory that deep runs left on this thread's pooled stacks.
/// No frame lives on those, so each keeps only its top page.
pub(crate) fn trim_pool() {
    #[cfg(not(hew_asan))]
    POOL.with(|pool| {
        for stack in pool.borrow().iter().filter(|stack| stack.is_deep()) {
            trim_stack_below(stack, stack.high());
        }
    });
}

// ── Context switch ─────────────────────────────────────────────────────────
//
// `hew_fiber_switch(save, to)` pushes the callee-saved state of the calling
// ABI, stores the stack pointer in `*save`, loads `to` and pops the state
// found there. A fresh stack is laid out so that its first switch "returns"
// into `hew_fiber_trampoline`, which calls `entry(arg)` and then makes the
// run's last switch, to the stack pointer `entry` returns. Every Rust frame
// on the stack has returned by then, so a finished stack holds none. The
// trampoline marks its return address undefined, so unwinders and
// fault-frame capture stop at the base of a pooled stack.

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
    // The finished stack takes the switch's unused save.
    "mov rsi, rax",
    "sub rsp, 16",
    "mov rdi, rsp",
    concat!("call ", sym!("hew_fiber_switch")),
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
    // The finished stack takes the switch's unused save.
    "mov x1, x0",
    "sub sp, sp, #16",
    "mov x0, sp",
    concat!("bl ", sym!("hew_fiber_switch")),
    "brk #1",
    ".cfi_endproc",
);

extern "C" {
    fn hew_fiber_switch(save: *mut *mut u8, to: *mut u8);
    fn hew_fiber_trampoline();
}

/// A run's body, returning the stack pointer its last switch goes to.
type Entry = unsafe extern "C" fn(*mut u8) -> *mut u8;

/// Whether `pc`, the last one a walk of a pooled stack found, is where the
/// run's entry returns: the walk then saw every frame. One that ends earlier
/// met a frame whose code has no unwind tables.
pub(crate) fn is_stack_base(pc: usize) -> bool {
    /// The length of the trampoline up to and including its call.
    #[cfg(target_arch = "x86_64")]
    const CALL_END: usize = 6;
    #[cfg(target_arch = "aarch64")]
    const CALL_END: usize = 8;
    pc == hew_fiber_trampoline as *const () as usize + CALL_END
}

/// Lay out a fresh stack so that switching to the returned pointer calls
/// `entry(arg)` from the trampoline, which then switches to the stack
/// pointer `entry` returns.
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

/// How far a run on a pooled stack has got.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Phase {
    Running,
    Parked,
    Finished,
}

/// Bookkeeping shared by a run and the code on its stack. It lives at the
/// top of the run's stack, so it moves with a parked run at no cost.
struct Header {
    /// The resumer's stack pointer, saved by the switch onto the run.
    back: *mut u8,
    /// The run's own stack pointer while it is parked.
    sp: *mut u8,
    phase: Phase,
    /// Whether a poll on this stack may park it to let other work run. Any
    /// run may park to wait; one that has its thread to itself gains nothing
    /// by yielding.
    yields: bool,
    /// A panic that escaped the body, resumed in whoever drove the last
    /// switch.
    panic: Option<Box<dyn std::any::Any + Send>>,
    sanitizer: sanitizer::Fiber,
    /// The turn this run shows as running on its shard while it is parked;
    /// work run on the shard in between shows itself instead.
    dispatch: crate::observe::DispatchNow,
}

/// A run's header and body, placed at the top of its stack.
struct Run<F> {
    header: Header,
    body: Option<F>,
}

thread_local! {
    /// The innermost run on this thread, or null on the thread's own stack.
    static CURRENT: std::cell::Cell<*mut Header> = const { std::cell::Cell::new(ptr::null_mut()) };
}

unsafe extern "C" fn enter<F: FnOnce()>(arg: *mut u8) -> *mut u8 {
    // SAFETY: `arg` is the run at the top of this stack, which lives as long
    // as the stack does.
    let run = unsafe { &mut *arg.cast::<Run<F>>() };
    run.header.sanitizer.arrived();
    let body = run.body.take().expect("a pooled stack runs its body once");
    if let Err(payload) = panic::catch_unwind(AssertUnwindSafe(body)) {
        run.header.panic = Some(payload);
    }
    run.header.phase = Phase::Finished;
    run.header.sanitizer.leave_for_good();
    // The trampoline switches to the suspended resumer; nothing switches
    // back to a finished stack.
    run.header.back
}

/// A turn that parked: its stack holds every frame of the turn, waiting to
/// be resumed on the thread that parked it.
pub(crate) struct ParkedTurn<'a> {
    /// Never unmapped by a drop: a turn that is never resumed keeps its
    /// stack, since values elsewhere may still point into its frames.
    stack: std::mem::ManuallyDrop<Stack>,
    header: *mut Header,
    /// The run's body may borrow from the caller of [`run_turn`].
    _body: std::marker::PhantomData<&'a mut ()>,
}

impl<'a> ParkedTurn<'a> {
    /// Continue the turn from its park until it finishes or parks again.
    pub(crate) fn resume(self) -> Turn<'a> {
        drive(
            std::mem::ManuallyDrop::into_inner(self.stack),
            self.header,
            None,
        )
    }

    /// Discard unused physical pages strictly below this parked turn's `sp`.
    pub(crate) fn trim_stack(&self) {
        #[cfg(not(hew_asan))]
        {
            // SAFETY: `self.header` lives at the top of `self.stack` while parked.
            let sp = unsafe { (*self.header).sp as usize };
            trim_stack_below(&self.stack, sp);
        }
    }

    /// Whether this parked turn's stack has been used below the shallow limit
    /// (either earlier on this stack or at its parked `sp`) and should trim at
    /// once rather than deferring on the worker's ring.
    pub(crate) fn exceeded_shallow_limit(&self) -> bool {
        self.stack.is_deep()
    }
}

/// The outcome of driving a turn on a pooled stack.
pub(crate) enum Turn<'a> {
    Finished,
    Parked(ParkedTurn<'a>),
}

/// Discard physical pages strictly below `sp`, the lowest live address of a
/// stack nothing runs on, leaving a redzone margin and the page containing
/// `sp` untouched.
///
/// Must only be called on the driver stack while the fiber is parked or done.
#[cfg(not(hew_asan))]
fn trim_stack_below(stack: &Stack, sp: usize) {
    const REDZONE: usize = 256;
    let low = stack.low();
    let page = page_size();
    debug_assert!(
        (low..=stack.high()).contains(&sp),
        "parked fiber sp {sp:#x} outside usable stack [{low:#x}, {:#x}]",
        stack.high()
    );
    let discard_end = sp.min(stack.high()).saturating_sub(REDZONE) & !(page - 1);
    if discard_end > low {
        // SAFETY: This executes on the driver stack while nothing runs here.
        // Every live frame and the ABI redzone sit at or above `discard_end`,
        // and `[low, discard_end)` lies strictly within the stack's usable
        // mapping above its moat and guard page.
        unsafe {
            libc::madvise(low as *mut libc::c_void, discard_end - low, RELEASE);
        }
    }
    // Only clear the deep flag once the trim reached up to the shallow zone;
    // a turn parked with live frames still below the shallow limit must keep
    // the flag so it trims again after unwinding.
    let shallow_floor = stack.high().saturating_sub(SHALLOW_LIMIT_BYTES.max(page));
    if discard_end >= shallow_floor {
        stack.clear_deep();
    }
}

/// Switch onto `header`'s stack (starting it at `start` if given) and
/// return when the run finishes or parks.
fn drive<'a>(mut stack: Stack, header: *mut Header, start: Option<*mut u8>) -> Turn<'a> {
    // SAFETY: the header lives at the top of `stack`, which this call owns.
    let run = unsafe { &mut *header };
    let to = match start {
        Some(start) => start,
        None => run.sp,
    };
    run.phase = Phase::Running;
    let saved = Handoff::enter(&stack);
    let outer = CURRENT.with(|current| current.replace(header));
    let outer_dispatch = crate::observe::swap_dispatch_now(run.dispatch);
    run.sanitizer.enter(&stack);
    // SAFETY: `to` is a prepared or parked stack pointer on `stack`. The run
    // switches back to `back` when it parks or finishes.
    unsafe { hew_fiber_switch(&raw mut run.back, to) };
    run.sanitizer
        .returned(&mut stack, run.phase == Phase::Finished);
    run.dispatch = crate::observe::swap_dispatch_now(outer_dispatch);
    CURRENT.with(|current| current.set(outer));
    // Runtime and C frames don't record a crossing, but one that parks below
    // the shallow limit shows it.
    let parked_deep = run.phase == Phase::Parked && (run.sp as usize) < stack.shallow_limit();
    if saved.leave() || parked_deep {
        stack.mark_deep();
    }
    match run.phase {
        Phase::Parked => Turn::Parked(ParkedTurn {
            stack: std::mem::ManuallyDrop::new(stack),
            header,
            _body: std::marker::PhantomData,
        }),
        Phase::Finished => {
            let panic = run.panic.take();
            give(stack);
            if let Some(payload) = panic {
                panic::resume_unwind(payload);
            }
            Turn::Finished
        }
        Phase::Running => unreachable!("a run switches back only to park or finish"),
    }
}

/// Start `body` on a pooled stack.
fn start<'a, F: FnOnce() + 'a>(body: F, yields: bool) -> Turn<'a> {
    let mut stack = take();
    let top = (stack.high() - std::mem::size_of::<Run<F>>())
        & !(std::mem::align_of::<Run<F>>().max(16) - 1);
    let run = top as *mut Run<F>;
    // SAFETY: `top` lies within the stack just taken and is aligned for a
    // run; nothing else uses that memory.
    unsafe {
        run.write(Run {
            header: Header {
                back: ptr::null_mut(),
                sp: ptr::null_mut(),
                phase: Phase::Running,
                yields,
                panic: None,
                sanitizer: sanitizer::Fiber::new(&mut stack),
                // A run starts as part of whatever turn starts it.
                dispatch: crate::observe::dispatch_now(),
            },
            body: Some(body),
        });
    }
    let entry: Entry = enter::<F>;
    // SAFETY: `top` is 16-byte aligned with the stack's usable memory below it.
    let start = unsafe { prepare(top, entry, run.cast()) };
    // SAFETY: the header is the run's first field.
    drive(stack, unsafe { &raw mut (*run).header }, Some(start))
}

/// The switch behind [`super::run_turn`].
pub(super) fn run_turn<'a, F: FnOnce() + 'a>(body: F) -> Turn<'a> {
    start(body, true)
}

/// The switch behind [`super::run_waiting_turn`].
pub(super) fn run_waiting_turn<'a, F: FnOnce() + 'a>(body: F) -> Turn<'a> {
    start(body, false)
}

/// Run `body` on a pooled stack and return its result. Nothing in it parks.
///
/// A panic in `body` is caught on the pooled stack and resumed here, so it
/// unwinds through the caller's frames as if `body` had run in place.
#[cfg(test)]
pub(crate) fn on_pooled_stack<F: FnOnce() -> R, R>(body: F) -> R {
    let mut result = None;
    match start(|| result = Some(body()), false) {
        Turn::Finished => {}
        Turn::Parked(_) => unreachable!("an unparkable run finished"),
    }
    result.expect("a finished run stored its result")
}

/// Whether code runs on a pooled stack, which it may park to wait.
pub(crate) fn can_park() -> bool {
    !CURRENT.with(std::cell::Cell::get).is_null()
}

/// The innermost run on this thread, for [`parked_stack`], or null.
pub(crate) fn current_run() -> *mut () {
    CURRENT.with(std::cell::Cell::get).cast()
}

/// Where a parked run's saved registers lie, or null while it runs.
///
/// # Safety
/// `run` came from [`current_run`] and has not finished.
pub(crate) unsafe fn parked_stack(run: *mut ()) -> *const u8 {
    let header = run.cast::<Header>();
    // SAFETY: the caller's run is live, and so is the header on its stack.
    match unsafe { (&raw const (*header).phase).read_volatile() } {
        // SAFETY: as above.
        Phase::Parked => unsafe { (&raw const (*header).sp).read_volatile() },
        _ => ptr::null(),
    }
}

/// Whether the innermost run on this thread may park to let other work run.
pub(crate) fn can_yield() -> bool {
    let header = CURRENT.with(std::cell::Cell::get);
    // SAFETY: a current header lives at the top of the stack running now.
    !header.is_null() && unsafe { (*header).yields }
}

/// Park the innermost run: switch back to whoever drove it, and return
/// once it is resumed. Returns `false` without switching when the run
/// cannot park.
pub(crate) fn park() -> bool {
    if !can_park() {
        return false;
    }
    let header = CURRENT.with(std::cell::Cell::get);
    // SAFETY: as in `can_park`; this code runs on that run's stack.
    let run = unsafe { &mut *header };
    run.phase = Phase::Parked;
    run.sanitizer.leave();
    // SAFETY: `back` is the driver's suspended stack pointer; the driver
    // switches back to `sp` to resume.
    unsafe { hew_fiber_switch(&raw mut run.sp, run.back) };
    run.sanitizer.arrived();
    true
}

/// The thread's stack bookkeeping saved while it runs on a pooled stack.
struct Handoff {
    limits: SavedLimits,
    bounds: StackBounds,
}

impl Handoff {
    fn enter(stack: &Stack) -> Self {
        let shallow = (!stack.is_deep()).then(|| stack.shallow_limit());
        Self {
            limits: stack_limit::enter_stack(stack.low(), shallow),
            bounds: thread_stack::replace_current(stack.bounds()),
        }
    }

    fn leave(self) -> bool {
        thread_stack::replace_current(self.bounds);
        stack_limit::leave_stack(self.limits)
    }
}

/// Fiber annotations for sanitizer builds, which track each stack's extent.
#[cfg(hew_asan)]
mod sanitizer {
    use std::cell::Cell;
    use std::ffi::c_void;
    use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
    use std::sync::Once;
    use std::time::{Duration, Instant};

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

    /// Threads driving a run, counted once for each run they are inside.
    static DRIVING: AtomicUsize = AtomicUsize::new(0);
    static EXITING: AtomicBool = AtomicBool::new(false);
    thread_local! {
        static DRIVING_HERE: Cell<usize> = const { Cell::new(0) };
    }

    /// Hold every other thread on its own stack before the leak check, which
    /// scans only the stack a thread runs on: what a worker's own frames held
    /// was reported as leaked when the program exited during a turn.
    ///
    /// When reading a leak report:
    /// - a turn that outlasts the wait leaves its worker unscanned, which can
    ///   report a block that worker still holds, but hides none;
    /// - a turn running at exit finishes or parks first, so what it was about
    ///   to free is not reported;
    /// - the thread that calls exit stays on the stack it is on.
    extern "C" fn hold_drivers() {
        EXITING.store(true, Ordering::SeqCst);
        let deadline = Instant::now() + Duration::from_secs(2);
        let here = DRIVING_HERE.with(Cell::get);
        while DRIVING.load(Ordering::SeqCst) > here && Instant::now() < deadline {
            std::thread::sleep(Duration::from_millis(1));
        }
    }

    /// The fake stack a pooled stack keeps between runs. Making one maps
    /// memory, so a stack reuses its own rather than one per run; every frame
    /// on it has returned by the time a run finishes.
    pub(super) struct Kept(*mut c_void);

    impl Kept {
        pub(super) const fn new() -> Self {
            Self(std::ptr::null_mut())
        }

        /// Destroy the kept fake stack before its stack is unmapped. `ASan`
        /// destroys a fiber's fake stack when the fiber is left for good, so
        /// its bookkeeping briefly enters the stack at `low` and leaves it
        /// with a null slot; no frame changes stacks.
        pub(super) fn discard(&mut self, low: usize) {
            let fake = std::mem::replace(&mut self.0, std::ptr::null_mut());
            if fake.is_null() {
                return;
            }
            let mut own = std::ptr::null_mut();
            let (mut bottom, mut size) = (std::ptr::null(), 0);
            // SAFETY: a bookkeeping-only switch into the kept fake stack and
            // straight back. No instrumented code runs between the calls,
            // and the last one restores this thread's own fake stack.
            unsafe {
                __sanitizer_start_switch_fiber(
                    &raw mut own,
                    low as *const c_void,
                    super::STACK_BYTES,
                );
                __sanitizer_finish_switch_fiber(fake, &raw mut bottom, &raw mut size);
                __sanitizer_start_switch_fiber(std::ptr::null_mut(), bottom, size);
                __sanitizer_finish_switch_fiber(own, std::ptr::null_mut(), std::ptr::null_mut());
            }
        }
    }

    /// One run's fake stacks and the extent of the stack that drives it.
    pub(super) struct Fiber {
        driver_fake: *mut c_void,
        own_fake: *mut c_void,
        driver: (*const c_void, usize),
    }

    impl Fiber {
        /// A run on `stack`, which reuses the fake stack it kept.
        pub(super) fn new(stack: &mut super::Stack) -> Self {
            Self {
                driver_fake: std::ptr::null_mut(),
                own_fake: std::mem::replace(&mut stack.kept, Kept::new()).0,
                driver: (std::ptr::null(), 0),
            }
        }

        /// Driver side, before switching onto `stack`.
        pub(super) fn enter(&mut self, stack: &super::Stack) {
            static HOLD: Once = Once::new();
            // Exit handlers run last registered first, so this one runs before
            // the leak check, which the sanitizer registered at startup.
            // SAFETY: registers a function that lives as long as the process.
            HOLD.call_once(|| unsafe {
                libc::atexit(hold_drivers);
            });
            let here = DRIVING_HERE.with(Cell::get);
            DRIVING.fetch_add(1, Ordering::SeqCst);
            if here == 0 && EXITING.load(Ordering::SeqCst) {
                DRIVING.fetch_sub(1, Ordering::SeqCst);
                loop {
                    std::thread::park();
                }
            }
            DRIVING_HERE.with(|count| count.set(here + 1));
            // SAFETY: announces the switch to the stack the next switch lands on.
            unsafe {
                __sanitizer_start_switch_fiber(
                    &raw mut self.driver_fake,
                    stack.low() as *const c_void,
                    super::STACK_BYTES,
                );
            }
        }

        /// Run side, first thing after a switch onto the run's stack.
        pub(super) fn arrived(&mut self) {
            let (mut bottom, mut size) = (std::ptr::null(), 0);
            // SAFETY: completes the switch, recording the driver's extent.
            unsafe {
                __sanitizer_finish_switch_fiber(self.own_fake, &raw mut bottom, &raw mut size);
            };
            self.driver = (bottom, size);
        }

        /// Run side, before a park or the run's end switches back to the
        /// driver.
        pub(super) fn leave(&mut self) {
            // SAFETY: announces the switch back, keeping this stack's fake frames.
            unsafe {
                __sanitizer_start_switch_fiber(
                    &raw mut self.own_fake,
                    self.driver.0,
                    self.driver.1,
                );
            }
        }

        pub(super) fn leave_for_good(&mut self) {
            self.leave();
        }

        /// Driver side, after the switch back. A finished run hands its fake
        /// stack to `stack` for the next run there.
        pub(super) fn returned(&mut self, stack: &mut super::Stack, finished: bool) {
            // SAFETY: completes the switch back onto the driver's stack.
            unsafe {
                __sanitizer_finish_switch_fiber(
                    self.driver_fake,
                    std::ptr::null_mut(),
                    std::ptr::null_mut(),
                );
            }
            DRIVING_HERE.with(|count| count.set(count.get() - 1));
            DRIVING.fetch_sub(1, Ordering::SeqCst);
            if finished {
                stack.kept = Kept(std::mem::replace(&mut self.own_fake, std::ptr::null_mut()));
            }
        }
    }
}

#[cfg(hew_tsan)]
mod sanitizer {
    use std::ffi::c_void;

    extern "C" {
        fn __tsan_get_current_fiber() -> *mut c_void;
        fn __tsan_create_fiber(flags: u32) -> *mut c_void;
        fn __tsan_destroy_fiber(fiber: *mut c_void);
        fn __tsan_switch_to_fiber(fiber: *mut c_void, flags: u32);
    }

    pub(super) struct Kept;

    #[expect(
        clippy::unused_self,
        reason = "mirrors the ASan stack's method, which uses its state"
    )]
    impl Kept {
        pub(super) const fn new() -> Self {
            Self
        }
        pub(super) fn discard(&mut self, _low: usize) {}
    }

    /// One run's TSan fiber and the fiber that drives it.
    ///
    /// TSan keeps a call stack per fiber, so a function must return on the
    /// fiber it was entered on. The methods that switch fibers are inlined
    /// into the frame that switches stacks, which stays on its own fiber.
    pub(super) struct Fiber {
        own: *mut c_void,
        driver: *mut c_void,
    }

    impl Fiber {
        pub(super) fn new(_stack: &mut super::Stack) -> Self {
            Self {
                // SAFETY: TSan's fiber API; destroyed once the run finishes.
                own: unsafe { __tsan_create_fiber(0) },
                driver: std::ptr::null_mut(),
            }
        }

        #[inline(always)]
        pub(super) fn enter(&mut self, _stack: &super::Stack) {
            // SAFETY: switches TSan to the run's fiber before the stack switch.
            unsafe {
                self.driver = __tsan_get_current_fiber();
                __tsan_switch_to_fiber(self.own, 0);
            }
        }

        pub(super) fn arrived(&mut self) {}

        #[inline(always)]
        pub(super) fn leave(&mut self) {
            // SAFETY: switches TSan back to the driver before the stack switch.
            unsafe { __tsan_switch_to_fiber(self.driver, 0) };
        }

        /// The run's own frames still return on its fiber; the driver
        /// switches back once they have.
        pub(super) fn leave_for_good(&mut self) {}

        #[inline(always)]
        pub(super) fn returned(&mut self, _stack: &mut super::Stack, finished: bool) {
            if finished {
                // SAFETY: back to the driver's fiber, then the run's fiber,
                // which has finished, is destroyed.
                unsafe {
                    __tsan_switch_to_fiber(self.driver, 0);
                    __tsan_destroy_fiber(self.own);
                }
            }
        }
    }
}

#[cfg(not(any(hew_asan, hew_tsan)))]
mod sanitizer {
    pub(super) struct Kept;

    #[expect(
        clippy::unused_self,
        reason = "mirrors the ASan stack's method, which uses its state"
    )]
    impl Kept {
        pub(super) const fn new() -> Self {
            Self
        }
        pub(super) fn discard(&mut self, _low: usize) {}
    }

    pub(super) struct Fiber;

    #[expect(
        clippy::unused_self,
        reason = "mirrors the sanitizer fibers' methods, which use their state"
    )]
    impl Fiber {
        pub(super) fn new(_stack: &mut super::Stack) -> Self {
            Self
        }
        pub(super) fn enter(&mut self, _stack: &super::Stack) {}
        pub(super) fn arrived(&mut self) {}
        pub(super) fn leave(&mut self) {}
        pub(super) fn leave_for_good(&mut self) {}
        pub(super) fn returned(&mut self, _stack: &mut super::Stack, _finished: bool) {}
    }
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

    /// A later, larger run places its header where an earlier run's frames
    /// were, and under `ASan` must still start clean.
    #[test]
    fn a_reused_stack_starts_clean_for_a_larger_run() {
        on_pooled_stack(|| ());
        let wide = std::hint::black_box([7_u64; 256]);
        let sum: u64 = on_pooled_stack(move || wide.iter().sum());
        assert_eq!(sum, 7 * 256);
    }

    #[test]
    fn stacks_beyond_the_pool_depth_are_released() {
        fn nest(depth: usize) -> usize {
            let local = std::hint::black_box([depth; 8]);
            if depth == 0 {
                local[7]
            } else {
                on_pooled_stack(|| nest(depth - 1)) + local[0]
            }
        }
        for _ in 0..3 {
            assert_eq!(nest(POOL_DEPTH + 2), (0..=POOL_DEPTH + 2).sum::<usize>());
            assert!(POOL.with(|pool| pool.borrow().len()) <= POOL_DEPTH);
        }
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

    /// Whether the kernel can read the byte at `address` for this process.
    fn readable(address: usize) -> bool {
        let mut ends = [0; 2];
        // SAFETY: `pipe` fills both descriptors; `write` reports an address
        // it cannot read instead of faulting.
        unsafe {
            assert_eq!(libc::pipe(ends.as_mut_ptr()), 0);
            let written = libc::write(ends[1], address as *const libc::c_void, 1);
            for end in ends {
                libc::close(end);
            }
            written == 1
        }
    }

    #[test]
    fn every_stack_has_a_guard_page_that_outlives_its_release() {
        // More than one reservation's worth.
        let stacks: Vec<_> = (0..=REGION_STACKS).map(|_| take_shared()).collect();
        let bases: Vec<_> = stacks.iter().map(|stack| stack.base as usize).collect();
        let guarded = |base: &usize| {
            !readable(*base)
                && !readable(base + page_size() - 1)
                && readable(base + page_size())
                && readable(base + MOAT_BYTES)
        };
        assert!(bases.iter().all(guarded));
        drop(stacks);
        assert!(bases.iter().all(guarded));
    }

    #[test]
    fn mapped_guards_stop_at_their_limit() {
        let region = reserve();
        let bases = [region.start, region.start + SLOT_BYTES];
        let count = AtomicUsize::new(0);
        assert!(guard_mapping(bases[0], &count, 1));
        assert!(!guard_mapping(bases[1], &count, 1));
        assert!(!readable(bases[0]) && readable(bases[1]));
        assert_eq!(count.into_inner(), 1);
    }

    #[test]
    fn page_size_matches_sysconf_and_populates_cache() {
        // SAFETY: sysconf has no preconditions.
        let expected = usize::try_from(unsafe { libc::sysconf(libc::_SC_PAGESIZE) })
            .ok()
            .filter(|size| *size > 0)
            .unwrap_or(4096);
        let first = page_size();
        assert_eq!(first, expected);
        assert!(first >= 4096 && first.is_power_of_two(), "got {first}");
        assert_eq!(PAGE_SIZE.get().copied(), Some(first));
        assert_eq!(page_size(), first);
    }
}

#[cfg(test)]
mod park_tests {
    use super::*;

    fn finished(turn: &Turn<'_>) -> bool {
        matches!(turn, Turn::Finished)
    }

    #[test]
    fn a_parked_turn_keeps_its_frames_and_resumes_where_it_parked() {
        let mut log = Vec::new();
        let turn = run_turn(|| {
            let local = std::hint::black_box([7_u64; 32]);
            log.push(1);
            assert!(park());
            log.push(local[31]);
            assert!(park());
            log.push(3);
        });
        let Turn::Parked(parked) = turn else {
            panic!("the turn parked")
        };
        let Turn::Parked(parked) = parked.resume() else {
            panic!("the turn parked again")
        };
        assert!(finished(&parked.resume()));
        assert_eq!(log, [1, 7, 3]);
    }

    #[test]
    fn turns_interleave_on_one_thread() {
        let order = RefCell::new(Vec::new());
        let body = |name: char| {
            let order = &order;
            move || {
                for step in 0..3 {
                    order.borrow_mut().push((name, step));
                    park();
                }
            }
        };
        let mut queue = std::collections::VecDeque::new();
        for turn in [run_turn(body('a')), run_turn(body('b'))] {
            if let Turn::Parked(parked) = turn {
                queue.push_back(parked);
            }
        }
        while let Some(parked) = queue.pop_front() {
            if let Turn::Parked(parked) = parked.resume() {
                queue.push_back(parked);
            }
        }
        let order = order.into_inner();
        assert_eq!(
            order,
            [('a', 0), ('b', 0), ('a', 1), ('b', 1), ('a', 2), ('b', 2)]
        );
    }

    #[test]
    fn only_a_scheduler_turn_yields() {
        assert!(!park(), "the thread's own stack cannot park");
        assert!(!can_park() && !can_yield());
        assert!(on_pooled_stack(can_park), "a run that waits may park");
        assert!(
            !on_pooled_stack(can_yield),
            "a run that waits does not yield"
        );
        let turn = run_turn(|| {
            assert!(can_yield());
            assert!(
                !on_pooled_stack(can_yield),
                "a nested waiting run does not yield"
            );
            assert!(can_yield(), "the turn yields again once it returns");
        });
        assert!(finished(&turn));
    }

    #[test]
    fn stack_bookkeeping_follows_a_parked_turn() {
        std::thread::spawn(|| {
            thread_stack::register_current_thread(thread_stack::ThreadLabel::Other);
            let outside = (thread_stack::current(), stack_limit::thread_slot_value());
            let seen = RefCell::new(Vec::new());
            let turn = run_turn(|| {
                let first = (thread_stack::current(), stack_limit::thread_slot_value());
                park();
                let second = (thread_stack::current(), stack_limit::thread_slot_value());
                seen.borrow_mut().extend([first, second]);
            });
            assert_eq!(
                (thread_stack::current(), stack_limit::thread_slot_value()),
                outside,
                "a park restores the thread's own bookkeeping"
            );
            let Turn::Parked(parked) = turn else {
                panic!("the turn parked")
            };
            // Another run uses the pool in between.
            on_pooled_stack(|| ());
            assert!(finished(&parked.resume()));
            let seen = seen.into_inner();
            assert_eq!(seen[0], seen[1], "a resumed turn sees its own stack again");
            assert!(seen[0].0.contains(seen[0].1));
        })
        .join()
        .unwrap();
    }

    /// Beyond their guard pages, waiting turns cost the process mappings per
    /// reservation, not per stack, so the kernel's mapping limit does not
    /// bound how many wait.
    /// Under `TSan` each announced fiber maps its own `ThreadState`, which says
    /// nothing about the runtime's own mappings.
    #[cfg(all(target_os = "linux", not(hew_tsan)))]
    #[test]
    fn many_parked_turns_share_a_few_mappings() {
        fn mappings() -> usize {
            std::fs::read_to_string("/proc/self/maps")
                .expect("read the process maps")
                .lines()
                .count()
        }
        std::thread::spawn(|| {
            const TURNS: usize = 2048;
            let before = mappings();
            let parked: Vec<_> = (0..TURNS)
                .map(|_| {
                    match run_turn(|| {
                        park();
                    }) {
                        Turn::Parked(parked) => parked,
                        Turn::Finished => panic!("the turn parked"),
                    }
                })
                .collect();
            // A guard page that needs a mapping splits the one it lies in.
            let guards = 2 * MAPPED_GUARDS.load(Ordering::Relaxed);
            let grown = mappings().saturating_sub(before + guards);
            assert!(
                grown < TURNS / 16,
                "{TURNS} parked turns added {grown} mappings"
            );
            for turn in parked {
                assert!(finished(&turn.resume()));
            }
        })
        .join()
        .unwrap();
    }

    #[test]
    fn a_panic_after_a_park_unwinds_out_of_the_resume() {
        let turn = run_turn(|| {
            park();
            panic!("after the park");
        });
        let Turn::Parked(parked) = turn else {
            panic!("the turn parked")
        };
        let caught = panic::catch_unwind(AssertUnwindSafe(|| parked.resume()));
        let payload = caught.err().expect("the panic reaches the resumer");
        assert_eq!(payload.downcast_ref::<&str>(), Some(&"after the park"));
    }

    #[test]
    fn parking_trims_deep_unused_pages_and_preserves_live_frames() {
        #[inline(never)]
        #[expect(
            clippy::large_stack_arrays,
            reason = "test intentionally dirties 64 KiB of fiber stack pages before parking"
        )]
        fn dirty_deep_stack(seed: u8) -> (usize, usize) {
            let mut scratch = std::hint::black_box([seed; 64 * 1024]);
            let mut sum = 0usize;
            for (idx, byte) in scratch.iter_mut().enumerate() {
                let offset = u8::try_from(idx & 0xff).expect("masked to u8");
                *byte = seed.wrapping_add(offset);
                sum = sum.wrapping_add(usize::from(*byte));
            }
            let lowest = (&raw const scratch[0]) as usize;
            (std::hint::black_box(sum), std::hint::black_box(lowest))
        }

        let expected_sum: usize = (0usize..64 * 1024)
            .map(|idx| {
                let offset = u8::try_from(idx & 0xff).expect("masked to u8");
                usize::from(0x5A_u8.wrapping_add(offset))
            })
            .sum();
        let dirtied_addr = std::cell::Cell::new(0usize);
        let resumed_ok = std::cell::Cell::new(false);

        let turn = run_turn(|| {
            let live_before = std::hint::black_box([0x1234_5678_9ABC_DEF0_u64; 64]);
            let (sum, lowest) = dirty_deep_stack(0x5A);
            assert_eq!(sum, expected_sum);
            dirtied_addr.set(lowest);
            assert!(park());
            assert!(live_before.iter().all(|&v| v == 0x1234_5678_9ABC_DEF0_u64));
            let (sum_after, _) = dirty_deep_stack(0x5A);
            assert_eq!(sum_after, expected_sum);
            assert!(park());
            assert!(live_before.iter().all(|&v| v == 0x1234_5678_9ABC_DEF0_u64));
            resumed_ok.set(true);
        });

        let Turn::Parked(parked) = turn else {
            panic!("the turn parked")
        };
        let dirtied = dirtied_addr.get();
        assert_ne!(dirtied, 0);
        parked.trim_stack();

        #[cfg(all(target_os = "linux", not(hew_asan)))]
        {
            let page = page_size();
            let page_addr = dirtied & !(page - 1);
            // SAFETY: `parked.header` is live while `parked` is owned here.
            let sp = unsafe { (*parked.header).sp as usize };
            let discard_end = sp.saturating_sub(256) & !(page - 1);
            assert!(
                page_addr >= parked.stack.low() && page_addr + page <= discard_end,
                "dirtied page {page_addr:#x} should sit inside [{:#x}, {discard_end:#x})",
                parked.stack.low()
            );
            let mut resident: libc::c_uchar = 1;
            // SAFETY: `page_addr` is a page-aligned address within the live stack mapping.
            let rc =
                unsafe { libc::mincore(page_addr as *mut libc::c_void, page, &raw mut resident) };
            assert_eq!(rc, 0, "mincore should succeed on the live stack mapping");
            assert_eq!(
                resident & 1,
                0,
                "deep stack page below sp should be discarded on park"
            );
        }

        let Turn::Parked(parked) = parked.resume() else {
            panic!("the turn parked a second time")
        };
        assert!(finished(&parked.resume()));
        assert!(resumed_ok.get());
    }

    /// A thread keeps the memory of one deep run for its next turn, and none
    /// once it goes idle.
    #[cfg(not(hew_asan))]
    #[test]
    fn a_pool_keeps_the_memory_of_one_deep_run() {
        fn nest(levels: usize) -> bool {
            let shallow = stack_limit::thread_slot_value();
            assert_eq!(stack_limit::trip_thread_slot(shallow - 64), 0);
            levels == 0 || on_pooled_stack(|| nest(levels - 1))
        }
        fn deep_stacks() -> usize {
            POOL.with(|pool| pool.borrow().iter().filter(|stack| stack.is_deep()).count())
        }

        std::thread::spawn(|| {
            thread_stack::register_current_thread(thread_stack::ThreadLabel::Other);
            assert!(on_pooled_stack(|| nest(3)));
            assert_eq!(deep_stacks(), 1);
            trim_pool();
            assert_eq!(deep_stacks(), 0);
        })
        .join()
        .expect("the thread ran");
    }

    #[test]
    fn shallow_limit_flag_tracks_crossing_overflow_nesting_and_trim() {
        #[inline(never)]
        #[expect(
            clippy::large_stack_arrays,
            reason = "test intentionally parks with sp below the 16 KiB shallow limit"
        )]
        fn park_while_deep() {
            let frame = std::hint::black_box([0x3C_u8; 24 * 1024]);
            assert!(park());
            assert_eq!(std::hint::black_box(frame[0]), 0x3C);
        }

        std::thread::spawn(|| {
            thread_stack::register_current_thread(thread_stack::ThreadLabel::Other);

            // 1. Fresh stack starts with the slot at `high - SHALLOW_LIMIT_BYTES`.
            // Crossing below it trips `hew_stack_check` once, installs the real
            // soft limit, and keeps real overflow / unwind-reserve / rearm intact.
            let turn = run_turn(|| {
                let bounds = thread_stack::current();
                let shallow = bounds.high - SHALLOW_LIMIT_BYTES;
                assert_eq!(stack_limit::thread_slot_value(), shallow);

                // A nested shallow drive saves and restores the outer slot
                // without marking the outer stack deep.
                let inner_ok = on_pooled_stack(|| {
                    let inner = thread_stack::current();
                    assert_ne!(inner, bounds);
                    assert_eq!(
                        stack_limit::thread_slot_value(),
                        inner.high - SHALLOW_LIMIT_BYTES
                    );
                    true
                });
                assert!(inner_ok);
                assert_eq!(stack_limit::thread_slot_value(), shallow);

                // Simulate a Hew frame entering just below the shallow limit.
                assert_eq!(stack_limit::trip_thread_slot(shallow - 64), 0);
                let soft = stack_limit::thread_slot_value();
                assert!(
                    soft < shallow && bounds.contains(soft),
                    "soft limit {soft:#x} must lie below shallow limit {shallow:#x}"
                );

                // Real overflow, unwind reserve and rearm behave unchanged.
                assert_eq!(stack_limit::trip_thread_slot(soft - 1), 1);
                assert_eq!(stack_limit::trip_thread_slot(soft - 64), 0);
                assert_eq!(stack_limit::trip_thread_slot(bounds.low + 1), 1);
                stack_limit::rearm();
                assert_eq!(stack_limit::trip_thread_slot(soft - 1), 1);
                stack_limit::rearm();

                // A nested drive after the last crossing must not lose it: the
                // park below still finds this stack deep.
                assert!(on_pooled_stack(|| true));
                assert_eq!(stack_limit::thread_slot_value(), soft);

                assert!(park());
            });
            let Turn::Parked(parked) = turn else {
                panic!("the turn parked")
            };
            assert!(
                parked.exceeded_shallow_limit(),
                "crossing below the shallow limit must mark the stack deep"
            );
            parked.trim_stack();
            #[cfg(not(hew_asan))]
            assert!(
                !parked.exceeded_shallow_limit(),
                "trimming a shallow parked turn clears the stack's deep flag"
            );
            assert!(finished(&parked.resume()));

            // 2. A turn parked while its own `sp` is below the shallow limit
            // (for example inside a deep runtime or C frame that never checked
            // the slot) is caught by `sp < shallow_limit` and stays flagged
            // after a deep trim until trimmed at a shallow `sp`.
            let deep_turn = run_turn(|| {
                park_while_deep();
                assert!(park());
            });
            let Turn::Parked(parked) = deep_turn else {
                panic!("the deep turn parked")
            };
            assert!(
                parked.exceeded_shallow_limit(),
                "parking with sp below the shallow limit must trigger immediate trim"
            );
            parked.trim_stack();
            assert!(
                parked.exceeded_shallow_limit(),
                "trimming while live frames sit below the shallow limit must keep the turn deep"
            );
            let Turn::Parked(parked) = parked.resume() else {
                panic!("the turn parked shallow after unwinding")
            };
            assert!(
                parked.exceeded_shallow_limit(),
                "the pages below the shallow limit are still held after unwinding"
            );
            parked.trim_stack();
            #[cfg(not(hew_asan))]
            assert!(!parked.exceeded_shallow_limit());
            assert!(finished(&parked.resume()));
        })
        .join()
        .unwrap();
    }
}
