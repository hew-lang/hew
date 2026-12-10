//! Allocation-free frame capture for fault handlers.
//!
//! Frames come from the image's unwind tables (CFI), the same tables that
//! carry Hew failures through cleanup pads, so the walk needs no frame
//! pointers from generated code. Frames land in the shared
//! [`FailureRecord`], whose runs of one return address (deep recursion)
//! collapse into a single entry with a repeat count, so an overflow of
//! hundreds of thousands of frames still fits.

#[cfg(unix)]
use super::stack::StackBounds;
#[cfg(unix)]
use crate::failure_record::FailureRecord;

#[cfg(unix)]
pub(crate) use unwind::{capture, capture_current, capture_current_frames, warm_up};

/// Upper bound on frames visited; an 8 MiB stack of minimal frames holds
/// fewer.
#[cfg(unix)]
const MAX_STEPS: usize = 1 << 20;

/// Turns the unwinder's frames, which start inside the fault handler, into
/// the faulting thread's frames.
#[cfg(unix)]
struct Collector<'a> {
    fault_pc: usize,
    /// The faulting thread's stack; the handler runs on the alternate stack.
    stack: StackBounds,
    reached: bool,
    steps: usize,
    out: &'a mut FailureRecord,
}

#[cfg(unix)]
impl Collector<'_> {
    /// Take one frame with canonical frame address `cfa`; returns whether to
    /// keep walking.
    ///
    /// The handler's and the signal trampoline's frames live on the alternate
    /// stack and are skipped. The faulting thread's frames begin at the
    /// faulting pc, or at the first frame whose CFA lies on that thread's
    /// stack: Darwin's unwinder steps from `_sigtramp` straight to the
    /// faulting frame's caller. A frame whose `ip` is already the call
    /// (`before_insn`) is stored one past it, as a return address.
    fn visit(&mut self, ip: usize, before_insn: bool, cfa: usize) -> bool {
        self.steps += 1;
        if ip == 0 || self.steps > MAX_STEPS {
            return false;
        }
        if !self.reached {
            let on_stack = self.stack.contains(cfa) || self.stack.in_guard(cfa);
            if ip != self.fault_pc && !on_stack {
                return true;
            }
            self.reached = true;
            self.out.push_frame(self.fault_pc);
            if ip == self.fault_pc {
                return true;
            }
        }
        // The record keeps return addresses as the unwinder reports them;
        // its readers look up `pc - 1` for every frame but the fault's.
        self.out.push_frame(if before_insn { ip + 1 } else { ip });
        true
    }

    /// Close the walk: an unwinder that cannot step through the signal frame
    /// never reaches the fault, and then the faulting pc is the whole record.
    fn finish(self) {
        if !self.reached {
            self.out.clear_frames();
            self.out.push_frame(self.fault_pc);
        }
    }
}

#[cfg(unix)]
mod unwind {
    use std::ffi::{c_int, c_void};

    use super::{Collector, FailureRecord, StackBounds};

    #[repr(C)]
    struct UnwindContext {
        _opaque: [u8; 0],
    }

    const URC_NO_REASON: c_int = 0;
    const URC_END_OF_STACK: c_int = 5;

    type TraceFn = unsafe extern "C" fn(*mut UnwindContext, *mut c_void) -> c_int;

    // The platform unwinder: libgcc_s on Linux, LLVM libunwind (as libgcc_s)
    // on FreeBSD, libunwind in libSystem on Darwin. Rust's own unwinding
    // already links it.
    unsafe extern "C" {
        fn _Unwind_Backtrace(trace: TraceFn, arg: *mut c_void) -> c_int;
        fn _Unwind_GetIPInfo(context: *mut UnwindContext, ip_before_insn: *mut c_int) -> usize;
        fn _Unwind_GetCFA(context: *mut UnwindContext) -> usize;
    }

    unsafe extern "C" fn trace(context: *mut UnwindContext, arg: *mut c_void) -> c_int {
        // SAFETY: `capture` passes its live collector as the argument.
        let collector = unsafe { &mut *arg.cast::<Collector<'_>>() };
        let mut before_insn: c_int = 0;
        // SAFETY: the unwinder passes a valid context for this frame.
        let ip = unsafe { _Unwind_GetIPInfo(context, &raw mut before_insn) };
        // SAFETY: as above.
        let cfa = unsafe { _Unwind_GetCFA(context) };
        if collector.visit(ip, before_insn != 0, cfa) {
            URC_NO_REASON
        } else {
            URC_END_OF_STACK
        }
    }

    /// Capture the frames of the thread whose stack is `stack`, starting at
    /// `fault_pc`.
    ///
    /// Called from the fault handler on the alternate stack. The unwinder
    /// steps through the kernel's signal frame into the interrupted context
    /// and reads only CFI and the stack it describes; it does not allocate.
    /// Its table lookup may take the loader's lock, which is recursive for
    /// the faulting thread, so the walk can only wait on another thread that
    /// is itself still running.
    pub(crate) fn capture(fault_pc: usize, stack: StackBounds, out: &mut FailureRecord) {
        out.clear_frames();
        let mut collector = Collector {
            fault_pc,
            stack,
            reached: false,
            steps: 0,
            out,
        };
        // SAFETY: `trace` only uses the collector for the call's duration.
        unsafe { _Unwind_Backtrace(trace, (&raw mut collector).cast()) };
        collector.finish();
    }

    /// Run one walk outside any handler, so the unwinder's lazily bound
    /// symbols and table lookups are resolved before a fault needs them.
    pub(crate) fn warm_up() {
        let mut out = FailureRecord::EMPTY;
        capture(0, StackBounds::UNKNOWN, &mut out);
    }

    /// The walk of a failure raised by code rather than a fault.
    struct Here<'a> {
        skip: usize,
        out: &'a mut [usize],
        /// Each frame's canonical frame address, when asked for.
        cfas: Option<&'a mut [usize]>,
        len: usize,
    }

    unsafe extern "C" fn here(context: *mut UnwindContext, arg: *mut c_void) -> c_int {
        // SAFETY: `capture_current` passes its live walk as the argument.
        let walk = unsafe { &mut *arg.cast::<Here<'_>>() };
        let mut before_insn: c_int = 0;
        // SAFETY: the unwinder passes a valid context for this frame.
        let ip = unsafe { _Unwind_GetIPInfo(context, &raw mut before_insn) };
        if ip == 0 || walk.len == walk.out.len() {
            return URC_END_OF_STACK;
        }
        if walk.skip > 0 {
            walk.skip -= 1;
            return URC_NO_REASON;
        }
        walk.out[walk.len] = ip;
        if let Some(cfas) = walk.cfas.as_deref_mut() {
            // SAFETY: as above.
            cfas[walk.len] = unsafe { _Unwind_GetCFA(context) };
        }
        walk.len += 1;
        URC_NO_REASON
    }

    /// Write the calling thread's return addresses into `out`, innermost
    /// first, after skipping `skip` frames (this one included); returns how
    /// many were written.
    #[inline(never)]
    pub(crate) fn capture_current(skip: usize, out: &mut [usize]) -> usize {
        let mut walk = Here {
            skip,
            out,
            cfas: None,
            len: 0,
        };
        // SAFETY: `here` only uses the walk for the call's duration.
        unsafe { _Unwind_Backtrace(here, (&raw mut walk).cast()) };
        walk.len
    }

    /// As [`capture_current`], also writing each frame's canonical frame
    /// address (the stack pointer at its call) into `cfas`, which is at
    /// least as long as `out`.
    #[inline(never)]
    pub(crate) fn capture_current_frames(
        skip: usize,
        out: &mut [usize],
        cfas: &mut [usize],
    ) -> usize {
        assert!(cfas.len() >= out.len());
        let mut walk = Here {
            skip,
            out,
            cfas: Some(cfas),
            len: 0,
        };
        // SAFETY: `here` only uses the walk for the call's duration.
        unsafe { _Unwind_Backtrace(here, (&raw mut walk).cast()) };
        walk.len
    }
}

#[cfg(test)]
mod tests {
    #[cfg(unix)]
    use super::*;

    #[cfg(unix)]
    const STACK: StackBounds = StackBounds {
        low: 0x10_0000,
        high: 0x20_0000,
        guard: 4096,
    };

    /// Alternate-stack CFA for the handler's frames, thread-stack CFA after.
    #[cfg(unix)]
    const ALT: usize = 0x90_0000;
    #[cfg(unix)]
    const ON: usize = 0x18_0000;

    #[cfg(unix)]
    fn collect(fault_pc: usize, frames: &[(usize, bool, usize)]) -> Vec<(usize, u32)> {
        let mut out = FailureRecord::EMPTY;
        let mut collector = Collector {
            fault_pc,
            stack: STACK,
            reached: false,
            steps: 0,
            out: &mut out,
        };
        for &(ip, before_insn, cfa) in frames {
            if !collector.visit(ip, before_insn, cfa) {
                break;
            }
        }
        collector.finish();
        out.frames()
            .iter()
            .map(|frame| (frame.pc, frame.repeat))
            .collect()
    }

    #[test]
    #[cfg(unix)]
    fn handler_frames_are_skipped_and_recursion_collapses() {
        let mut frames = vec![
            (0x7000, false, ALT),
            (0x7100, false, ALT),
            (0xAAA0, true, ON),
        ];
        frames.extend(std::iter::repeat_n((0xAAB1, false, ON), 1000));
        frames.extend([(0xBBB1, false, ON), (0xCCC1, false, ON)]);
        assert_eq!(
            collect(0xAAA0, &frames),
            [(0xAAA0, 1), (0xAAB1, 1000), (0xBBB1, 1), (0xCCC1, 1)]
        );
    }

    #[test]
    #[cfg(unix)]
    fn an_unwinder_that_skips_the_faulting_frame_still_reports_it() {
        // Darwin: the trampoline steps to the faulting frame's caller.
        let frames = [
            (0x7000, false, ALT),
            (0x7100, false, ALT),
            (0xAAB1, false, ON),
        ];
        assert_eq!(collect(0xAAA4, &frames), [(0xAAA4, 1), (0xAAB1, 1)]);
    }

    #[test]
    #[cfg(unix)]
    fn a_frame_in_the_guard_is_on_the_thread_stack() {
        let frames = [(0x7000, false, ALT), (0xAAB1, false, STACK.low - 8)];
        assert_eq!(collect(0xAAA4, &frames), [(0xAAA4, 1), (0xAAB1, 1)]);
    }

    #[test]
    #[cfg(unix)]
    fn a_walk_that_never_reaches_the_fault_reports_only_its_pc() {
        let frames = [
            (0x7000, false, ALT),
            (0x7100, false, ALT),
            (0x7200, false, ALT),
        ];
        assert_eq!(collect(0x4242, &frames), [(0x4242, 1)]);
    }

    #[test]
    #[cfg(unix)]
    fn a_zero_ip_ends_the_walk() {
        let frames = [
            (0x4242, true, ON),
            (0x5001, false, ON),
            (0, false, ON),
            (0x6001, false, ON),
        ];
        assert_eq!(collect(0x4242, &frames), [(0x4242, 1), (0x5001, 1)]);
    }

    #[test]
    #[cfg(unix)]
    fn the_live_unwinder_without_a_fault_frame_reports_only_its_pc() {
        // Unknown bounds: only the faulting pc can mark the fault frame.
        let mut out = FailureRecord::EMPTY;
        capture(0xDEAD, StackBounds::UNKNOWN, &mut out);
        let frames: Vec<_> = out
            .frames()
            .iter()
            .map(|frame| (frame.pc, frame.repeat))
            .collect();
        assert_eq!(frames, [(0xDEAD, 1)]);
    }

    #[test]
    fn distinct_frames_past_capacity_are_counted() {
        let mut record = crate::failure_record::FailureRecord::EMPTY;
        for pc in 0..(crate::failure_record::MAX_FRAMES + 5) {
            record.push_frame(pc);
        }
        assert_eq!(record.frames().len(), crate::failure_record::MAX_FRAMES);
        assert_eq!(record.frames_omitted, 5);
    }
}
