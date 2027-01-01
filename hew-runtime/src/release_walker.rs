//! One storage traversal for synchronous and resumable value release.
//!
//! The worklist visits collection elements in forward order, map keys before
//! values, and each complete subtree before its next sibling. The synchronous
//! driver calls pure drop thunks; an owning cursor instead yields initialized
//! slots to a caller that drives their consuming release continuations. Both
//! drivers release raw storage only after all nested obligations complete.
//!
//! Ordinary-data destruction may join an active thread-local walk to keep deep
//! values off the native call stack. Resumable cursors retain their own worklist
//! across suspension and never carry a thread-local borrow into authored code.
//!
//! Synchronous fallible closes retain their faults in the innermost release sink
//! until the release finishes. A continuation caller owns and combines its faults
//! while draining every yielded owner, including after cancellation.

use std::cell::{Cell, RefCell};
use std::ffi::c_void;
use std::ptr;

use hew_cabi::value::HewValueLayout;
use hew_cabi::vec::HewVec;

use crate::hashmap::HewLayoutHashMap;

/// One pending step of a release.
///
/// Each item borrows a structure the walker exclusively owns for the duration
/// of the walk. One consuming owner drives each cursor; synchronous release
/// sinks remain thread-local.
#[derive(Debug)]
pub(crate) enum ReleaseItem {
    /// Defining code retained until all preceding value and storage work finishes.
    CodeRoot(crate::code_owner::CodeRoot),
    /// Prepare and consume one actor-owned Rc survivor wave incrementally.
    RcSurvivors(Box<crate::rc::RcSurvivors>),
    /// Expand endpoint owners after its final I/O operation is quiescent.
    Sink { sink: *mut crate::stream::HewSink },
    /// Wait for unpublished Pipe admission, then drain the receiving provider.
    Stream {
        stream: *mut crate::stream::HewStream,
    },
    /// One initialized value; the descriptor consumes its semantic owners.
    Value {
        slot: *mut c_void,
        layout: HewValueLayout,
    },
    /// An ordinary string owner from the legacy scalar vector representation.
    String {
        value: *mut hew_cabi::string::HewString,
    },
    /// Raw storage or a reference-count obligation after its value has closed.
    Storage {
        owner: *mut c_void,
        free: unsafe fn(*mut c_void),
    },
    /// Canonical payload backing, retained until preceding typed children close.
    ManagedBacking {
        pointer: *mut c_void,
        bytes: u64,
        free: unsafe fn(*mut c_void),
    },
    /// An exactly laid out outer allocation, after its value has been consumed.
    Allocation {
        pointer: *mut c_void,
        size: usize,
        align: usize,
        /// Canonical payload width, absent for uncharged scratch storage.
        managed_bytes: Option<u64>,
    },
    /// Expand a vector into its elements and then its own storage.
    Vector { vec: *mut HewVec },
    /// Release elements `[next, end)` of `vec`, one per step.
    VectorElements {
        vec: *mut HewVec,
        next: usize,
        end: usize,
    },
    /// Release the vector's element buffer and header.
    VectorStorage { vec: *mut HewVec },
    /// Expand a map into its occupied slots and then its own storage.
    Map { map: *mut HewLayoutHashMap },
    /// Release occupied slots from `next` upward, one per step.
    MapSlots {
        map: *mut HewLayoutHashMap,
        next: usize,
    },
    /// Release the map's entry buffer and header.
    MapStorage { map: *mut HewLayoutHashMap },
    /// An indirect enum node of ordinary data, released by its generated drop
    /// glue. Only the thread's synchronous walk holds one.
    Node {
        node: *mut c_void,
        drop: unsafe extern "C" fn(*mut c_void),
        code: crate::code_owner::CodeRoot,
    },
    /// The payload of an `Rc` whose last strong owner was released. Only the
    /// thread's synchronous walk holds one.
    Shared {
        value: *mut u8,
        layout: HewValueLayout,
    },
}

impl ReleaseItem {
    /// Whether this only frees memory that held a value. The callback of
    /// `Storage` may do more, such as answer a caller or let go of code, and
    /// what the value left may need the code a root keeps loaded.
    fn is_spent_storage(&self) -> bool {
        match self {
            Self::ManagedBacking { .. } | Self::Allocation { .. } => true,
            Self::CodeRoot(root) => root.is_static(),
            _ => false,
        }
    }
}

/// This thread's release walks. One thread-local holds them all, so a release
/// reaches its state through one lookup.
struct Walker {
    /// Pending steps of the walk in progress, reused across releases on this
    /// thread so a release allocates nothing per element.
    pending: RefCell<Vec<ReleaseItem>>,
    /// How many drains are running on this thread.
    drains: Cell<usize>,
    /// Whether the innermost drain releases only ordinary data, so a deferred
    /// release can join it. Any other may be running a `close`, which has to
    /// see its own releases finished.
    joinable: Cell<bool>,
    /// Releases in progress on this thread, innermost last, each holding the
    /// fault its `close` raised and the status that close returned. A frame
    /// arms one around a release the runtime performs for it; a walk arms one
    /// of its own so it finishes releasing before the fault leaves it.
    sinks: RefCell<Vec<Option<(i32, *mut crate::fault::HewFault)>>>,
    /// Steps taken from the worklist.
    #[cfg(test)]
    steps: Cell<usize>,
}

thread_local! {
    static WALKER: Walker = const {
        Walker {
            pending: RefCell::new(Vec::new()),
            drains: Cell::new(0),
            joinable: Cell::new(false),
            sinks: RefCell::new(Vec::new()),
            #[cfg(test)]
            steps: Cell::new(0),
        }
    };
}

/// How many collection elements one worklist step releases. A step stays
/// bounded so a wide collection can be driven in quanta, while the chunk keeps
/// the worklist traffic off the per-element path.
pub(crate) const STEP_ELEMENTS: usize = 64;

/// How many steps this thread has taken from its worklist, and how many wait
/// on it now.
#[cfg(test)]
pub(crate) fn walk_steps() -> (usize, usize) {
    WALKER.with(|walker| (walker.steps.get(), walker.pending.borrow().len()))
}

impl Walker {
    /// Take the next step above `base`, or `None` once this drain is finished.
    fn take_above(&self, base: usize) -> Option<ReleaseItem> {
        let mut pending = self.pending.borrow_mut();
        if pending.len() > base {
            #[cfg(test)]
            self.steps.set(self.steps.get() + 1);
            pending.pop()
        } else {
            None
        }
    }

    /// Run every step queued above `base` and what each of them queues.
    ///
    /// # Safety
    ///
    /// The walk above `base` owns every step queued there.
    unsafe fn run_queued(&self, base: usize) {
        while let Some(step) = self.take_above(base) {
            // SAFETY: every queued step names storage the walk owns. A drop
            // thunk whose `close` fails hands its fault to `held_fault`
            // instead of raising here, so no step unwinds through the
            // worklist and every remaining element is still released.
            unsafe { self.run(step) };
        }
    }

    /// Perform one step, queueing whatever it uncovers.
    ///
    /// # Safety
    ///
    /// `item` must name storage the walk in progress owns.
    unsafe fn run(&self, item: ReleaseItem) {
        if let ReleaseItem::Node { node, drop, code } = item {
            // SAFETY: the walk owns the node; its glue queues the node's children
            // on this walk instead of nesting, and `code` keeps the glue loaded.
            unsafe { drop(node) };
            std::mem::drop(code);
        } else if let ReleaseItem::Value { slot, layout } = item {
            // SAFETY: the walk owns the slot.
            unsafe { release_value(slot, layout) };
        } else {
            // SAFETY: expansion calls no authored code and cannot re-enter the walk.
            let _ = unsafe { expand(item, &mut self.pending.borrow_mut()) };
        }
    }

    /// Release with a sink of its own armed, which the walk's fault leaves
    /// through once `release` has released everything.
    fn with_sink(&self, release: impl FnOnce()) {
        self.sinks.borrow_mut().push(None);
        release();
        // The walk is complete and every element is released exactly once, so
        // the fault a `close` raised during it can now leave it: into the sink
        // the caller armed, or, with none, out through the trap path.
        let held = self.sinks.borrow_mut().pop().flatten();
        if let Some((code, fault)) = held {
            // SAFETY: `held_fault` transferred one unique fault owner.
            unsafe { crate::fault::hew_fault_trap(code, fault) };
        }
    }
}

/// Whether a walk is already draining on this thread.
pub(crate) fn walking() -> bool {
    WALKER.with(|walker| walker.drains.get() != 0)
}

/// Drive `item` and everything it queues to completion.
///
/// The drain owns the worklist above its own entry, so a nested `release_now`
/// finishes its subtree without disturbing the outer walk.
///
/// # Safety
///
/// `item` must name a structure this call exclusively owns.
unsafe fn drain(walker: &Walker, item: ReleaseItem, ordinary: bool) {
    walker.with_sink(|| {
        let walk = Walk::begin(walker, ordinary);
        // SAFETY: the walk owns the item and everything it queues.
        unsafe {
            walker.run(item);
            walker.run_queued(walk.base);
        }
    });
}

/// The release sinks a turn armed, which stay its own while it is parked.
pub(crate) type ParkedReleaseSinks = Vec<Option<(i32, *mut crate::fault::HewFault)>>;

/// Take the turn's armed release sinks off the thread at a park.
///
/// A turn that parks with no sink armed leaves the thread's empty worklist,
/// and its capacity, in place, so the next release on this thread does not
/// allocate a fresh one.
pub(crate) fn take_release_sinks_for_park() -> ParkedReleaseSinks {
    WALKER.with(|walker| {
        let mut sinks = walker.sinks.borrow_mut();
        if sinks.is_empty() {
            Vec::new()
        } else {
            std::mem::take(&mut *sinks)
        }
    })
}

/// Give a resumed turn back the release sinks it armed.
pub(crate) fn restore_release_sinks_after_park(parked: ParkedReleaseSinks) {
    WALKER.with(|walker| {
        let mut sinks = walker.sinks.borrow_mut();
        if !parked.is_empty() || !sinks.is_empty() {
            *sinks = parked;
        }
    });
}

/// Arm a sink for the release about to run on this thread.
pub(crate) fn arm_release_sink() {
    WALKER.with(|walker| walker.sinks.borrow_mut().push(None));
}

/// Take back the innermost sink and whatever fault it collected.
pub(crate) fn disarm_release_sink() -> Option<(i32, *mut crate::fault::HewFault)> {
    WALKER.with(|walker| walker.sinks.borrow_mut().pop().flatten())
}

/// Arm a release sink around a release the runtime performs for a frame.
///
/// Generated code brackets a collection, shared-handle, callable or erased
/// release with this pair so a `close` that fails inside it reaches the frame
/// that asked for the release instead of the trap path.
#[no_mangle]
pub extern "C" fn hew_release_fault_begin() {
    arm_release_sink();
}

/// End the innermost release sink, transferring the fault it collected.
///
/// Returns null when the release raised nothing. `status_out` receives the
/// status the failing `close` returned, which is the status the frame keeps
/// when this fault becomes its own.
///
/// # Safety
/// `status_out` must be a live, writable `i32`.
#[no_mangle]
#[must_use]
pub unsafe extern "C" fn hew_release_fault_end(
    status_out: *mut i32,
) -> *mut crate::fault::HewFault {
    let Some((code, fault)) = disarm_release_sink() else {
        return std::ptr::null_mut();
    };
    // SAFETY: the caller supplies one live status slot.
    unsafe { *status_out = code };
    fault
}

/// The walk in progress, restoring the worklist even if a step unwinds.
struct Walk<'a> {
    walker: &'a Walker,
    base: usize,
    joinable: bool,
}

impl<'a> Walk<'a> {
    /// A walk with nothing queued yet.
    fn begin(walker: &'a Walker, ordinary: bool) -> Self {
        let base = walker.pending.borrow().len();
        walker.drains.set(walker.drains.get() + 1);
        Self {
            walker,
            base,
            joinable: walker.joinable.replace(ordinary),
        }
    }
}

impl Drop for Walk<'_> {
    fn drop(&mut self) {
        self.walker.pending.borrow_mut().truncate(self.base);
        self.walker.drains.set(self.walker.drains.get() - 1);
        self.walker.joinable.set(self.joinable);
    }
}

/// Record a failing `close`'s fault against the release in progress.
///
/// Returns `false` with no sink armed, where the caller raises the fault
/// itself. With one armed, the fault stays until that release finishes, so a
/// `close` that fails partway through does not strand what the release still
/// owns, and the frame that asked for the release is the one that owns the
/// outcome.
///
/// # Safety
///
/// `fault` must transfer one live, unique, non-null fault owner.
pub(crate) unsafe fn held_fault(code: i32, fault: *mut crate::fault::HewFault) -> bool {
    WALKER.with(|walker| {
        let mut sinks = walker.sinks.borrow_mut();
        let Some(sink) = sinks.last_mut() else {
            return false;
        };
        *sink = Some(match sink.take() {
            // The first failing `close` names the failure; a later one during
            // the same release joins it as a secondary diagnostic.
            Some((first, primary)) => (first, unsafe {
                // SAFETY: both owners are unique and distinct.
                crate::fault::hew_fault_combine(primary, fault)
            }),
            None => (code, fault),
        });
        true
    })
}

/// Release `item` synchronously, before returning to the caller.
///
/// # Safety
///
/// `item` must name a structure this call exclusively owns.
pub(crate) unsafe fn release_now(item: ReleaseItem) {
    // SAFETY: forwarded ownership contract.
    WALKER.with(|walker| unsafe { drain(walker, item, false) });
}

/// Release `item`, joining the release of ordinary data it is part of.
///
/// Only ordinary data reaches here, so completing later within the same
/// release is unobservable.
///
/// # Safety
///
/// `item` must name a structure this call exclusively owns, and its whole
/// reachable subtree must be ordinary data.
pub(crate) unsafe fn release_deferred(item: ReleaseItem) {
    WALKER.with(|walker| {
        if walker.joinable.get() {
            walker.pending.borrow_mut().push(item);
        } else {
            // SAFETY: forwarded ownership contract.
            unsafe { drain(walker, item, true) };
        }
    });
}

/// Release one value of ordinary data, joining the walk of ordinary data in
/// progress, where `join` waits its turn as [`release_deferred`] would queue
/// it. With none in progress, `here` releases the value now in a walk that its
/// nested releases join; `here` calls the `settle` it is given to finish what
/// it queued so far, and whatever is still queued when it returns is released
/// before this returns, also after a `close` fails.
///
/// # Safety
///
/// As [`release_deferred`], for the item `join` makes and for what `here`
/// releases.
pub(crate) unsafe fn release_deferred_or(
    join: impl FnOnce() -> ReleaseItem,
    here: impl FnOnce(&dyn Fn()),
) {
    WALKER.with(|walker| {
        if walker.joinable.get() {
            walker.pending.borrow_mut().push(join());
            return;
        }
        walker.with_sink(|| {
            let walk = Walk::begin(walker, true);
            // SAFETY: the walk owns everything the value's release queues.
            let settle = || unsafe { walker.run_queued(walk.base) };
            here(&settle);
            settle();
        });
    });
}

/// Release an indirect enum node of ordinary data through its generated drop
/// glue, joining a walk already in progress. The glue releases each child node
/// through this entry too, so a value of any depth is released in constant
/// native stack.
///
/// Codegen emits this where physical MIR proved the node's whole subtree is
/// ordinary data, so releasing it later within the same walk is unobservable.
///
/// # Safety
/// `node` is an indirect enum node this call exclusively owns, `drop` is its
/// generated glue, and `code_owner` is null or the defining image's live slot.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_variant_free_walk(
    node: *mut c_void,
    drop: unsafe extern "C" fn(*mut c_void),
    code_owner: *const hew_cabi::code::HewCodeLeaseSlot,
) {
    // SAFETY: the calling glue's own image is live while it runs.
    let code = unsafe { crate::code_owner::CodeRoot::acquire(code_owner) };
    // SAFETY: forwarded ownership contract.
    unsafe { release_deferred(ReleaseItem::Node { node, drop, code }) };
}

/// Release the initialized `slot` through its exact descriptor.
///
/// # Safety
///
/// The caller owns the initialized slot, and `layout` is its descriptor.
pub(crate) unsafe fn release_value(slot: *mut c_void, layout: HewValueLayout) {
    if layout.release_start.is_some() {
        // A synchronous caller cannot discharge a resumable obligation.
        std::process::abort();
    }
    if let Some(drop) = layout.drop_fn {
        // SAFETY: the caller's value owner pins the canonical descriptor.
        let _code = unsafe { crate::code_owner::CodeRoot::acquire(layout.code_owner) };
        // SAFETY: the caller owns the initialized slot and exact descriptor.
        unsafe { drop(slot) };
    }
}

/// Refund `bytes` of managed backing at `pointer` to the account releasing
/// it, then free it through `free`.
///
/// # Safety
///
/// The caller owns the backing, and `free` releases exactly that storage.
pub(crate) unsafe fn release_backing(
    pointer: *mut c_void,
    bytes: u64,
    free: unsafe fn(*mut c_void),
) {
    if let Some(owner) = crate::owned_value_budget::current_owner() {
        owner.release_backing(pointer, bytes);
    }
    // SAFETY: forwarded ownership contract.
    unsafe { free(pointer) };
}

/// Expand storage without executing any selected semantic value callback.
unsafe fn expand(
    item: ReleaseItem,
    pending: &mut Vec<ReleaseItem>,
) -> Option<hew_observe_protocol::RcSweep> {
    // SAFETY: the caller owns the item and retains queued storage until release.
    unsafe {
        match item {
            ReleaseItem::CodeRoot(root) => drop(root),
            ReleaseItem::RcSurvivors(wave) => return wave.step(pending),
            ReleaseItem::Sink { sink } => crate::stream::expand_sink(sink, pending),
            ReleaseItem::Stream { stream } => {
                if !crate::stream::prepare_stream_release(stream, ptr::null()) {
                    std::process::abort();
                }
                crate::stream::expand_stream_release(stream, pending);
            }
            ReleaseItem::Value { .. } => pending.push(item),
            ReleaseItem::String { value } => crate::string::hew_string_drop_managed(value),
            ReleaseItem::Storage { owner, free } => free(owner),
            ReleaseItem::ManagedBacking {
                pointer,
                bytes,
                free,
            } => release_backing(pointer, bytes, free),
            ReleaseItem::Allocation {
                pointer,
                size,
                align,
                managed_bytes,
            } => {
                if let (Some(owner), Some(bytes)) =
                    (crate::owned_value_budget::current_owner(), managed_bytes)
                {
                    owner.release_backing(pointer, bytes);
                }
                crate::mem::hew_dealloc(pointer.cast(), size as u64, align as u64);
            }
            ReleaseItem::Vector { vec } => crate::vec::expand_vector(vec, pending),
            ReleaseItem::VectorElements { vec, next, end } => {
                crate::vec::release_element_chunk(vec, next, end, pending);
            }
            ReleaseItem::VectorStorage { vec } => crate::vec::free_vector_storage(vec),
            ReleaseItem::Map { map } => crate::hashmap::expand_map(map, pending),
            ReleaseItem::MapSlots { map, next } => {
                crate::hashmap::release_slot_chunk(map, next, pending);
            }
            ReleaseItem::MapStorage { map } => crate::hashmap::free_map_storage(map),
            ReleaseItem::Node { node, drop, code } => {
                drop(node);
                std::mem::drop(code);
            }
            ReleaseItem::Shared { value, layout } => {
                crate::rc::expand_payload(value, layout, pending);
            }
        }
    }
    None
}

fn same_account(
    left: Option<&crate::owned_value_budget::ValueOwner>,
    right: Option<&crate::owned_value_budget::ValueOwner>,
) -> bool {
    match (left, right) {
        (None, None) => true,
        (Some(left), Some(right)) => left.same_account(right),
        _ => false,
    }
}

/// An owning release traversal. Each yielded slot remains live until the next
/// call, which is permitted only after its consuming callback has completed.
#[derive(Debug)]
pub struct HewReleaseCursor {
    pending: Vec<ReleaseItem>,
    current_layout: Option<HewValueLayout>,
    current_slot: *mut c_void,
    remaining: usize,
    /// Where owners left by the current value's release go: after its storage
    /// and any it left before, and ahead of its next sibling.
    left_at: usize,
    rc_sweep: Option<hew_observe_protocol::RcSweep>,
    #[allow(
        clippy::option_option,
        reason = "absence preserves the invocation owner; Some(None) explicitly selects unbounded ownership"
    )]
    value_owner: Option<Option<crate::owned_value_budget::ValueOwner>>,
}

impl HewReleaseCursor {
    /// Stamp cleanup with the account that owns its unconsumed payload.
    pub(crate) fn set_value_owner(&mut self, owner: Option<crate::owned_value_budget::ValueOwner>) {
        self.value_owner = Some(owner);
    }

    /// Move an owner into independent storage before its receiver is mutated.
    /// # Safety
    /// `slot` is initialized with this exact layout. The caller must cease
    /// owning its old bits after this call; no semantic clone occurs.
    pub(crate) unsafe fn detached(slot: *const c_void, layout: HewValueLayout) -> *mut Self {
        if layout.drop_fn.is_none() && layout.release_start.is_none() {
            return ptr::null_mut();
        }
        // SAFETY: the exact descriptor supplies valid allocation geometry;
        // even zero-sized owners need a non-null cursor slot.
        unsafe {
            let size = layout.size.max(1);
            let storage = crate::mem::hew_alloc(size as u64, layout.align as u64);
            ptr::copy_nonoverlapping(slot.cast::<u8>(), storage, layout.size);
            Self::new(vec![
                ReleaseItem::Allocation {
                    pointer: storage.cast(),
                    size,
                    align: layout.align,
                    managed_bytes: None,
                },
                ReleaseItem::Value {
                    slot: storage.cast(),
                    layout,
                },
            ])
        }
    }

    /// Leave owners for this traversal to release once the current value's own
    /// release returns.
    fn leave(&mut self, owners: Vec<ReleaseItem>) {
        self.pending.splice(self.left_at..self.left_at, owners);
    }

    pub(crate) fn new(pending: Vec<ReleaseItem>) -> *mut Self {
        Box::into_raw(Box::new(Self {
            pending,
            current_layout: None,
            current_slot: ptr::null_mut(),
            remaining: STEP_ELEMENTS,
            left_at: 0,
            rc_sweep: None,
            value_owner: None,
        }))
    }

    /// Transfer initialized value obligations while their enclosing owner pins storage.
    pub(crate) fn values(
        values: impl IntoIterator<Item = (*mut c_void, HewValueLayout)>,
    ) -> *mut Self {
        let mut pending: Vec<_> = values
            .into_iter()
            .filter_map(|(slot, layout)| {
                (layout.drop_fn.is_some() || layout.release_start.is_some())
                    .then_some(ReleaseItem::Value { slot, layout })
            })
            .collect();
        pending.reverse();
        if pending.is_empty() {
            ptr::null_mut()
        } else {
            Self::new(pending)
        }
    }

    pub(crate) unsafe fn payload(
        slot: *mut c_void,
        size: usize,
        start: hew_cabi::value::HewValueReleaseStart,
        free_storage: bool,
    ) -> *mut Self {
        unsafe fn free_payload(slot: *mut c_void) {
            // SAFETY: the caller transferred a sized-block payload allocation.
            unsafe { crate::mem::buf_free(slot) };
        }
        let mut pending = Vec::new();
        if free_storage {
            pending.push(ReleaseItem::Storage {
                owner: slot,
                free: free_payload,
            });
        }
        if !slot.is_null() {
            pending.push(ReleaseItem::Value {
                slot,
                layout: HewValueLayout {
                    code_owner: core::ptr::null(),
                    managed: core::ptr::null(),
                    size,
                    align: 1,
                    ownership_kind: hew_cabi::value::HewTypeOwnershipKind::LayoutManaged,
                    clone_fn: None,
                    drop_fn: None,

                    release_start: Some(start),
                },
            });
        }
        Self::new(pending)
    }

    pub(crate) unsafe fn after(cursor: *mut Self, item: ReleaseItem) {
        // SAFETY: the caller owns this fresh cursor before any consumption.
        unsafe { (*cursor).pending.insert(0, item) };
    }

    /// Join freshly created cursors in consuming source order.
    pub(crate) unsafe fn join(
        cursors: impl IntoIterator<Item = *mut Self, IntoIter: DoubleEndedIterator>,
    ) -> *mut Self {
        let mut joined: Option<Box<Self>> = None;
        #[allow(
            clippy::option_option,
            reason = "absence inherits the invocation; Some(None) selects unbounded ownership"
        )]
        let mut value_owner: Option<Option<crate::owned_value_budget::ValueOwner>> = None;
        for cursor in cursors.into_iter().rev() {
            if cursor.is_null() {
                continue;
            }
            // SAFETY: each cursor transfers its unique ownership before its first step.
            let cursor = unsafe { Box::from_raw(cursor) };
            assert!(cursor.current_layout.is_none());
            if let Some(owner) = &cursor.value_owner {
                if let Some(previous) = &value_owner {
                    assert!(
                        same_account(previous.as_ref(), owner.as_ref()),
                        "joined cleanup cursors belong to different accounts"
                    );
                } else {
                    value_owner = Some(owner.clone());
                }
            }
            if cursor.pending.is_empty() {
                continue;
            }
            if let Some(joined) = &mut joined {
                joined.pending.extend(cursor.pending);
            } else {
                // Reuse the last source cursor and its existing worklist allocation.
                joined = Some(cursor);
            }
        }
        joined.map_or(ptr::null_mut(), |mut joined| {
            joined.value_owner = value_owner;
            Box::into_raw(joined)
        })
    }

    pub(crate) fn envelopes(
        values: Vec<Vec<u8>>,
        layout: Option<HewValueLayout>,
        after: ReleaseItem,
    ) -> *mut Self {
        unsafe fn free_envelope(owner: *mut c_void) {
            // SAFETY: each item transfers one Box<Vec<u8>> after its value closes.
            drop(unsafe { Box::from_raw(owner.cast::<Vec<u8>>()) });
        }
        let mut pending = vec![after];
        for value in values.into_iter().rev() {
            let mut value = Box::new(value);
            let slot = value.as_mut_ptr().cast();
            if let Some(layout) = layout {
                if layout.ownership_kind == hew_cabi::value::HewTypeOwnershipKind::LayoutManaged
                    && value.len() != layout.size
                {
                    std::process::abort();
                }
            }
            pending.push(ReleaseItem::Storage {
                owner: Box::into_raw(value).cast(),
                free: free_envelope,
            });
            if let Some(layout) = layout {
                if layout.ownership_kind == hew_cabi::value::HewTypeOwnershipKind::LayoutManaged {
                    pending.push(ReleaseItem::Value { slot, layout });
                }
            }
        }
        Self::new(pending)
    }
}

/// A runtime operation's consuming callback driver. Kept boxed because a
/// pending generated frame retains the address of its child fault output.
#[derive(Debug)]
pub(crate) struct ReleaseDriver {
    cursor: *mut HewReleaseCursor,
    state: *mut crate::coro_state::HewCoroState,
    frame: *mut c_void,
    child_fault: *mut crate::fault::HewFault,
    fault: *mut crate::fault::HewFault,
    done: bool,
    rc_sweep: Option<hew_observe_protocol::RcSweep>,
    value_owner: Option<crate::owned_value_budget::ValueOwner>,
    active_code: Option<crate::code_owner::CodeRoot>,
}

impl ReleaseDriver {
    /// Cancel the active callback while keeping this driver's remaining
    /// release slots available for normal cleanup.
    pub(crate) fn cancel_active(&self) {
        if !self.state.is_null() {
            // SAFETY: the driver owns this child invocation until it finishes.
            unsafe { crate::coro_state::hew_coro_state_cancel(self.state) };
        }
    }

    #[expect(
        clippy::unnecessary_box_returns,
        reason = "generated child frames retain fault output addresses in this allocation"
    )]
    pub(crate) fn new(cursor: *mut HewReleaseCursor) -> Box<Self> {
        // SAFETY: the caller transfers its live optional cursor to this driver.
        let owner = unsafe { cursor.as_ref() }
            .and_then(|cursor| cursor.value_owner.clone())
            .unwrap_or_else(crate::owned_value_budget::current_owner);
        Self::with_value_owner(cursor, owner)
    }

    /// Retain the payload's account across asynchronous authored cleanup.
    #[expect(
        clippy::unnecessary_box_returns,
        reason = "Generated callbacks retain driver output addresses"
    )]
    pub(crate) fn with_value_owner(
        cursor: *mut HewReleaseCursor,
        value_owner: Option<crate::owned_value_budget::ValueOwner>,
    ) -> Box<Self> {
        Box::new(Self {
            cursor,
            state: ptr::null_mut(),
            frame: ptr::null_mut(),
            child_fault: ptr::null_mut(),
            fault: ptr::null_mut(),
            done: cursor.is_null(),
            rc_sweep: None,
            value_owner,
            active_code: None,
        })
    }

    /// # Safety
    /// The driver remains boxed and uniquely driven through completion. The
    /// invocation is live through this poll and supplies its retained waker.
    pub(crate) unsafe fn poll(&mut self, parent: *mut crate::coro_state::HewCoroState) -> bool {
        // SAFETY: the caller owns this driver and its parent through the poll.
        let owner = self.value_owner.clone();
        // SAFETY: the release driver exclusively owns these cursor items and retains their descriptor and source storage.
        crate::owned_value_budget::with_value_owner(&owner, || unsafe {
            self.poll_inner(parent, None, None)
        })
    }

    /// As [`Self::poll`], where a poll in a callback may park the turn
    /// through this driver.
    ///
    /// # Safety
    /// As [`Self::poll`].
    pub(crate) unsafe fn poll_through(
        &mut self,
        parent: *mut crate::coro_state::HewCoroState,
        through: &crate::turn_poll::ParkThrough,
    ) -> bool {
        let owner = self.value_owner.clone();
        // SAFETY: as in `poll`.
        crate::owned_value_budget::with_value_owner(&owner, || unsafe {
            self.poll_inner(parent, None, Some(through))
        })
    }

    /// Drive a terminal hook with its executing child visible to stop polling.
    /// # Safety
    /// The caller owns the actor activation, driver and parent through the poll.
    pub(crate) unsafe fn poll_terminal_hook(
        &mut self,
        parent: *mut crate::coro_state::HewCoroState,
        actor: &crate::actor::HewActor,
    ) -> bool {
        // SAFETY: activation ownership pins the actor and both invocations.
        let owner = self.value_owner.clone();
        // SAFETY: the release driver exclusively owns these cursor items and retains their descriptor and source storage.
        crate::owned_value_budget::with_value_owner(&owner, || unsafe {
            self.poll_inner(parent, Some(actor), None)
        })
    }

    unsafe fn poll_inner(
        &mut self,
        parent: *mut crate::coro_state::HewCoroState,
        terminal_actor: Option<&crate::actor::HewActor>,
        through: Option<&crate::turn_poll::ParkThrough>,
    ) -> bool {
        use crate::coro_state::{
            hew_coro_state_cleanup_child, hew_coro_state_free, hew_coro_state_set_cleanup_fault,
            hew_coro_state_status, CoroStatus,
        };
        // The driver holds no thread-bound state while a callback runs, so a
        // poll there may park the turn through it.
        let callback = |call: &mut dyn FnMut()| match through {
            Some(through) => through.call(call),
            None => call(),
        };
        // SAFETY: this owner serializes every callback and retains each slot
        // until its child frame has completed and been destroyed.
        unsafe {
            while !self.done {
                if !self.state.is_null() {
                    if hew_coro_state_status(self.state) == CoroStatus::Pending as i32 {
                        if self.frame.is_null() {
                            std::process::abort();
                        }
                        let _binding = terminal_actor.map(|actor| {
                            crate::actor_native::bind_checked_invocation(actor, self.state)
                        });
                        let frame = self.frame;
                        callback(&mut || crate::cont::hew_cont_resume(frame));
                    }
                    if hew_coro_state_status(self.state) == CoroStatus::Pending as i32 {
                        return false;
                    }
                    if !self.frame.is_null() {
                        if !crate::cont::hew_cont_done(self.frame) {
                            std::process::abort();
                        }
                        crate::cont::hew_cont_destroy(self.frame);
                        self.frame = ptr::null_mut();
                    }
                    hew_coro_state_free(self.state);
                    self.state = ptr::null_mut();
                    // The callback frame is gone; releasing its last carrier
                    // could not retire the code while that frame was active.
                    self.active_code = None;
                    self.fault = crate::fault::hew_fault_combine(
                        self.fault,
                        std::mem::take(&mut self.child_fault),
                    );
                }
                let mut slot = ptr::null_mut();
                let status = hew_release_poll(self.cursor, parent, &raw mut slot);
                if status == 0 {
                    return false;
                }
                if status == 2 {
                    self.rc_sweep = (*self.cursor).rc_sweep.take();
                    hew_release_finish(self.cursor);
                    self.cursor = ptr::null_mut();
                    self.done = true;
                    break;
                }
                let layout = *hew_release_layout(self.cursor);
                if let Some(start) = layout.release_start {
                    self.active_code =
                        Some(crate::code_owner::CodeRoot::acquire(layout.code_owner));
                    if !self.fault.is_null() {
                        hew_coro_state_set_cleanup_fault(parent, self.fault);
                    }
                    self.state = hew_coro_state_cleanup_child(parent);
                    if self.state.is_null() {
                        std::process::abort();
                    }
                    (*self.state)
                        .execution_mut()
                        .value_owner
                        .clone_from(&self.value_owner);
                    (*self.state).execution_mut().release_queue = self.cursor;
                    {
                        let _binding = terminal_actor.map(|actor| {
                            crate::actor_native::bind_checked_invocation(actor, self.state)
                        });
                        let child_fault = (&raw mut self.child_fault).cast();
                        let state = self.state.cast();
                        let mut frame = ptr::null_mut();
                        callback(&mut || frame = start(slot, child_fault, state));
                        self.frame = frame;
                    }
                    if hew_coro_state_status(self.state) == CoroStatus::Pending as i32 {
                        return false;
                    }
                } else if let Some(drop) = layout.drop_fn {
                    let _code = crate::code_owner::CodeRoot::acquire(layout.code_owner);
                    arm_release_sink();
                    callback(&mut || drop(slot));
                    if let Some((_, fault)) = disarm_release_sink() {
                        self.fault = crate::fault::hew_fault_combine(self.fault, fault);
                    }
                }
            }
            true
        }
    }

    /// Hand back the owners this driver has yet to release while the next of
    /// them waits for other work. Returns null while a callback runs.
    pub(crate) fn take_waiting(&mut self) -> *mut HewReleaseCursor {
        if self.done || !self.state.is_null() {
            return ptr::null_mut();
        }
        self.done = true;
        std::mem::take(&mut self.cursor)
    }

    pub(crate) fn take_rc_sweep(&mut self) -> Option<hew_observe_protocol::RcSweep> {
        assert!(self.done);
        self.rc_sweep.take()
    }

    pub(crate) fn take_fault(&mut self) -> *mut crate::fault::HewFault {
        if !self.done {
            std::process::abort();
        }
        std::mem::take(&mut self.fault)
    }
}

/// Take one value out of `slot` as a traversal of its own.
/// # Safety
/// `slot` holds an initialized value of this exact layout, which the caller
/// gives up.
#[no_mangle]
pub unsafe extern "C" fn hew_release_value_begin(
    slot: *const c_void,
    layout: *const HewValueLayout,
) -> *mut HewReleaseCursor {
    // SAFETY: forwarded ownership and descriptor.
    unsafe { HewReleaseCursor::detached(slot, *layout) }
}

/// Release what `cursor` holds outside every account: a value that was built
/// but never published was never charged to one. Returns `cursor`.
/// # Safety
/// `cursor` is null or a fresh traversal that the caller owns.
#[no_mangle]
pub unsafe extern "C" fn hew_release_unpublished(
    cursor: *mut HewReleaseCursor,
) -> *mut HewReleaseCursor {
    // SAFETY: forwarded exclusive ownership.
    if let Some(cursor) = unsafe { cursor.as_mut() } {
        cursor.set_value_owner(None);
    }
    cursor
}

/// Leave `cursor` to the traversal that started the release running in `state`,
/// which continues with it when that release returns. A chain released this way
/// takes the same native stack at any length. Returns 0, and leaves `cursor`
/// with the caller, where no traversal started this release or it gives storage
/// back to another account.
///
/// What is left is released in the order it was left. A release that leaves
/// anything must also leave whatever has to follow it.
/// # Safety
/// `state` is the live invocation of a consuming release, which owns the fresh
/// optional `cursor`.
#[no_mangle]
pub unsafe extern "C" fn hew_release_leave(
    state: *const crate::coro_state::HewCoroState,
    cursor: *mut HewReleaseCursor,
) -> i32 {
    // SAFETY: the driver keeps its cursor and waits for this release to return,
    // so nothing else reaches either cursor.
    unsafe {
        let execution = (*state).execution();
        let queue = execution.release_queue;
        if queue.is_null() {
            return 0;
        }
        if let Some(waiting) = cursor.as_ref() {
            debug_assert!(waiting.current_layout.is_none());
            if waiting
                .value_owner
                .as_ref()
                .is_some_and(|owner| !same_account(owner.as_ref(), execution.value_owner.as_ref()))
            {
                return 0;
            }
            (*queue).leave(Box::from_raw(cursor).pending);
        }
    }
    1
}

/// Transfer a typed cursor into the common asynchronous callback driver.
/// # Safety
/// The caller transfers one fresh optional cursor and drives it to completion.
#[no_mangle]
pub unsafe extern "C" fn hew_release_driver_new(cursor: *mut HewReleaseCursor) -> *mut c_void {
    Box::into_raw(ReleaseDriver::new(cursor)).cast()
}

/// # Safety
/// Driver is exclusively retained and parent invocation is live through poll.
#[no_mangle]
pub unsafe extern "C" fn hew_release_driver_poll(
    driver: *mut c_void,
    parent: *mut crate::coro_state::HewCoroState,
) -> i32 {
    let through = crate::turn_poll::ParkThrough::open();
    // SAFETY: generated cleanup exclusively owns the boxed driver.
    i32::from(unsafe { (&mut *driver.cast::<ReleaseDriver>()).poll_through(parent, &through) })
}

/// # Safety
/// Driver completed; this transfers its one remaining fault owner.
#[no_mangle]
pub unsafe extern "C" fn hew_release_driver_fault(
    driver: *mut c_void,
) -> *mut crate::fault::HewFault {
    // SAFETY: terminal driver is exclusively retained by its cleanup frame.
    unsafe { (&mut *driver.cast::<ReleaseDriver>()).take_fault() }
}

/// # Safety
/// Driver completed and its fault was taken; the caller relinquishes it.
#[no_mangle]
pub unsafe extern "C" fn hew_release_driver_free(driver: *mut c_void) {
    // SAFETY: the caller transfers this terminal allocation exactly once.
    drop(unsafe { Box::from_raw(driver.cast::<ReleaseDriver>()) });
}

/// Typed protocol-slot adapter for a cleanup driver.
/// # Safety
/// The slot retains one frozen optional driver pointer during this walk.
#[no_mangle]
pub unsafe extern "C" fn hew_managed_visit_release_driver_slot(
    slot: *const c_void,
    visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
) -> i32 {
    // SAFETY: this canonical protocol descriptor matches the compiler's slot.
    unsafe { hew_managed_visit_release_driver(slot.cast::<*mut c_void>().read(), visitor) }
}

/// Visit the typed obligations still owned by one suspended cleanup driver.
/// # Safety
/// Its provider freezes execution and retains the driver throughout this walk.
pub unsafe extern "C" fn hew_managed_visit_release_driver(
    driver: *mut c_void,
    visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
) -> i32 {
    use crate::owned_value_budget::transfer;
    use hew_cabi::managed::HewManagedWalkKind;
    // SAFETY: the provider lends its exclusive frozen cleanup state.
    unsafe {
        let Some(driver) = driver.cast::<ReleaseDriver>().as_mut() else {
            return 0;
        };
        if (*visitor).kind == HewManagedWalkKind::CommitTransfer {
            driver.value_owner = transfer::destination_owner(visitor);
            if let Some(cursor) = driver.cursor.as_mut() {
                cursor.set_value_owner(driver.value_owner.clone());
            }
        }
        let status =
            crate::owned_value_budget::frame::hew_managed_visit_invocation(driver.state, visitor);
        if status != 0 {
            return status;
        }
        visit_cursor(driver.cursor, visitor, driver.state.is_null())
    }
}

/// Visit the cursor's remaining typed obligations without constructing a driver.
/// # Safety
/// The caller freezes the cursor and owns its current slot unless an active child does.
pub(crate) unsafe fn visit_cursor(
    cursor: *mut HewReleaseCursor,
    visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
    visit_current: bool,
) -> i32 {
    use crate::owned_value_budget::{transfer, visit};
    use hew_cabi::managed::{visit_value, HewManagedWalkKind};
    // SAFETY: the provider retains and freezes the exact pending cursor items.
    unsafe {
        let Some(cursor) = cursor.as_mut() else {
            return 0;
        };
        if (*visitor).kind == HewManagedWalkKind::CommitTransfer {
            cursor.set_value_owner(transfer::destination_owner(visitor));
        }
        let complete = (*visitor).complete();
        let visitor = &raw const complete;
        // Once a callback starts, its ordinary invocation occupancy owns the
        // transferred value; the original cursor slot may already be consumed.
        if visit_current {
            if let Some(layout) = cursor.current_layout.as_ref() {
                let status = visit_value(layout, cursor.current_slot, visitor);
                if status != 0 {
                    return status;
                }
            }
        }
        for item in cursor.pending.iter().rev() {
            let status = match item {
                ReleaseItem::Value { slot, layout } => visit_value(layout, *slot, visitor),
                ReleaseItem::String { value } => visit::hew_managed_visit_string(
                    (value as *const *mut hew_cabi::string::HewString).cast(),
                    visitor,
                ),
                ReleaseItem::ManagedBacking { pointer, bytes, .. } => {
                    match visit::storage(visitor, *pointer, *bytes) {
                        hew_cabi::managed::DESCEND | hew_cabi::managed::SKIP_DESCENDANTS => 0,
                        failure => failure,
                    }
                }
                ReleaseItem::Vector { vec } => {
                    visit::hew_managed_visit_vector((vec as *const *mut HewVec).cast(), visitor)
                }
                ReleaseItem::VectorElements { vec, next, end } => {
                    visit::visit_vector_range(*vec, *next, *end, false, visitor)
                }
                ReleaseItem::VectorStorage { vec } => {
                    visit::visit_vector_range(*vec, 0, 0, true, visitor)
                }
                ReleaseItem::Map { map } => visit::hew_managed_visit_map(
                    (map as *const *mut HewLayoutHashMap).cast(),
                    visitor,
                ),
                ReleaseItem::MapSlots { map, next } => {
                    visit::visit_map_range(*map, *next, false, visitor)
                }
                ReleaseItem::MapStorage { map } => {
                    visit::visit_map_range(*map, (**map).cap, true, visitor)
                }
                ReleaseItem::Sink { sink } => crate::stream::sender::hew_managed_visit_sink(
                    (sink as *const *mut crate::stream::HewSink).cast(),
                    visitor,
                ),
                ReleaseItem::Stream { stream } => crate::stream::hew_managed_visit_stream(
                    (stream as *const *mut crate::stream::HewStream).cast(),
                    visitor,
                ),
                ReleaseItem::Allocation {
                    pointer,
                    managed_bytes: Some(bytes),
                    ..
                } => match visit::storage(visitor, *pointer, *bytes) {
                    hew_cabi::managed::DESCEND | hew_cabi::managed::SKIP_DESCENDANTS => 0,
                    failure => failure,
                },
                ReleaseItem::RcSurvivors(wave) => wave.visit(visitor),
                // A node only waits on the thread's synchronous walk, never on
                // a cursor that can be visited.
                ReleaseItem::CodeRoot(_)
                | ReleaseItem::Node { .. }
                | ReleaseItem::Shared { .. }
                | ReleaseItem::Storage { .. }
                | ReleaseItem::Allocation {
                    managed_bytes: None,
                    ..
                } => 0,
            };
            if status != 0 {
                return status;
            }
        }
        0
    }
}

impl Drop for ReleaseDriver {
    fn drop(&mut self) {
        if !self.done {
            std::process::abort();
        }
        // SAFETY: a completed driver owns its untransferred diagnostic.
        unsafe { crate::fault::hew_fault_drop(self.fault) };
    }
}

/// Transfer a vector and its initialized values to a consuming traversal.
/// # Safety
/// A non-null `value` transfers one reference. Other owners remain valid.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_release_begin(value: *mut HewVec) -> *mut HewReleaseCursor {
    HewReleaseCursor::new(
        // SAFETY: caller transfers one physical owner to the release walker.
        if value.is_null() || !unsafe { crate::vec::last_vector(value) } {
            Vec::new()
        } else {
            vec![ReleaseItem::Vector { vec: value }]
        },
    )
}

/// Transfer a fixed array to the shared forward-index release traversal.
/// # Safety
/// Same allocation and ownership contract as `hew_vec_release_begin`.
#[no_mangle]
pub unsafe extern "C" fn hew_array_release_begin(value: *mut HewVec) -> *mut HewReleaseCursor {
    // SAFETY: fixed arrays share the exact vector allocation representation.
    unsafe { hew_vec_release_begin(value) }
}

/// Transfer a map and its occupied slots to a consuming traversal.
/// # Safety
/// A non-null `value` transfers one reference. Other owners remain valid.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_release_begin(
    value: *mut HewLayoutHashMap,
) -> *mut HewReleaseCursor {
    HewReleaseCursor::new(
        // SAFETY: caller transfers one physical owner to the release walker.
        if value.is_null() || !unsafe { crate::hashmap::last_map(value) } {
            Vec::new()
        } else {
            vec![ReleaseItem::Map { map: value }]
        },
    )
}

/// Yield the next initialized owner, or null once all storage is released.
/// # Safety
/// The cursor is uniquely owned. Its previous yielded callback has completed,
/// including after failure or cancellation; the caller must drain all items.
#[no_mangle]
pub unsafe extern "C" fn hew_release_next(cursor: *mut HewReleaseCursor) -> *mut c_void {
    // SAFETY: the caller owns this cursor through completion.
    let cursor = unsafe { &mut *cursor };
    cursor.current_layout = None;
    cursor.current_slot = ptr::null_mut();
    while let Some(item) = cursor.pending.pop() {
        if let ReleaseItem::Value { slot, layout } = item {
            cursor.current_layout = Some(layout);
            cursor.current_slot = slot;
            return slot;
        }
        // SAFETY: the cursor owns each item and all storage below its children.
        if let Some(summary) = unsafe { expand(item, &mut cursor.pending) } {
            cursor.rc_sweep = Some(summary);
        }
    }
    ptr::null_mut()
}

/// Poll at most one cursor quantum, returning pending (0), a payload (1), or
/// completion (2). Internal work retains the same invocation's wake target.
///
/// # Safety
/// The cursor obeys `hew_release_next`'s ownership contract; `state` is live,
/// and `slot` points to writable pointer storage through this call.
#[no_mangle]
pub unsafe extern "C" fn hew_release_poll(
    cursor: *mut HewReleaseCursor,
    state: *const crate::coro_state::HewCoroState,
    slot: *mut *mut c_void,
) -> i32 {
    // SAFETY: the caller exclusively drives this cursor and owns its slot.
    let cursor = unsafe { &mut *cursor };
    cursor.current_layout = None;
    cursor.current_slot = ptr::null_mut();
    // SAFETY: the caller supplies writable pointer storage.
    unsafe { slot.write(ptr::null_mut()) };
    while !cursor.pending.is_empty() {
        if cursor.remaining == 0 {
            cursor.remaining = STEP_ELEMENTS;
            // SAFETY: the invocation retains this descriptor through polling.
            let waker = unsafe { &*crate::coro_state::hew_coro_state_waker(state) };
            // SAFETY: the retained invocation owns the callback and its context.
            unsafe { (waker.wake)(waker.context) };
            return 0;
        }
        cursor.remaining -= 1;
        let Some(item) = cursor.pending.pop() else {
            break;
        };
        if let ReleaseItem::Value {
            slot: value,
            layout,
        } = item
        {
            cursor.current_layout = Some(layout);
            cursor.current_slot = value;
            cursor.left_at = cursor.pending.len()
                - cursor
                    .pending
                    .iter()
                    .rev()
                    .take_while(|item| item.is_spent_storage())
                    .count();
            // SAFETY: this output slot remains writable through polling.
            unsafe { slot.write(value) };
            return 1;
        }
        if let ReleaseItem::Stream { stream } = item {
            // SAFETY: this unique cursor pins the provider and its invocation.
            if !unsafe { crate::stream::prepare_stream_release(stream, state) } {
                cursor.pending.push(ReleaseItem::Stream { stream });
                return 0;
            }
            // SAFETY: the release driver exclusively owns these cursor items and retains their descriptor and source storage.
            unsafe { crate::stream::expand_stream_release(stream, &mut cursor.pending) };
            continue;
        }
        if let ReleaseItem::RcSurvivors(mut wave) = item {
            // SAFETY: this cursor retains the wave and invocation through transfer quiescence.
            if !unsafe { wave.prepare(state) } {
                cursor.pending.push(ReleaseItem::RcSurvivors(wave));
                return 0;
            }
            // SAFETY: membership exclusion has completed before this structural step.
            if let Some(summary) = unsafe { wave.step(&mut cursor.pending) } {
                cursor.rc_sweep = Some(summary);
            }
            continue;
        }
        // SAFETY: expansion consumes only one cursor-owned structural step.
        if let Some(summary) = unsafe { expand(item, &mut cursor.pending) } {
            cursor.rc_sweep = Some(summary);
        }
    }
    2
}

/// Borrow the exact descriptor of the current yielded slot.
/// # Safety
/// `cursor` is live; the descriptor is borrowed until `hew_release_next`.
#[no_mangle]
pub unsafe extern "C" fn hew_release_layout(
    cursor: *const HewReleaseCursor,
) -> *const HewValueLayout {
    // SAFETY: the caller retains the cursor while using its current descriptor.
    unsafe { &*cursor }
        .current_layout
        .as_ref()
        .map_or(ptr::null(), ptr::from_ref)
}

/// Release a fully drained traversal. This never abandons pending owners.
/// # Safety
/// The cursor is uniquely owned and its most recent `next` returned null.
#[no_mangle]
pub unsafe extern "C" fn hew_release_finish(cursor: *mut HewReleaseCursor) {
    if cursor.is_null() {
        return;
    }
    // SAFETY: the caller relinquishes the unique cursor allocation.
    let cursor = unsafe { Box::from_raw(cursor) };
    if !cursor.pending.is_empty() || cursor.current_layout.is_some() {
        std::process::abort();
    }
}

/// Consume a traversal whose selected value recipes cannot suspend.
/// # Panics
/// Panics if the caller transfers a cursor with an outstanding yielded slot.
/// # Safety
/// The caller transfers the fresh cursor and retains any outer release fault
/// sink. Every descriptor must have no consuming continuation.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_release_sync(cursor: *mut HewReleaseCursor) {
    if cursor.is_null() {
        return;
    }
    // SAFETY: the caller transfers exclusive ownership of all pending items.
    let cursor = unsafe { Box::from_raw(cursor) };
    assert!(cursor.current_layout.is_none());
    // SAFETY: the caller transfers every pending owner in consuming order.
    let HewReleaseCursor {
        value_owner,
        pending,
        ..
    } = *cursor;
    let owner = value_owner.unwrap_or_else(crate::owned_value_budget::current_owner);
    // SAFETY: the release driver exclusively owns these cursor items and retains their descriptor and source storage.
    crate::owned_value_budget::with_value_owner(&owner, || unsafe {
        release_sync_items(pending.into_iter().rev());
    });
}

/// Consume detached obligations in order, retaining faults until all finish.
/// # Safety
/// Every item is uniquely owned and has no consuming continuation.
pub(crate) unsafe fn release_sync_items(items: impl IntoIterator<Item = ReleaseItem>) {
    arm_release_sink();
    for item in items {
        // SAFETY: each detached item and its storage remain owned by this walk.
        unsafe { release_now(item) };
    }
    if let Some((code, fault)) = disarm_release_sink() {
        // SAFETY: all owners are consumed before transferring the retained fault.
        unsafe { crate::fault::hew_fault_trap(code, fault) };
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_cabi::value::HewTypeOwnershipKind;

    #[test]
    fn queued_variant_glue_retains_its_defining_image() {
        use hew_cabi::code::{HewCodeLease, HewCodeLeaseSlot};
        use std::sync::atomic::{AtomicUsize, Ordering};

        struct Counts {
            roots: AtomicUsize,
            dropped: AtomicUsize,
        }
        struct Node {
            next: *mut Node,
            code: *const HewCodeLeaseSlot,
            counts: *const Counts,
        }
        unsafe extern "C" fn retain(context: *const c_void) {
            // SAFETY: the test retains the lease counters through the walk.
            unsafe { &*context.cast::<Counts>() }
                .roots
                .fetch_add(1, Ordering::SeqCst);
        }
        unsafe extern "C" fn release(context: *const c_void) {
            // SAFETY: the test retains the lease counters through the walk.
            unsafe { &*context.cast::<Counts>() }
                .roots
                .fetch_sub(1, Ordering::SeqCst);
        }
        unsafe extern "C" fn drop_node(node: *mut c_void) {
            // SAFETY: each callback receives exactly one transferred node.
            let node = unsafe { Box::from_raw(node.cast::<Node>()) };
            // SAFETY: the test retains the counters until every callback ends.
            let counts = unsafe { &*node.counts };
            assert!(
                counts.roots.load(Ordering::SeqCst) >= 2,
                "queued glue must retain code"
            );
            counts.dropped.fetch_add(1, Ordering::SeqCst);
            if !node.next.is_null() {
                // SAFETY: this node transfers its child with the same live lease.
                unsafe { hew_variant_free_walk(node.next.cast(), drop_node, node.code) };
            }
        }

        let counts = Counts {
            roots: AtomicUsize::new(1),
            dropped: AtomicUsize::new(0),
        };
        let lease = HewCodeLease {
            context: (&raw const counts).cast(),
            retain,
            release,
            try_retain: None,
        };
        let code = HewCodeLeaseSlot {
            lease: &raw const lease,
        };
        let mut head = ptr::null_mut();
        for _ in 0..64 {
            head = Box::into_raw(Box::new(Node {
                next: head,
                code: &raw const code,
                counts: &raw const counts,
            }));
        }
        // SAFETY: the walk consumes the chain while its caller retains the image.
        unsafe { hew_variant_free_walk(head.cast(), drop_node, &raw const code) };
        assert_eq!(counts.dropped.load(Ordering::SeqCst), 64);
        assert_eq!(
            counts.roots.load(Ordering::SeqCst),
            1,
            "only the caller's image root remains"
        );
    }

    unsafe extern "C" fn selected_release(
        _slot: *mut c_void,
        _fault: *mut *mut c_void,
        _state: *mut c_void,
    ) -> *mut c_void {
        unreachable!("the cursor must leave authored callbacks to its caller")
    }

    const LAYOUT: HewValueLayout = HewValueLayout {
        code_owner: core::ptr::null(),
        managed: core::ptr::null(),
        size: size_of::<i64>(),
        align: align_of::<i64>(),
        ownership_kind: HewTypeOwnershipKind::LayoutManaged,
        clone_fn: None,
        drop_fn: None,

        release_start: Some(selected_release),
    };

    #[test]
    fn joined_cursors_keep_source_order_and_pin_storage_across_yields() {
        unsafe fn record_storage(owner: *mut c_void) {
            // SAFETY: the test retains each borrowed record until completion.
            let (events, id) = unsafe { &*owner.cast::<(&RefCell<Vec<i32>>, i32)>() };
            events.borrow_mut().push(*id);
        }
        let events = RefCell::new(Vec::<i32>::new());
        let mut first_storage = (&events, 1);
        let mut second_storage = (&events, 2);
        let mut first = 11_i64;
        let mut second = 22_i64;
        let cursor = |slot: *mut i64, owner: *mut c_void| {
            HewReleaseCursor::new(vec![
                ReleaseItem::Storage {
                    owner,
                    free: record_storage,
                },
                ReleaseItem::Value {
                    slot: slot.cast(),
                    layout: LAYOUT,
                },
            ])
        };
        // SAFETY: each fresh cursor transfers distinct borrowed storage, all
        // retained through the final step. Each yielded value finishes before
        // the next step, standing in for a suspending consuming callback.
        unsafe {
            let first_cursor = cursor(&raw mut first, (&raw mut first_storage).cast());
            let second_cursor = cursor(&raw mut second, (&raw mut second_storage).cast());
            let joined = HewReleaseCursor::join([
                ptr::null_mut(),
                first_cursor,
                HewReleaseCursor::new(Vec::new()),
                second_cursor,
                ptr::null_mut(),
            ]);
            assert_eq!(hew_release_next(joined), (&raw mut first).cast());
            assert!(events.borrow().is_empty());
            first = 0;
            assert_eq!(hew_release_next(joined), (&raw mut second).cast());
            assert_eq!(*events.borrow(), [1]);
            second = 0;
            assert!(hew_release_next(joined).is_null());
            assert_eq!(*events.borrow(), [1, 2]);
            hew_release_finish(joined);
        }
        assert_eq!((first, second), (0, 0));
    }

    /// A value whose release leaves two owners, then `next`.
    struct Parent<'a> {
        events: &'a RefCell<Vec<i32>>,
        id: i32,
        leaves: RefCell<Vec<*mut HewReleaseCursor>>,
    }

    unsafe extern "C" fn release_parent(
        slot: *mut c_void,
        _fault: *mut *mut c_void,
        state: *mut c_void,
    ) -> *mut c_void {
        // SAFETY: the test keeps each parent live until its driver completes.
        let parent = unsafe { &**slot.cast::<*const Parent<'_>>() };
        parent.events.borrow_mut().push(parent.id);
        for cursor in parent.leaves.take() {
            // SAFETY: the driver passes this release's live state, and each
            // fresh cursor is left once.
            assert_eq!(unsafe { hew_release_leave(state.cast(), cursor) }, 1);
        }
        // SAFETY: this release completes its own live state once.
        unsafe { crate::coro_state::hew_coro_state_finish(state.cast(), 0) };
        ptr::null_mut()
    }

    #[test]
    fn left_owners_keep_their_order_and_precede_the_next_sibling() {
        const PARENT: HewValueLayout = HewValueLayout {
            size: size_of::<*const c_void>(),
            align: align_of::<*const c_void>(),
            release_start: Some(release_parent),
            ..LAYOUT
        };
        unsafe fn free(owner: *mut c_void) {
            // SAFETY: the test keeps each parent live until its driver completes.
            let parent = unsafe { &*owner.cast::<Parent<'_>>() };
            parent.events.borrow_mut().push(-parent.id);
        }
        let events = RefCell::new(Vec::new());
        let parent = |id, leaves| Parent {
            events: &events,
            id,
            leaves: RefCell::new(leaves),
        };
        let items = |parent: &*const Parent<'_>| {
            vec![
                ReleaseItem::Storage {
                    owner: (*parent).cast_mut().cast(),
                    free,
                },
                ReleaseItem::Value {
                    slot: ptr::from_ref(parent).cast_mut().cast(),
                    layout: PARENT,
                },
            ]
        };
        let leaves: [_; 4] = [3, 4, 5, 6].map(|id| parent(id, Vec::new()));
        let slots = leaves.each_ref().map(ptr::from_ref);
        let [third, fourth, fifth, sixth] = slots.each_ref().map(items);
        let second = parent(2, vec![HewReleaseCursor::new(fourth), ptr::null_mut()]);
        let second_slot = ptr::from_ref(&second);
        let first = parent(
            1,
            vec![
                HewReleaseCursor::new(items(&second_slot)),
                HewReleaseCursor::new(fifth.into_iter().chain(third).collect()),
            ],
        );
        let first_slot = ptr::from_ref(&first);
        // The sibling is released last, so it starts at the bottom.
        let mut pending = sixth;
        pending.extend(items(&first_slot));
        // SAFETY: the driver owns the fresh cursor and every borrowed parent
        // outlives it; no release here waits.
        unsafe { crate::abandoned_release::release_abandoned(HewReleaseCursor::new(pending)) };
        assert_eq!(*events.borrow(), [1, 2, 4, -4, -2, 3, -3, 5, -5, -1, 6, -6]);
    }

    #[test]
    fn joined_cleanup_preserves_retained_account_outside_invocation() {
        use crate::owned_value_budget::{ManagedStorage, ValueOwner};
        unsafe fn free(pointer: *mut c_void) {
            // SAFETY: each cursor transfers its own sized-block allocation.
            unsafe { crate::mem::buf_free(pointer) };
        }
        // SAFETY: both allocations are consumed once by the joined cursor.
        unsafe {
            let owner = ValueOwner::new(Some(17));
            let first = crate::mem::buf_alloc(8);
            let second = crate::mem::buf_alloc(9);
            owner
                .acquire(&[
                    ManagedStorage {
                        identity: first as usize,
                        bytes: 8,
                    },
                    ManagedStorage {
                        identity: second as usize,
                        bytes: 9,
                    },
                ])
                .unwrap()
                .commit();
            let first = HewReleaseCursor::new(vec![ReleaseItem::ManagedBacking {
                pointer: first,
                bytes: 8,
                free,
            }]);
            (*first).set_value_owner(Some(owner.clone()));
            let second = HewReleaseCursor::new(vec![ReleaseItem::ManagedBacking {
                pointer: second,
                bytes: 9,
                free,
            }]);
            (*second).set_value_owner(Some(owner.clone()));
            let joined = HewReleaseCursor::join([first, second]);
            let joined = HewReleaseCursor::join([ptr::null_mut(), joined]);
            assert!(crate::owned_value_budget::current_owner().is_none());
            hew_release_sync(joined);
            assert_eq!(owner.live_bytes(), 0);
        }
    }

    #[test]
    fn cleanup_transfer_retains_flat_payload_and_refunds_destination() {
        use crate::owned_value_budget::{transfer::ValueTransfer, ValueOwner};
        use hew_cabi::managed::{HewManagedStorageVisitor, HewManagedValueDescriptor};
        unsafe extern "C" fn visit_driver(
            slot: *const c_void,
            visitor: *const HewManagedStorageVisitor,
        ) -> i32 {
            // SAFETY: this test lends its pinned, exclusively owned driver handle.
            unsafe { hew_managed_visit_release_driver(slot.cast::<*mut c_void>().read(), visitor) }
        }
        unsafe extern "C-unwind" fn drop_string(slot: *mut c_void) {
            // SAFETY: this exact slot transfers one charged string handle.
            unsafe {
                crate::string::hew_string_drop_managed(
                    slot.cast::<*mut hew_cabi::string::HewString>().read(),
                );
            };
        }
        unsafe fn free(pointer: *mut c_void) {
            // SAFETY: the cursor owns this exact sized-block allocation.
            unsafe { crate::mem::buf_free(pointer) };
        }
        static STRING_MANAGED: HewManagedValueDescriptor = HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: Some(crate::owned_value_budget::visit::hew_managed_visit_string),
        };
        static STRING: HewValueLayout = HewValueLayout {
            size: size_of::<*mut c_void>(),
            align: align_of::<*mut c_void>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            clone_fn: None,
            drop_fn: Some(drop_string),
            release_start: None,
            code_owner: ptr::null(),
            managed: &raw const STRING_MANAGED,
        };
        static DRIVER_MANAGED: HewManagedValueDescriptor = HewManagedValueDescriptor {
            slot_bytes: 0,
            visit: Some(visit_driver),
        };
        static DRIVER: HewValueLayout = HewValueLayout {
            size: size_of::<*mut c_void>(),
            align: align_of::<*mut c_void>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: ptr::null(),
            managed: &raw const DRIVER_MANAGED,
        };
        // SAFETY: each value/backing has one semantic release and stays pinned
        // while the refused and successful transfer inspect the same worklist.
        unsafe {
            let text = hew_cabi::string::string_from_str("test");
            let payload =
                crate::mem::buf_alloc(STRING.size).cast::<*mut hew_cabi::string::HewString>();
            payload.write(text);
            let source = ValueOwner::new(Some(12));
            let cursor = HewReleaseCursor::new(vec![
                ReleaseItem::ManagedBacking {
                    pointer: payload.cast(),
                    bytes: 8,
                    free,
                },
                ReleaseItem::Value {
                    slot: payload.cast(),
                    layout: STRING,
                },
            ]);
            let mut driver = ReleaseDriver::with_value_owner(cursor, Some(source.clone()));
            let handle = ptr::from_mut(driver.as_mut()).cast::<c_void>();
            source
                .acquire_value(&DRIVER, (&raw const handle).cast())
                .unwrap()
                .commit();
            assert_eq!(source.live_bytes(), 12);
            let small = ValueOwner::new(Some(11));
            assert!(ValueTransfer::prepare(
                Some(source.clone()),
                Some(small.clone()),
                &raw const DRIVER,
                (&raw const handle).cast()
            )
            .is_err());
            assert_eq!(source.live_bytes(), 12);
            assert_eq!(small.live_bytes(), 0);
            let destination = ValueOwner::new(Some(12));
            ValueTransfer::prepare(
                Some(source.clone()),
                Some(destination.clone()),
                &raw const DRIVER,
                (&raw const handle).cast(),
            )
            .unwrap()
            .commit()
            .unwrap();
            assert_eq!(source.live_bytes(), 0);
            assert_eq!(destination.live_bytes(), 12);
            let (_ready, waker) = crate::wake::blocking::Readiness::new();
            let state = crate::coro_state::hew_coro_state_new(waker.descriptor(), ptr::null_mut());
            assert!(driver.poll(state));
            assert!(driver.take_fault().is_null());
            crate::coro_state::hew_coro_state_free(state);
            assert_eq!(destination.live_bytes(), 0);
        }
    }

    #[test]
    fn consuming_cursor_retains_slots_between_forward_release_steps() {
        // SAFETY: the test transfers each initialized owner once and completes
        // every yielded semantic release before advancing the storage cursor.
        unsafe {
            let mut vector = crate::vec::hew_vec_new_with_elem_layout(&LAYOUT);
            for value in [11_i64, 22, 33] {
                crate::vec::hew_vec_push_owned_move(&raw mut vector, (&raw const value).cast());
            }
            let cursor = hew_vec_release_begin(vector);
            for expected in [11, 22, 33] {
                let slot = hew_release_next(cursor).cast::<i64>();
                assert!(!slot.is_null());
                assert_eq!(slot.read(), expected);
                let layout = &*hew_release_layout(cursor);
                assert_eq!(layout.size, size_of::<i64>());
                assert!(layout.release_start.is_some());
                assert!(layout.drop_fn.is_none());
                // Pending cleanup retains this exact slot; only its caller
                // consumes it, and the next sibling is still initialized.
                slot.write(0);
            }
            assert!(hew_release_next(cursor).is_null());
            hew_release_finish(cursor);
        }
    }

    #[test]
    fn consuming_rc_cursor_pins_payload_after_last_external_weak_drops() {
        // SAFETY: the cursor transfers the last strong owner, while a distinct
        // weak owner is released during the simulated suspended destructor.
        unsafe {
            let value = 42_i64;
            let rc = crate::rc::hew_rc_new(
                (&raw const value).cast(),
                &LAYOUT,
                c"test".as_ptr(),
                ptr::null(),
            );
            let weak = crate::rc::hew_rc_downgrade(rc);
            let cursor = crate::rc::hew_rc_release_begin(rc, &LAYOUT);
            let slot = hew_release_next(cursor).cast::<i64>();
            crate::rc::hew_weak_drop_rc(weak);
            assert_eq!(slot.read(), 42);
            slot.write(0);
            assert!(hew_release_next(cursor).is_null());
            hew_release_finish(cursor);
        }
    }
}
