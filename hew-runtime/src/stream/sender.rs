//! Cloned endpoints serialize one sender, its encoder and accepted remainder.

use super::HewSink;
use crate::callable::HewCallableValue;
use crate::util::MutexExt;
use crate::vec::HewValueLayout;
use crate::wake::{ReadinessRegistrations, WakeTarget};
use hew_cabi::sink::SinkOwners;
use std::collections::BTreeMap;
use std::ffi::c_void;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, Weak};

// Content encoding uses the Bytes envelope mode while retaining the canonical
// Bytes ownership and accounting descriptor used by runtime collections.
pub(super) static BYTES: HewValueLayout = HewValueLayout {
    ownership_kind: crate::vec::HewTypeOwnershipKind::Bytes,
    release_flags: 0,
    ..crate::layout_intrinsics::hew_layout_val_bytes
};

/// One write can use the encoder and backing at a time. Keep a writer in
/// line until it claims the gate or withdraws, even after notifying it.
/// The ticket lets cancellation unlink a writer without scanning its peers.
#[derive(Default)]
struct WriteGate {
    busy: bool,
    writers: BTreeMap<u64, Writer>,
    turn: Option<WriteTurn>,
}

struct Writer {
    target: Weak<dyn WakeTarget>,
    thread: std::thread::ThreadId,
}

/// A queued head keeps the same allowance until it runs or cancels.
struct WriteTurn {
    notified: u64,
    remaining: usize,
}

impl WriteGate {
    fn claim(&mut self) -> bool {
        !std::mem::replace(&mut self.busy, true)
    }

    fn head(&self) -> Option<u64> {
        self.writers.first_key_value().map(|(&key, _)| key)
    }

    // Return whether cancellation should pass the notification on.
    fn remove(&mut self, key: u64) -> bool {
        let first = self.head() == Some(key);
        self.writers.remove(&key);
        if first {
            self.turn = None;
            return true;
        }
        self.turn.as_ref().is_some_and(|turn| turn.notified == key)
    }

    fn poll<T: WakeTarget + 'static>(&mut self, ticket: &mut Option<u64>, waker: &Arc<T>) -> bool {
        // A running writer can use an idle gate while the notified task
        // waits for a worker. After one wave, only the head can enter.
        let reserved = self.turn.as_ref().is_some_and(|turn| turn.remaining == 0);
        if (!reserved || self.head() == *ticket) && self.claim() {
            if let Some(key) = ticket.take() {
                self.remove(key);
            }
            if let Some(turn) = &mut self.turn {
                turn.remaining -= 1;
            }
            return true;
        }
        if ticket.is_none() {
            let key = self.writers.last_key_value().map_or(0, |(&last, _)| {
                last.checked_add(1).expect("shared sender ticket exhausted")
            });
            let target: Weak<T> = Arc::downgrade(waker);
            self.writers.insert(
                key,
                Writer {
                    target,
                    thread: std::thread::current().id(),
                },
            );
            *ticket = Some(key);
        }
        false
    }

    fn next(&mut self, endpoints: &AtomicUsize) -> Option<Arc<dyn WakeTarget>> {
        use std::ops::Bound::{Excluded, Unbounded};
        let first = self.writers.first_key_value()?;
        let start = self
            .turn
            .as_ref()
            .map_or(Unbounded, |turn| Excluded(turn.notified));
        let turn = self.turn.get_or_insert_with(|| WriteTurn {
            notified: *first.0,
            remaining: endpoints.load(Ordering::Relaxed).saturating_sub(1),
        });
        // A parked stack can resume only on its own thread. Prefer
        // nearby writers from this thread while the head can be passed.
        // Bound the search even when no such writer exists.
        let (&key, writer) = if turn.remaining == 0 {
            first
        } else {
            let mut queue = self.writers.range((start, Unbounded));
            let next = queue.next().unwrap_or(first);
            let here = std::thread::current().id();
            std::iter::once(next)
                .chain(queue)
                .take(8)
                .find(|(_, writer)| writer.thread == here)
                .unwrap_or(next)
        };
        turn.notified = key;
        writer.target.upgrade()
    }
}

pub(crate) struct SharedSender {
    pub(super) sink: *mut HewSink,
    pub(super) channel: Option<Arc<crate::channel_core::ChannelCore>>,
    sink_layout: HewValueLayout,
    pub(super) encoder: Option<HewCallableValue>,
    encoder_layout: Option<HewValueLayout>,
    gate: Mutex<WriteGate>,
    // Blocking flush/close and asynchronous finish observe idleness independently.
    waiters: ReadinessRegistrations,
    endpoints: AtomicUsize,
    /// Endpoints not yet released, closed ones included. The last one releases
    /// the sink and the encoder.
    holders: Mutex<usize>,
    _code: [crate::code_owner::CodeRoot; 2],
}

// SAFETY: admission proves Send for the encoder; the gate serializes every access.
unsafe impl Send for SharedSender {}
// SAFETY: endpoint counts are atomic; sink and encoder require the exclusive gate.
unsafe impl Sync for SharedSender {}

impl SharedSender {
    fn slot_bytes(&self) -> Result<u64, i32> {
        let Some(encoder) = &self.encoder_layout else {
            return Ok(0);
        };
        // SAFETY: the shared owner retains both exact descriptors and their defining code.
        unsafe {
            crate::owned_value_budget::visit::slot_bytes(&self.sink_layout)?
                .checked_add(crate::owned_value_budget::visit::slot_bytes(encoder)?)
                .ok_or(hew_cabi::managed::HEAP_EXCEEDED)
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn underlying(&self) -> *mut HewSink {
        self.sink
    }
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn idle(&self) -> bool {
        !self.gate.lock_or_recover().busy
    }
    pub(crate) fn observe<T: WakeTarget + 'static>(&self, waker: &Arc<T>) {
        self.waiters.register(waker);
    }
    pub(super) fn claim(&self) -> bool {
        self.gate.lock_or_recover().claim()
    }

    pub(super) fn release(&self) {
        let next = {
            let mut gate = self.gate.lock_or_recover();
            gate.busy = false;
            gate.next(&self.endpoints)
        };
        if let Some(writer) = next {
            writer.wake();
        }
        self.waiters.notify();
    }

    fn withdraw(&self, key: u64) {
        let next = {
            let mut gate = self.gate.lock_or_recover();
            if !gate.remove(key) || gate.busy {
                return;
            }
            gate.next(&self.endpoints)
        };
        // A writer can be cancelled after notification but before its poll.
        if let Some(writer) = next {
            writer.wake();
        }
    }

    fn wait_claim(&self) {
        let (ready, waker) = crate::wake::blocking::Readiness::new();
        let waker = Arc::new(waker);
        self.observe(&waker);
        while !self.claim() {
            ready.wait();
        }
    }
}

/// A sink retains its encoder's owned values; the receiving stream alone owns queued items.
/// # Safety
/// The slot contains a retained endpoint, and authored mutation/teardown is excluded.
#[no_mangle]
pub unsafe extern "C" fn hew_managed_visit_sink(
    slot: *const c_void,
    visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
) -> i32 {
    cabi_guard!(slot.is_null(), 0);
    cabi_guard!(visitor.is_null(), hew_cabi::managed::UNDESCRIBED);
    // SAFETY: the walk retains this slot.
    if unsafe { crate::owned_value_budget::postpone(hew_managed_visit_sink, slot, visitor) } {
        return 0;
    }
    // SAFETY: the endpoint pins the shared adapter until its semantic release expands it.
    unsafe {
        let sink = slot.cast::<*const HewSink>().read();
        let Some(sink) = sink.as_ref() else {
            return 0;
        };
        let Some(owner) = sink.runtime_adapter().cast::<SharedSender>().as_ref() else {
            return 0;
        };
        visit_shared(owner, visitor)
    }
}

unsafe fn visit_shared(
    owner: &SharedSender,
    visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
) -> i32 {
    use hew_cabi::managed::{visit_value, DESCEND, SKIP_DESCENDANTS};
    // A lazily installed plain sender contains only protocol handles, with no typed payload.
    let Some(encoder_layout) = &owner.encoder_layout else {
        return 0;
    };
    let bytes = match owner.slot_bytes() {
        Ok(bytes) => bytes,
        Err(status) => return status,
    };
    // SAFETY: immutable owned fields stay at stable Arc addresses through the entire walk.
    unsafe {
        match crate::owned_value_budget::visit::storage(
            visitor,
            std::ptr::from_ref(owner).cast(),
            bytes,
        ) {
            DESCEND => {}
            SKIP_DESCENDANTS => return 0,
            failure => return failure,
        }
        let status = visit_value(
            &owner.sink_layout,
            std::ptr::from_ref(&owner.sink).cast(),
            visitor,
        );
        if status != 0 {
            return status;
        }
        visit_value(
            encoder_layout,
            std::ptr::from_ref(owner.encoder.as_ref().expect("encoder descriptor")).cast(),
            visitor,
        )
    }
}

unsafe extern "C" fn visit_shared_slot(
    slot: *const c_void,
    visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
) -> i32 {
    // SAFETY: this private descriptor receives one retained shared-owner pointer.
    unsafe { visit_shared(&*slot.cast::<*const SharedSender>().read(), visitor) }
}

static SHARED_OWNER: HewValueLayout = HewValueLayout {
    size: size_of::<*const SharedSender>(),
    align: align_of::<*const SharedSender>(),
    ownership_kind: crate::vec::HewTypeOwnershipKind::Plain,
    release_flags: 0,
    clone_fn: None,
    drop_fn: None,
    release_start: None,
    code_owner: std::ptr::null(),
    managed: &hew_cabi::managed::HewManagedValueDescriptor {
        slot_bytes: 0,
        visit: Some(visit_shared_slot),
    },
};

#[expect(
    clippy::struct_excessive_bools,
    reason = "admission policy, gate, callback output and cancellation track independent ownership facts"
)]
pub(super) struct SharedWrite {
    owner: Arc<SharedSender>,
    child: *mut super::native::HewNativeStream,
    claimed: bool,
    ticket: Option<u64>,
    budget: super::native::WriteBudget,
    direct: hew_cabi::sink::DirectWriteAttempt,
    input: Option<(*mut c_void, std::alloc::Layout, bool)>,
    value_owner: Option<crate::owned_value_budget::ValueOwner>,
    input_slot_bytes: u64,
    fault: *mut crate::fault::HewFault,
    source: *mut HewSink,
    parent: *const crate::coro_state::HewCoroState,
    park: bool,
    invocation: crate::callable::BorrowedInvocation,
    argument: *mut c_void,
    encoded: std::mem::MaybeUninit<crate::bytes::BytesTriple>,
    encoded_live: bool,
    cancelled: bool,
}

impl SharedWrite {
    /// The enclosing invocation freezes this operation before visiting its owning inputs.
    pub(super) unsafe fn visit_managed(
        &mut self,
        layout: &HewValueLayout,
        visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
    ) -> i32 {
        use hew_cabi::managed::{visit_value, HewManagedWalkKind, DESCEND, SKIP_DESCENDANTS};
        // SAFETY: the operation and every initialized slot remain pinned and frozen.
        unsafe {
            // Stop any unpublished child admission before its borrowed input is frozen elsewhere.
            let status = super::native::hew_managed_visit_stream_operation(
                std::ptr::from_ref(&self.child).cast(),
                visitor,
            );
            if status != 0 {
                return status;
            }
            if let Some((slot, _, owned)) = self.input {
                match crate::owned_value_budget::visit::storage(
                    visitor,
                    slot,
                    self.input_slot_bytes,
                ) {
                    DESCEND if owned => {
                        let status = visit_value(layout, slot, visitor);
                        if status != 0 {
                            return status;
                        }
                    }
                    DESCEND | SKIP_DESCENDANTS => {}
                    failure => return failure,
                }
            }
            if self.encoded_live {
                let status = visit_value(&BYTES, self.encoded.as_ptr().cast(), visitor);
                if status != 0 {
                    return status;
                }
            }
            let status = self.invocation.visit_managed(visitor);
            if status != 0 {
                return status;
            }
            if (*visitor).kind == HewManagedWalkKind::CommitTransfer {
                self.value_owner = crate::owned_value_budget::transfer::destination_owner(visitor);
            }
            0
        }
    }

    pub(super) unsafe fn new(
        owner: Arc<SharedSender>,
        source: *mut HewSink,
        parent: *const crate::coro_state::HewCoroState,
        park: bool,
        data: *const c_void,
        layout: &HewValueLayout,
    ) -> Result<Self, i32> {
        // SAFETY: the caller retains the optional parent invocation.
        let value_owner =
            unsafe { crate::owned_value_budget::materialize::invocation_owner(parent) };
        // Unbounded foreign descriptors may lack metadata; a bounded caller must describe its input.
        // SAFETY: the checked layout describes the source value retained by this write.
        let input_slot_bytes = unsafe { crate::owned_value_budget::visit::slot_bytes(layout) }
            .or_else(|failure| {
                if value_owner.is_none() {
                    Ok(0)
                } else {
                    Err(failure)
                }
            })?;
        let reservation = value_owner
            .as_ref()
            .map(|owner| owner.reserve_new(input_slot_bytes))
            .transpose()
            .map_err(|_| hew_cabi::managed::HEAP_EXCEEDED)?;
        let allocation = std::alloc::Layout::from_size_align(layout.size.max(1), layout.align)
            .unwrap_or_else(|_| std::process::abort());
        // SAFETY: this operation takes the initialized source into aligned storage.
        let slot = unsafe { std::alloc::alloc(allocation) }.cast::<c_void>();
        if slot.is_null() {
            std::alloc::handle_alloc_error(allocation);
        }
        // SAFETY: the caller transfers one complete value without cloning its children.
        unsafe {
            std::ptr::copy_nonoverlapping(data.cast::<u8>(), slot.cast(), layout.size);
        }
        if let Some(reservation) = reservation {
            reservation.commit(&[crate::owned_value_budget::ManagedStorage {
                identity: slot as usize,
                bytes: input_slot_bytes,
            }]);
        }
        let direct = if park && owner.encoder.is_none() && owner.channel.is_none() {
            // SAFETY: `owner` retains its underlying sink across construction.
            unsafe { (*owner.sink).take_direct_write() }
        } else {
            hew_cabi::sink::DirectWriteAttempt::default()
        };
        Ok(Self {
            value_owner,
            input_slot_bytes,
            child: std::ptr::null_mut(),
            claimed: false,
            ticket: None,
            budget: super::native::WriteBudget::capture(
                park && owner.channel.as_ref().is_none_or(|core| core.is_delivery()),
            ),
            direct,
            owner,
            input: Some((slot, allocation, true)),
            fault: std::ptr::null_mut(),
            source,
            parent,
            park,
            invocation: crate::callable::BorrowedInvocation::new(),
            argument: slot,
            encoded: std::mem::MaybeUninit::uninit(),
            encoded_live: false,
            cancelled: false,
        })
    }

    pub(super) unsafe fn poll<T: WakeTarget + 'static>(
        &mut self,
        layout: &HewValueLayout,
        waker: &Arc<T>,
    ) -> i32 {
        if !self.fault.is_null() {
            return 3;
        }
        if !self.claimed {
            if self.direct.error.is_none() && self.budget.expired() {
                self.withdraw();
                return 4;
            }
            // SAFETY: the source loan pins the installed owner through admission.
            let admission = unsafe {
                (*self.source).with_shared(
                    |_| std::process::abort(),
                    |_, closed| {
                        if closed {
                            2
                        } else if self.park {
                            let mut gate = self.owner.gate.lock_or_recover();
                            i32::from(gate.poll(&mut self.ticket, waker))
                        } else {
                            i32::from(self.owner.claim())
                        }
                    },
                )
            };
            if admission != 1 {
                if admission == 2 {
                    return 2;
                }
                if !self.park || self.budget.expired_or_arm(waker.owned_waker()) {
                    self.withdraw();
                    return 4;
                }
                return 0;
            }
            // The child owns any subsequent I/O wait.
            self.budget = super::native::WriteBudget::default();
            self.claimed = true;
        }
        if self.child.is_null() {
            let (data, item_layout) = if let Some(encoder) = &self.owner.encoder {
                // SAFETY: boxed state pins the argument array, input, output and gated environment.
                match unsafe {
                    self.invocation.poll(
                        self.parent,
                        encoder,
                        &raw const self.argument,
                        self.encoded.as_mut_ptr().cast(),
                    )
                } {
                    crate::coro_state::CoroStatus::Pending => return 0,
                    crate::coro_state::CoroStatus::Yielded => std::process::abort(),
                    crate::coro_state::CoroStatus::Complete => self.encoded_live = true,
                    crate::coro_state::CoroStatus::Fault
                    | crate::coro_state::CoroStatus::Cancelled => {
                        self.fault = self.invocation.take_fault();
                        return 3;
                    }
                }
                (self.encoded.as_mut_ptr().cast(), &BYTES)
            } else {
                (self.argument, layout)
            };
            // SAFETY: the admission gate exclusively lends the backing; the child takes its input.
            let child = unsafe {
                super::native::start_underlying(
                    self.owner.sink,
                    waker.owned_waker().descriptor(),
                    data,
                    item_layout,
                    self.parent,
                    self.park,
                    Some(std::mem::take(&mut self.direct)),
                )
            };
            self.child = match child {
                Ok(child) => child,
                Err(status) => {
                    self.fault = crate::fault::hew_fault_new(
                        if status == hew_cabi::managed::HEAP_EXCEEDED {
                            crate::internal::types::HEW_TRAP_HEAP_EXCEEDED
                        } else {
                            crate::internal::types::HEW_TRAP_USER_PANIC
                        },
                    );
                    return 3;
                }
            };
            // SAFETY: this sender retains its unique child operation until cleanup.
            if !unsafe { super::native::borrows_write_input(self.child) } {
                self.child_consumed_input();
            }
        }
        // SAFETY: this owner drives its unique underlying operation.
        let status = unsafe { super::native::poll_write(self.child) };
        // SAFETY: this sender retains its unique child operation until cleanup.
        if status == 1 && unsafe { super::native::borrows_write_input(self.child) } {
            self.child_consumed_input();
        }
        if status == 0 && !self.park {
            4
        } else {
            status
        }
    }

    fn withdraw(&mut self) {
        if let Some(key) = self.ticket.take() {
            self.owner.withdraw(key);
        }
    }

    fn child_consumed_input(&mut self) {
        if self.owner.encoder.is_none() {
            if let Some((slot, allocation, _)) = self.input.take() {
                // SAFETY: successful admission consumed the source representation without retaining a borrow.
                unsafe { std::alloc::dealloc(slot.cast(), allocation) };
                if let Some(owner) = &self.value_owner {
                    owner.release_backing(slot, self.input_slot_bytes);
                }
                self.argument = std::ptr::null_mut();
            }
        }
        self.encoded_live = false;
    }

    pub(super) unsafe fn take_fault(&mut self) -> *mut crate::fault::HewFault {
        if !self.fault.is_null() {
            return std::mem::replace(&mut self.fault, std::ptr::null_mut());
        }
        // SAFETY: the child reported failure and remains retained through its fault transfer.
        unsafe { super::native::hew_stream_operation_fault_native(self.child) }
    }

    pub(super) unsafe fn committed(&self) -> i64 {
        if self.child.is_null() {
            return i64::try_from(self.direct.prefix).unwrap_or(i64::MAX);
        }
        // SAFETY: the retained child reported the timeout whose byte count is requested.
        unsafe { super::native::hew_stream_write_committed_native(self.child) }
    }

    pub(super) unsafe fn cancel(&mut self) {
        self.cancelled = true;
        self.invocation.cancel();
        if !self.child.is_null() {
            // SAFETY: this write owns its pending child operation.
            unsafe { super::native::hew_stream_cancel_native(self.child) };
        }
    }

    pub(super) unsafe fn cleanup(&mut self, waker: *const crate::wake::HewWaker) -> i32 {
        if self.cancelled && self.claimed && self.child.is_null() {
            if let Some(encoder) = &self.owner.encoder {
                // SAFETY: all invocation slots and the gated environment remain pinned until terminal cleanup.
                match unsafe {
                    self.invocation.poll(
                        self.parent,
                        encoder,
                        &raw const self.argument,
                        self.encoded.as_mut_ptr().cast(),
                    )
                } {
                    crate::coro_state::CoroStatus::Pending => return 0,
                    crate::coro_state::CoroStatus::Yielded => std::process::abort(),
                    crate::coro_state::CoroStatus::Complete => self.encoded_live = true,
                    crate::coro_state::CoroStatus::Fault
                    | crate::coro_state::CoroStatus::Cancelled => {
                        let fault = self.invocation.take_fault();
                        // SAFETY: cancellation abandons this owned callback fault after its frame drained.
                        unsafe { crate::fault::hew_fault_drop(fault) };
                    }
                }
            }
        }
        // SAFETY: the child's source loan remains held by this sender gate.
        if !self.child.is_null()
            // SAFETY: the owned child remains live while its producer drains.
            && unsafe { super::native::hew_stream_cleanup_status_native(self.child, waker) } == 0
        {
            return 0;
        }
        self.withdraw();
        if self.claimed {
            self.owner.release();
            self.claimed = false;
        }
        1
    }

    pub(super) unsafe fn release_cursor(
        &mut self,
        layout: HewValueLayout,
    ) -> *mut crate::release_walker::HewReleaseCursor {
        use crate::release_walker::{HewReleaseCursor, ReleaseItem};
        let child = if self.child.is_null() {
            std::ptr::null_mut()
        } else {
            // SAFETY: cleanup established child quiescence before ownership transfers to its cursor.
            unsafe {
                super::native::hew_stream_operation_release_begin(std::mem::replace(
                    &mut self.child,
                    std::ptr::null_mut(),
                ))
            }
        };
        let own = self
            .input
            .take()
            .map_or(std::ptr::null_mut(), |(slot, allocation, owned)| {
                let mut pending = vec![ReleaseItem::Allocation {
                    pointer: slot,
                    size: allocation.size(),
                    align: allocation.align(),
                    managed_bytes: Some(self.input_slot_bytes),
                }];
                if owned {
                    pending.push(ReleaseItem::Value { slot, layout });
                }
                let cursor = HewReleaseCursor::new(pending);
                // SAFETY: this fresh cursor owns the retained input and its allocation.
                if let Some(cursor) = unsafe { cursor.as_mut() } {
                    cursor.set_value_owner(self.value_owner.clone());
                }
                cursor
            });
        let encoded = if std::mem::take(&mut self.encoded_live) {
            // SAFETY: a completed but abandoned callback result transfers once before boxed storage frees.
            unsafe { HewReleaseCursor::detached(self.encoded.as_ptr().cast(), BYTES) }
        } else {
            std::ptr::null_mut()
        };
        // SAFETY: these fresh cursors transfer child, input and abandoned result obligations.
        unsafe {
            let cursor = HewReleaseCursor::join(vec![child, own, encoded]);
            if let Some(cursor) = cursor.as_mut() {
                cursor.set_value_owner(self.value_owner.clone());
            }
            cursor
        }
    }
}

impl Drop for SharedWrite {
    fn drop(&mut self) {
        if self.claimed
            || self.ticket.is_some()
            || !self.child.is_null()
            || self.input.is_some()
            || self.encoded_live
        {
            std::process::abort();
        }
        // SAFETY: an unobserved fault remains uniquely owned by this completed write.
        unsafe { crate::fault::hew_fault_drop(self.fault) };
    }
}

type Endpoint = Option<Arc<SharedSender>>;

/// # Safety
/// A retained endpoint or pending finish pins this exact adapter allocation.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) unsafe fn retain_adapter(context: *const c_void) -> Arc<SharedSender> {
    let context = context.cast::<SharedSender>();
    // SAFETY: the backing retains one Arc while this reference is acquired.
    unsafe {
        Arc::increment_strong_count(context);
        Arc::from_raw(context)
    }
}

fn write(_endpoint: &mut Endpoint, _data: &[u8]) {
    crate::channel_common::abort_elem_witness(
        "shared sink",
        "writes require typed native admission",
    );
}

fn flush(endpoint: &mut Endpoint) {
    let Some(owner) = endpoint else {
        return;
    };
    owner.wait_claim();
    // SAFETY: the endpoint pins this underlying handle and owns its admission gate.
    unsafe { (*owner.sink).flush() };
    owner.release();
}

fn retire(endpoint: &mut Endpoint) -> bool {
    let Some(owner) = endpoint else {
        return false;
    };
    owner.endpoints.fetch_sub(1, Ordering::AcqRel) == 1
}

fn finish(endpoint: &mut Endpoint) {
    let Some(owner) = endpoint else {
        return;
    };
    owner.wait_claim();
    // SAFETY: the last open endpoint acquired the gate after all competing writes drained.
    unsafe { (*owner.sink).close() };
    owner.release();
}

fn owners(endpoint: &mut Endpoint) -> Option<SinkOwners> {
    unsafe fn free(owner: *mut c_void) {
        // SAFETY: the cursor consumed both exact value slots before their storage.
        unsafe { drop(Box::from_raw(owner.cast::<Arc<SharedSender>>())) };
    }
    let owner = endpoint.take()?;
    let root = Arc::as_ptr(&owner);
    {
        // Two endpoints can be released at once. The count decides which one
        // is last, because each still sees the other's `Arc`.
        let mut holders = owner.holders.lock_or_recover();
        *holders -= 1;
        if *holders > 0 {
            if let Some(account) = crate::owned_value_budget::current_owner() {
                // SAFETY: the lock keeps the last endpoint from releasing the fields.
                unsafe { account.release_value(&SHARED_OWNER, (&raw const root).cast()) }
                    .unwrap_or_else(|_| std::process::abort());
            }
            return None;
        }
    }
    let value = root.cast_mut();
    let managed_backing = owner.encoder_layout.as_ref().map(|_| {
        (
            root.cast(),
            owner.slot_bytes().unwrap_or_else(|_| std::process::abort()),
        )
    });
    let mut values = Vec::new();
    // SAFETY: the last endpoint has no operation in flight, and nothing else
    // reads these fields again. The storage below keeps them allocated.
    unsafe {
        if let (Some(encoder), Some(layout)) = (&mut (*value).encoder, (*value).encoder_layout) {
            values.push(((encoder as *mut HewCallableValue).cast(), layout));
        }
        values.push(((&raw mut (*value).sink).cast(), (*value).sink_layout));
    }
    Some(SinkOwners {
        values,
        storage: Box::into_raw(Box::new(owner)).cast(),
        free,
        managed_backing,
    })
}

fn endpoint(owner: Arc<SharedSender>, finished: bool) -> *mut HewSink {
    let context = Arc::as_ptr(&owner).cast();
    // SAFETY: the endpoint Arc pins this exact adapter identity until owners transfers it.
    unsafe {
        hew_cabi::sink::into_owned_sink_ptr(
            Some(owner),
            context,
            finished,
            write,
            flush,
            retire,
            finish,
            owners,
        )
    }
}

/// # Safety
/// The caller retains an open endpoint, which pins its underlying channel.
pub(super) unsafe fn fault_channel(
    owner: &SharedSender,
) -> Option<&crate::channel_core::ChannelCore> {
    owner.channel.as_deref()
}

pub(super) unsafe fn channel(sink: *mut HewSink) -> Option<Arc<crate::channel_core::ChannelCore>> {
    // SAFETY: the caller exclusively borrows this live source endpoint, or null.
    if unsafe { sink.as_ref() }.is_none_or(HewSink::is_closed) {
        return None;
    }
    // SAFETY: the source endpoint pins its shared backing through construction.
    if let Some(owner) = unsafe { shared(sink) } {
        owner.channel.clone()
    } else {
        // SAFETY: construction exclusively borrows the original endpoint.
        unsafe { super::clone_sink_channel_core(sink) }
    }
}

/// # Safety
/// Cleanup holds this endpoint exclusively after its own write has drained.
pub(super) unsafe fn abandon_pending(sink: *mut HewSink) {
    if sink.is_null() {
        return;
    }
    // SAFETY: this exclusive cleanup loan retains the live endpoint.
    if unsafe { (*sink).is_closed() } {
        return;
    }
    // SAFETY: the retained endpoint pins any shared sender.
    if let Some(owner) = unsafe { shared(sink) } {
        if owner.endpoints.load(Ordering::Acquire) != 1 {
            return;
        }
        if !owner.claim() {
            std::process::abort();
        }
        // SAFETY: the last open endpoint owns the underlying sink's sole active write loan.
        unsafe { abandon_pending(owner.sink) };
        owner.release();
    } else {
        // SAFETY: the ordinary sink is exclusively borrowed after producer quiescence.
        unsafe { drop((*sink).take_pending()) };
    }
}

/// Borrow the shared sender while a live endpoint pins its backing.
/// # Safety
/// The endpoint is exclusively borrowed until the operation is quiescent.
pub(super) unsafe fn shared(sink: *mut HewSink) -> Option<Arc<SharedSender>> {
    if sink.is_null() {
        return None;
    }
    // SAFETY: this live endpoint owns the Arc allocation named by its adapter identity.
    let context = unsafe { (*sink).runtime_adapter() }.cast::<SharedSender>();
    if context.is_null() {
        return None;
    }
    // SAFETY: the endpoint's retained Arc pins this exact shared owner allocation.
    unsafe {
        Arc::increment_strong_count(context);
        Some(Arc::from_raw(context))
    }
}

/// Complete an immediately ready typed pipe or TCP write on either a raw sink
/// or an already-wrapped unencoded `SharedSender`. Returns `false` whenever
/// backpressure, encoder invocation, closure, contention, or budget refusal
/// requires the parked write path. A pipe then leaves `data` untouched. A TCP
/// socket may have taken the front of the bytes: `data` is what remains, and
/// the sink keeps the count for the parked write.
///
/// # Safety
/// `sink` is borrowed live, `data` holds one owned element matching `layout`,
/// and `parent` is null or the caller's live resumable invocation frame. After
/// `false` the next operation on `sink` is the parked write of `data`.
pub(super) unsafe fn try_write_typed_ready(
    sink: *mut HewSink,
    data: *mut c_void,
    layout: HewValueLayout,
    parent: *const crate::coro_state::HewCoroState,
) -> bool {
    // SAFETY: the live sink pins any installed shared sender adapter.
    if let Some(owner) = unsafe { shared(sink) } {
        if owner.encoder.is_some() {
            return false;
        }
        let pipe = match owner.channel.as_ref() {
            Some(core) if !parent.is_null() && core.is_typed() => Some(core),
            // Single-holder TCP sink: partial writes stay ordered before `start_native`.
            None if owner.endpoints.load(Ordering::Acquire) == 1 => None,
            Some(_) | None => return false,
        };
        // SAFETY: `shared(sink)` already observed a non-null adapter, so
        // `with_shared` only inspects the endpoint lock and never installs.
        let claimed = unsafe {
            (*sink).with_shared(
                |_| std::process::abort(),
                |_, closed| {
                    if closed {
                        false
                    } else {
                        let mut gate = owner.gate.lock_or_recover();
                        if gate.busy || !gate.writers.is_empty() {
                            false
                        } else {
                            gate.busy = true;
                            true
                        }
                    }
                },
            )
        };
        if !claimed {
            return false;
        }
        // SAFETY: the gate serializes this write; operands stay live through the call.
        let accepted = unsafe {
            match pipe {
                Some(core) => send_ready(core, data, layout, parent),
                None => {
                    crate::platform::host_io::try_direct_tcp_write(owner.sink, data, layout, parent)
                }
            }
        };
        owner.release();
        return accepted;
    }
    // SAFETY: the caller borrows a live sink endpoint or passes null.
    let piped = unsafe { sink.as_ref() }.is_some_and(|sink| !sink.channel_core_ptr().is_null());
    if piped && parent.is_null() {
        return false;
    }
    // SAFETY: the caller borrows a live unwrapped sink endpoint.
    let Some(core) = (unsafe { super::clone_sink_channel_core(sink) }) else {
        // SAFETY: unwrapped single-holder sink; try a direct non-blocking TCP write.
        return unsafe {
            crate::platform::host_io::try_direct_tcp_write(sink, data, layout, parent)
        };
    };
    if !core.is_typed() {
        return false;
    }
    // SAFETY: operands stay live for this immediate send attempt.
    unsafe { send_ready(&core, data, layout, parent) }
}

/// Try one send while the sender's account holds the slot of its input, as a
/// parked write does. A refused slot is left to that write, which reports it.
///
/// # Safety
/// As [`try_write_typed_ready`]; the caller serializes writes to `core`.
unsafe fn send_ready(
    core: &crate::channel_core::ChannelCore,
    data: *mut c_void,
    layout: HewValueLayout,
    parent: *const crate::coro_state::HewCoroState,
) -> bool {
    // SAFETY: the caller retains its live invocation across this call.
    let source = unsafe { crate::owned_value_budget::materialize::invocation_owner(parent) };
    let input = match &source {
        None => None,
        // SAFETY: the checked layout describes the caller's initialized value.
        Some(owner) => match unsafe { crate::owned_value_budget::visit::slot_bytes(&layout) }
            .map(|bytes| owner.reserve_new(bytes))
        {
            Ok(Ok(reservation)) => Some(reservation),
            _ => return false,
        },
    };
    // SAFETY: forwarded.
    let accepted = unsafe { core.try_send_typed_ready(data, layout, source) };
    drop(input);
    accepted
}

/// Transfer one byte sink and a checked synchronous encoder into a sender.
/// # Safety
/// Both value descriptors are exact, immutable and outlive every cloned endpoint.
#[no_mangle]
pub unsafe extern "C" fn hew_sink_from_encoder(
    sink: *mut HewSink,
    encoder: *mut HewCallableValue,
    sink_layout: *const HewValueLayout,
    encoder_layout: *const HewValueLayout,
    out_status: *mut i32,
) -> *mut HewSink {
    cabi_guard!(out_status.is_null(), std::ptr::null_mut());
    // SAFETY: the compiler provides writable status and live concrete descriptors.
    unsafe { out_status.write(0) };
    if sink.is_null() || encoder.is_null() || sink_layout.is_null() || encoder_layout.is_null() {
        // SAFETY: out_status verified non-null above.
        unsafe { out_status.write(hew_cabi::managed::UNDESCRIBED) };
        return std::ptr::null_mut();
    }
    // SAFETY: the checked layout describes the source value retained by this write.
    let width = unsafe {
        crate::owned_value_budget::visit::slot_bytes(&*sink_layout).and_then(|sink| {
            crate::owned_value_budget::visit::slot_bytes(&*encoder_layout).and_then(|encoder| {
                sink.checked_add(encoder)
                    .ok_or(hew_cabi::managed::HEAP_EXCEEDED)
            })
        })
    };
    let width = match width {
        Ok(width) => width,
        Err(status) => {
            // SAFETY: the caller provides a writable status output for this constructor.
            unsafe { out_status.write(status) };
            return std::ptr::null_mut();
        }
    };
    let Ok(reservation) = crate::owned_value_budget::current_owner()
        .map(|owner| owner.reserve_new(width))
        .transpose()
    else {
        // SAFETY: the caller provides a writable status output for this constructor.
        unsafe { out_status.write(hew_cabi::managed::HEAP_EXCEEDED) };
        return std::ptr::null_mut();
    };
    // SAFETY: the compiler transfers one complete callable carrier.
    let encoder = unsafe { encoder.read() };
    // SAFETY: construction exclusively consumes the underlying endpoint.
    let finished = unsafe { (*sink).is_closed() };
    // SAFETY: this consumed endpoint retains its channel until its last producer finishes.
    let channel = unsafe { channel(sink) };
    let owner = Arc::new(SharedSender {
        // SAFETY: both transferred owners retain their checked descriptors.
        _code: unsafe {
            [
                crate::code_owner::CodeRoot::acquire((*sink_layout).code_owner),
                crate::code_owner::CodeRoot::acquire((*encoder_layout).code_owner),
            ]
        },
        sink,
        channel,
        encoder: Some(encoder),
        // SAFETY: the compiler provides both checked static value descriptors.
        sink_layout: unsafe { *sink_layout },
        // SAFETY: this checked encoder descriptor is immutable and static.
        encoder_layout: Some(unsafe { *encoder_layout }),
        gate: Mutex::default(),
        waiters: ReadinessRegistrations::default(),
        endpoints: AtomicUsize::new(usize::from(!finished)),
        holders: Mutex::new(1),
    });
    if let Some(reservation) = reservation {
        // The two owned inputs move beneath this new shared root; their existing
        // descendant interests remain unchanged in the same incarnation.
        reservation.commit(&[crate::owned_value_budget::ManagedStorage {
            identity: Arc::as_ptr(&owner) as usize,
            bytes: width,
        }]);
    }
    endpoint(owner, finished)
}

/// Clone an endpoint after acquiring this incarnation's shared payload interest.
/// # Safety
/// The source loan and its descriptor remain live; status is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_sink_clone_checked(
    sink: *mut HewSink,
    layout: *const HewValueLayout,
    out_status: *mut i32,
) -> *mut HewSink {
    cabi_guard!(out_status.is_null(), std::ptr::null_mut());
    // SAFETY: the caller provides a writable status output for this constructor.
    unsafe { out_status.write(0) };
    if sink.is_null() {
        return std::ptr::null_mut();
    }
    if layout.is_null() {
        // SAFETY: out_status verified non-null above.
        unsafe { out_status.write(hew_cabi::managed::UNDESCRIBED) };
        return std::ptr::null_mut();
    }
    let acquired = match crate::owned_value_budget::current_owner()
        .map(|owner| {
            // SAFETY: the immutable source loan pins the descriptor-selected graph.
            unsafe { owner.acquire_value(&*layout, (&raw const sink).cast()) }
        })
        .transpose()
    {
        Ok(acquired) => acquired,
        Err(status) => {
            // SAFETY: the caller provides a writable status output for this constructor.
            unsafe { out_status.write(status) };
            return std::ptr::null_mut();
        }
    };
    // SAFETY: the existing physical clone does not duplicate account acquisition.
    let result = unsafe { hew_sink_clone(sink, layout) };
    if let Some(acquired) = acquired {
        acquired.commit();
    }
    result
}

/// Clone an endpoint without duplicating its underlying resource or codec.
/// # Safety
/// The caller borrows a live sink and provides its exact static value descriptor.
#[no_mangle]
pub unsafe extern "C" fn hew_sink_clone(
    sink: *mut HewSink,
    layout: *const HewValueLayout,
) -> *mut HewSink {
    cabi_guard!(sink.is_null() || layout.is_null(), std::ptr::null_mut());
    // SAFETY: the source read loan pins this endpoint through atomic owner retention.
    let (owner, closed) = unsafe { retain(sink, layout, true) };
    endpoint(owner, closed)
}

/// # Safety
/// The source read loan pins the endpoint and its exact static descriptor.
pub(super) unsafe fn retain(
    sink: *mut HewSink,
    layout: *const HewValueLayout,
    clone_endpoint: bool,
) -> (Arc<SharedSender>, bool) {
    // SAFETY: installation only allocates the shared owner and endpoint; no authored
    // callback or continuation executes while the endpoint installation lock is held.
    unsafe {
        (*sink).with_shared(
            |original| {
                let closed = original.is_closed();
                let channel = super::clone_sink_channel_core(&raw const original);
                let owner = Arc::new(SharedSender {
                    _code: [
                        crate::code_owner::CodeRoot::acquire((*layout).code_owner),
                        crate::code_owner::CodeRoot::acquire(std::ptr::null()),
                    ],
                    sink: Box::into_raw(Box::new(original)),
                    channel,
                    encoder: None,
                    sink_layout: *layout,
                    encoder_layout: None,
                    gate: Mutex::default(),
                    waiters: ReadinessRegistrations::default(),
                    endpoints: AtomicUsize::new(usize::from(!closed)),
                    holders: Mutex::new(1),
                });
                *Box::from_raw(endpoint(owner, closed))
            },
            |context, closed| {
                let context = context.cast::<SharedSender>();
                Arc::increment_strong_count(context);
                let owner = Arc::from_raw(context);
                if clone_endpoint {
                    *owner.holders.lock_or_recover() += 1;
                    if !closed {
                        owner.endpoints.fetch_add(1, Ordering::AcqRel);
                    }
                }
                (owner, closed)
            },
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::owned_value_budget::{with_value_owner, ValueOwner};
    use hew_cabi::managed::HewManagedValueDescriptor;

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn a_local_writer_yields_to_the_queued_head_after_one_bypass() {
        let mut gate = WriteGate::default();
        let endpoints = AtomicUsize::new(2);
        let (first_ready, first) = crate::wake::blocking::Readiness::new();
        let (local_ready, local) = crate::wake::blocking::Readiness::new();
        let (first, local) = (Arc::new(first), Arc::new(local));
        let (mut waiting, mut sending) = (None, None);
        assert!(gate.claim());
        std::thread::scope(|scope| {
            scope.spawn(|| assert!(!gate.poll(&mut waiting, &first)));
        });
        assert!(!gate.poll(&mut sending, &local));
        gate.busy = false;
        gate.next(&endpoints).unwrap().wake();
        assert!(local_ready.is_pending());
        assert!(!first_ready.is_pending());
        assert!(gate.poll(&mut sending, &local));
        gate.busy = false;
        assert!(!gate.poll(&mut sending, &local));
        gate.next(&endpoints).unwrap().wake();
        assert!(first_ready.is_pending());
    }

    #[test]
    fn a_continuous_sender_must_yield_to_a_notified_writer() {
        let mut gate = WriteGate::default();
        let (_, first) = crate::wake::blocking::Readiness::new();
        let (_, hot) = crate::wake::blocking::Readiness::new();
        let (first, hot) = (Arc::new(first), Arc::new(hot));
        let endpoints = AtomicUsize::new(2);
        let (mut waiting, mut sending) = (None, None);
        assert!(gate.claim());
        assert!(!gate.poll(&mut waiting, &first));
        gate.busy = false;
        assert!(gate.next(&endpoints).is_some());
        // A new clone cannot extend the current burst.
        assert!(gate.poll(&mut sending, &hot));
        gate.busy = false;
        endpoints.fetch_add(1, Ordering::Relaxed);
        assert!(!gate.poll(&mut sending, &hot));
        // A spurious poll cannot renew the burst. Non-parking sends
        // still claim a free gate and do not reset the waiting turn.
        assert!(!gate.poll(&mut sending, &hot));
        assert!(gate.claim());
        gate.busy = false;
        assert!(!gate.poll(&mut sending, &hot));
        assert!(gate.next(&endpoints).is_some());
        assert_eq!(gate.turn.as_ref().unwrap().notified, waiting.unwrap());
        assert!(gate.poll(&mut waiting, &first));
        gate.busy = false;
        assert!(gate.poll(&mut sending, &hot));
        assert!(gate.writers.is_empty());
    }

    unsafe extern "C-unwind" fn drop_sink(slot: *mut c_void) {
        // SAFETY: this descriptor receives an initialized owning Sink slot.
        unsafe { super::super::hew_sink_close(slot.cast::<*mut HewSink>().read()) };
    }

    unsafe extern "C-unwind" fn drop_callable(slot: *mut c_void) {
        // SAFETY: this descriptor receives an initialized owning callable slot.
        unsafe { crate::callable::hew_callable_drop(slot.cast()) };
    }

    fn owned_sink_layout() -> HewValueLayout {
        HewValueLayout {
            size: size_of::<*mut HewSink>(),
            align: align_of::<*mut HewSink>(),
            ownership_kind: crate::vec::HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: None,
            drop_fn: Some(drop_sink),
            release_start: None,
            code_owner: std::ptr::null(),
            managed: &HewManagedValueDescriptor {
                slot_bytes: 8,
                visit: Some(hew_managed_visit_sink),
            },
        }
    }

    #[test]
    fn endpoints_released_at_once_release_what_they_share() {
        thread_local! {
            static RELEASED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
        }
        unsafe extern "C-unwind" fn count_release(slot: *mut c_void) {
            RELEASED.set(RELEASED.get() + 1);
            // SAFETY: forwarded from the release of an owning `Sink` slot.
            unsafe { drop_sink(slot) };
        }
        let layout = HewValueLayout {
            drop_fn: Some(count_release),
            ..owned_sink_layout()
        };
        let sink = super::super::into_sink_ptr((), |(), _| {}, |()| {}, |()| {});
        // SAFETY: each endpoint is released once, with no operation in flight.
        unsafe {
            let copy = hew_sink_clone(sink, &raw const layout);
            // Another thread in the middle of a release still holds its `Arc`.
            let releasing = shared(sink).expect("a cloned sink is shared");
            super::super::hew_sink_close(sink);
            assert_eq!(RELEASED.get(), 0);
            super::super::hew_sink_close(copy);
            drop(releasing);
        }
        assert_eq!(RELEASED.get(), 1);
    }

    #[test]
    #[expect(
        clippy::too_many_lines,
        reason = "one two-account ownership lifecycle control"
    )]
    fn shared_encoder_reserves_before_move_and_releases_each_actor_interest() {
        let sink_layout = owned_sink_layout();
        let callable_layout = HewValueLayout {
            size: size_of::<HewCallableValue>(),
            align: align_of::<HewCallableValue>(),
            ownership_kind: crate::vec::HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: None,
            drop_fn: Some(drop_callable),
            release_start: None,
            code_owner: std::ptr::null(),
            managed: &HewManagedValueDescriptor {
                slot_bytes: 8,
                visit: Some(crate::owned_value_budget::visit::hew_managed_visit_callable),
            },
        };
        let empty_layout = HewValueLayout {
            size: 0,
            align: 1,
            ownership_kind: crate::vec::HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: std::ptr::null(),
            managed: &HewManagedValueDescriptor {
                slot_bytes: 0,
                visit: None,
            },
        };
        let descriptor = crate::callable::HewCallableDescriptor {
            environment: &raw const empty_layout,
            invoke_borrow: None,
            invoke_once: None,
            invoke_borrow_sync: None,
            invoke_once_sync: None,
            specializations: std::ptr::null(),
        };
        let mut encoder = HewCallableValue {
            environment: std::ptr::null_mut(),
            descriptor: &raw const descriptor,
        };
        let closes = Arc::new(AtomicUsize::new(0));
        let sink = super::super::into_sink_ptr(
            Arc::clone(&closes),
            |_, _| {},
            |_| {},
            |count| {
                count.fetch_add(1, Ordering::SeqCst);
            },
        );
        // SAFETY: all descriptors and retained endpoints outlive every alias and its cleanup.
        unsafe {
            let too_small = ValueOwner::new(Some(15));
            let mut status = 0;
            let refused = with_value_owner(&Some(too_small.clone()), || {
                hew_sink_from_encoder(
                    sink,
                    &raw mut encoder,
                    &raw const sink_layout,
                    &raw const callable_layout,
                    &raw mut status,
                )
            });
            assert!(refused.is_null());
            assert_eq!(status, hew_cabi::managed::HEAP_EXCEEDED);
            assert_eq!(encoder.descriptor, &raw const descriptor);
            assert!(!(*sink).is_closed());
            assert_eq!(too_small.live_bytes(), 0);
            let source = ValueOwner::new(Some(16));
            let endpoint = with_value_owner(&Some(source.clone()), || {
                hew_sink_from_encoder(
                    sink,
                    &raw mut encoder,
                    &raw const sink_layout,
                    &raw const callable_layout,
                    &raw mut status,
                )
            });
            assert!(!endpoint.is_null());
            assert_eq!(status, 0);
            assert_eq!(source.live_bytes(), 16);
            let copy = with_value_owner(&Some(source.clone()), || {
                hew_sink_clone_checked(endpoint, &raw const sink_layout, &raw mut status)
            });
            assert_eq!(status, 0);
            assert_eq!(source.live_bytes(), 16);
            let destination = ValueOwner::new(Some(16));
            crate::owned_value_budget::transfer::ValueTransfer::prepare(
                Some(source.clone()),
                Some(destination.clone()),
                &raw const sink_layout,
                (&raw const copy).cast(),
            )
            .unwrap()
            .commit()
            .unwrap();
            assert_eq!(source.live_bytes(), 16);
            assert_eq!(destination.live_bytes(), 16);
            with_value_owner(&Some(source.clone()), || {
                super::super::hew_sink_close(endpoint);
            });
            assert_eq!(source.live_bytes(), 0);
            assert_eq!(destination.live_bytes(), 16);
            assert_eq!(closes.load(Ordering::SeqCst), 0);
            with_value_owner(&Some(destination.clone()), || {
                super::super::hew_sink_close(copy);
            });
            assert_eq!(destination.live_bytes(), 0);
            assert_eq!(closes.load(Ordering::SeqCst), 1);
        }
    }
}
