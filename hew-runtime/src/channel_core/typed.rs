//! Raw typed Pipe slot images. Content channels keep their existing byte
//! envelopes; a typed Pipe never serializes strings or bytes on actor handoff.

use super::actor_result::{ActorResult, Terminal, WaitDeadline};
use super::{ChannelCore, NativeRegistration};
use crate::owned_value_budget::{current_owner, transfer, ManagedStorage, ValueOwner};
use crate::wake::OwnedWaker;
use core::ffi::c_void;
use hew_cabi::managed::{
    visit_value, HewManagedStorageVisitor, HewManagedWalkKind, DESCEND, SKIP_DESCENDANTS,
    TRANSFER_PENDING,
};
use hew_cabi::value::HewValueLayout;
use std::sync::Arc;

#[derive(Debug)]
pub(super) struct State {
    pub(super) width: u64,
    owner: Option<ValueOwner>,
    pub(super) binding: Option<transfer::DestinationBinding>,
    pipe_owner: Option<crate::program_end::observer::Owner>,
    frozen: Option<usize>,
    prepared_children: bool,
    pub(super) active: bool,
    transfer_wakes: Vec<OwnedWaker>,
    root_live: bool,
    pub(super) producer: Option<Box<super::actor::Producer>>,
}

impl State {
    /// The pending request and the obligation to release a running producer
    /// follow the reader through the same transfer as the buffered items.
    unsafe fn transfer_reader(&mut self, visitor: *const HewManagedStorageVisitor, bound: bool) {
        // SAFETY: the caller is committing the active transfer.
        self.owner = unsafe { transfer::destination_owner(visitor) };
        // SAFETY: the same visitor carries the receiving turn.
        self.binding = unsafe { transfer::destination_binding(visitor) };
        if let Some(producer) = &mut self.producer {
            producer.transfer_owner(self.owner.clone());
            if bound {
                producer.rebind(self.binding.as_ref().map(|binding| binding.actor_turn));
            }
        }
    }
}

impl ChannelCore {
    /// Create the unique receiving provider before either endpoint is exposed.
    /// # Safety
    /// The compiler retains the exact descriptor through this construction.
    pub(crate) unsafe fn new_typed(capacity: usize, layout: HewValueLayout) -> Arc<Self> {
        let core = Arc::new(Self::new_typed_shell(capacity));
        // SAFETY: the compiler supplies canonical managed metadata for T.
        let width = unsafe { layout.managed.as_ref() }
            .expect("typed Pipe element metadata")
            .slot_bytes;
        let owner = current_owner();
        if let Some(owner) = &owner {
            owner
                .acquire(&[ManagedStorage {
                    identity: Arc::as_ptr(&core) as usize,
                    bytes: 0,
                }])
                .expect("an empty Pipe has no managed payload")
                .commit();
        }
        core.stamp_elem_layout(&layout);
        core.locked().typed = Some(State {
            width,
            owner,
            binding: transfer::current_binding(),
            pipe_owner: crate::actor_native::wait_graph::join::root_owner(),
            frozen: None,
            prepared_children: false,
            active: false,
            transfer_wakes: Vec::new(),
            root_live: true,
            producer: None,
        });
        core
    }

    pub(crate) fn is_typed(&self) -> bool {
        self.typed
    }

    unsafe fn copy_slot_out(slot: Slot, out: *mut c_void) {
        if slot.layout.size != 0 {
            // SAFETY: slot owns the exact image and out is disjoint writable storage.
            unsafe {
                core::ptr::copy_nonoverlapping(
                    slot.as_ptr().cast::<u8>(),
                    out.cast::<u8>(),
                    slot.layout.size,
                );
            }
        }
        drop(slot);
    }

    unsafe fn push_typed_slot(inner: &mut super::Inner, slot: Slot) {
        if let Some(ActorResult::Pending(_, is_error)) = inner.actor_result {
            // SAFETY: the core pins its result descriptor and this fresh image.
            if unsafe { is_error(slot.as_ptr()) } != 0 {
                inner.actor_result = Some(ActorResult::Declared);
            }
        }
        inner.queue.push_back(QueueItem::Typed(slot));
    }

    /// Complete an immediately ready typed pipe receive without allocating a
    /// parked `TypedRead` receipt. Returns 1 with an owned element in `out`, 2
    /// at EOF, 3 with an owned fault in `fault_out`, or 0 when the caller must
    /// fall back to `TypedRead`.
    ///
    /// # Safety
    /// The caller holds an exclusive stream borrow with its own resumable
    /// frame, and `out`/`fault_out` are disjoint writable slots matching the
    /// pipe's element descriptor.
    pub(crate) unsafe fn try_recv_typed_ready(
        &self,
        out: *mut c_void,
        fault_out: *mut *mut crate::fault::HewFault,
    ) -> i32 {
        let action = {
            let mut guard = self.locked();
            let inner = &mut *guard;
            let Some(state) = inner.typed.as_mut() else {
                return 0;
            };
            if state.producer.is_some()
                || inner.actor_result.is_some()
                || state.active
                || state.frozen.is_some()
            {
                return 0;
            }
            if inner.queue.is_empty() {
                if inner.sink_fault {
                    None
                } else if inner.sink_closed || inner.stream_closed {
                    return 2;
                } else {
                    return 0;
                }
            } else {
                let budget = state.owner.clone().map(|owner| {
                    let old = Self::typed_bytes(inner.queue.len(), state.width)
                        .expect("retained Pipe width");
                    state.active = true;
                    (owner, old, state.width)
                });
                let Some(QueueItem::Typed(slot)) = inner.queue.pop_front() else {
                    std::process::abort();
                };
                let (writers, notify_foreign) = if budget.is_some() {
                    (smallvec::SmallVec::new(), false)
                } else {
                    (
                        std::mem::take(&mut inner.native_producers),
                        inner.foreign_waiters != 0,
                    )
                };
                Some((slot, budget, writers, notify_foreign))
            }
        };
        let Some((slot, budget, writers, notify_foreign)) = action else {
            // SAFETY: caller supplies writable fault_out.
            unsafe {
                *fault_out = Box::into_raw(Box::new(crate::fault::HewFault::with_message(
                    crate::internal::types::HEW_TRAP_USER_PANIC,
                    self.fault_message(),
                )));
            }
            return 3;
        };
        if let Some((owner, old, width)) = budget {
            let identity = std::ptr::from_ref(self) as usize;
            owner
                .prepare_in_place_change(
                    ManagedStorage {
                        identity,
                        bytes: old,
                    },
                    old - width,
                )
                .expect("refund a ready Pipe slot")
                .commit(identity);
            // SAFETY: out is disjoint writable storage matching the element descriptor.
            unsafe { Self::copy_slot_out(slot, out) };
            self.finish_typed_activity();
            return 1;
        }
        // SAFETY: out is disjoint writable storage matching the element descriptor.
        unsafe { Self::copy_slot_out(slot, out) };
        Self::wake_native(writers);
        if notify_foreign {
            self.cv.notify_all();
        }
        1
    }

    /// Complete an immediately ready typed pipe send without allocating a
    /// parked `TypedWrite` operation. Returns `true` only when the item has
    /// been moved into the queue; returns `false` leaving `input` untouched on
    /// any closed, full, busy, pending-transfer, or over-budget condition.
    ///
    /// # Safety
    /// `input` holds one initialized owned value matching `layout`, and
    /// `parent` is the caller's live resumable invocation frame.
    pub(crate) unsafe fn try_send_typed_ready(
        &self,
        input: *mut c_void,
        layout: HewValueLayout,
        parent: *const crate::coro_state::HewCoroState,
    ) -> bool {
        // SAFETY: the caller retains its live invocation frame across this call.
        let source = unsafe { crate::owned_value_budget::materialize::invocation_owner(parent) };
        let (owner, binding, old, width) = {
            let mut guard = self.locked();
            let inner = &mut *guard;
            if inner.stream_closed || inner.sink_closed || inner.sink_fault {
                return false;
            }
            let Some(state) = inner.typed.as_mut() else {
                return false;
            };
            if state.active || state.frozen.is_some() || inner.queue.len() >= inner.capacity {
                return false;
            }
            let inert = source.is_none()
                && state.owner.is_none()
                // SAFETY: layout is a live compiler-verified descriptor.
                && unsafe { transfer::is_inert(None, None, &raw const layout) };
            if inert {
                // SAFETY: input is an initialized value matching layout.
                let slot = unsafe { Slot::copy_image(layout, input) };
                // SAFETY: slot owns a fresh image matching the core's descriptor.
                unsafe { Self::push_typed_slot(inner, slot) };
                let reader = inner.native_consumer.take();
                let notify_foreign = inner.foreign_waiters != 0;
                drop(guard);
                if let Some(reader) = reader.and_then(NativeRegistration::into_waker) {
                    reader.wake();
                }
                if notify_foreign {
                    self.cv.notify_all();
                }
                return true;
            }
            let Ok(old) = Self::typed_bytes(inner.queue.len(), state.width) else {
                return false;
            };
            state.active = true;
            (state.owner.clone(), state.binding.clone(), old, state.width)
        };
        let backing = if let Some(owner) = &owner {
            let Some(bytes) = old.checked_add(width) else {
                self.finish_typed_activity();
                return false;
            };
            let Ok(backing) = owner.prepare_in_place_change(
                ManagedStorage {
                    identity: std::ptr::from_ref(self) as usize,
                    bytes: old,
                },
                bytes,
            ) else {
                self.finish_typed_activity();
                return false;
            };
            Some(backing)
        } else {
            None
        };
        let is_closed = || {
            let inner = self.locked();
            inner.stream_closed || inner.sink_closed || inner.sink_fault
        };
        if is_closed() {
            drop(backing);
            self.finish_typed_activity();
            return false;
        }
        // SAFETY: input and layout stay live while active pins the destination pipe.
        let mut transfer =
            unsafe { transfer::ValueTransfer::begin(source, owner, &raw const layout, input) };
        transfer.set_destination_binding(binding);
        // SAFETY: source and destination remain pinned until commit or abort.
        if !matches!(unsafe { transfer.poll_prepare() }, Ok(true)) || is_closed() {
            drop(transfer);
            drop(backing);
            self.finish_typed_activity();
            return false;
        }
        // SAFETY: reservation and transfer preparation pinned the unchanged input.
        let slot = unsafe { Slot::copy_image(layout, input) };
        // SAFETY: capacity and destination acquisition are accepted.
        if unsafe { transfer.commit() }.is_err() {
            std::process::abort();
        }
        if let Some(backing) = backing {
            backing.commit(std::ptr::from_ref(self) as usize);
        }
        // SAFETY: slot owns a fresh committed image matching the core's descriptor.
        unsafe { Self::push_typed_slot(&mut self.locked(), slot) };
        self.finish_typed_activity();
        true
    }

    fn typed_bytes(count: usize, width: u64) -> Result<u64, i32> {
        width
            .checked_mul(count as u64)
            .ok_or(hew_cabi::managed::HEAP_EXCEEDED)
    }

    fn finish_typed_activity(&self) {
        let (wakes, reader, writers, notify_foreign) = {
            let mut inner = self.locked();
            let state = inner.typed.as_mut().expect("typed Pipe activity");
            state.active = false;
            (
                std::mem::take(&mut state.transfer_wakes),
                inner.native_consumer.take(),
                std::mem::take(&mut inner.native_producers),
                inner.foreign_waiters != 0,
            )
        };
        for wake in wakes {
            wake.wake();
        }
        if let Some(reader) = reader.and_then(NativeRegistration::into_waker) {
            reader.wake();
        }
        Self::wake_native(writers);
        if notify_foreign {
            self.cv.notify_all();
        }
    }

    fn finish_typed_transfer(&self, key: Option<usize>) {
        let (wakes, transfers, notify_foreign) = {
            let mut inner = self.locked();
            let state = inner.typed.as_mut().expect("typed Pipe descriptor");
            if state.frozen == key {
                state.frozen = None;
                state.prepared_children = false;
            }
            let transfers = std::mem::take(&mut state.transfer_wakes);
            (
                std::mem::take(&mut inner.native_producers),
                transfers,
                inner.foreign_waiters != 0,
            )
        };
        Self::wake_native(wakes);
        for wake in transfers {
            wake.wake();
        }
        if notify_foreign {
            self.cv.notify_all();
        }
    }

    /// Visit the receiving provider only; producer endpoints do not retain it.
    /// # Safety
    /// A transfer freezes this provider before account traversal. Ordinary
    /// account walks retain that same exclusive receiving Stream lifetime.
    pub(crate) unsafe fn visit_typed(&self, visitor: *const HewManagedStorageVisitor) -> i32 {
        // SAFETY: the owning descriptor pins this callback and its context.
        unsafe {
            let kind = (*visitor).kind;
            let (width, count, live) = {
                let inner = self.locked();
                let Some(state) = &inner.typed else {
                    return 0;
                };
                (state.width, inner.queue.len(), state.root_live)
            };
            if !live {
                return 0;
            }
            let bytes = match Self::typed_bytes(count, width) {
                Ok(bytes) => bytes,
                Err(error) => return error,
            };
            match ((*visitor).storage)((*visitor).context, (self as *const Self).cast(), bytes) {
                SKIP_DESCENDANTS => return 0,
                DESCEND => {}
                error => return error,
            }
            let transfer_kind = matches!(
                kind,
                HewManagedWalkKind::PrepareTransfer
                    | HewManagedWalkKind::CommitTransfer
                    | HewManagedWalkKind::AbortTransfer
                    | HewManagedWalkKind::ResumeTransfer
            );
            let key = transfer_kind.then(|| transfer::transfer_identity(visitor) as usize);
            let mut walk_children = true;
            let slots = {
                let mut inner = self.locked();
                let bound = inner.actor_stream_cancellation.is_some();
                let state = inner.typed.as_mut().expect("typed Pipe descriptor");
                if matches!(
                    kind,
                    HewManagedWalkKind::AbortTransfer | HewManagedWalkKind::ResumeTransfer
                ) && state.frozen != key
                {
                    return 0;
                }
                if kind == HewManagedWalkKind::PrepareTransfer {
                    if state.frozen.is_some_and(|held| Some(held) != key) || state.active {
                        if let Some(waker) = transfer::transfer_waker(visitor) {
                            state.transfer_wakes.push(waker);
                        }
                        // Establish this gate before awaiting the active publisher,
                        // so a later producer cannot overtake the transfer.
                        if state.frozen.is_none() {
                            state.frozen = key;
                        }
                        return TRANSFER_PENDING;
                    }
                    state.frozen = key;
                    state.prepared_children = true;
                }
                if kind == HewManagedWalkKind::AbortTransfer {
                    walk_children = state.prepared_children;
                }
                if kind == HewManagedWalkKind::CommitTransfer {
                    state.transfer_reader(visitor, bound);
                }
                if walk_children {
                    inner
                        .queue
                        .iter()
                        .map(|item| match item {
                            QueueItem::Typed(slot) => (slot.layout, slot.as_ptr()),
                            QueueItem::Content(_) => std::process::abort(),
                        })
                        .collect::<Vec<_>>()
                } else {
                    Vec::new()
                }
            };
            if walk_children {
                let inner = self.locked();
                if let Some(producer) = inner.typed.as_ref().and_then(|s| s.producer.as_ref()) {
                    let status = producer.visit(visitor);
                    if status != 0 {
                        return status;
                    }
                }
            }
            for (layout, slot) in slots {
                let status = visit_value(&layout, slot, visitor);
                if status != 0 {
                    return status;
                }
            }
            if matches!(
                kind,
                HewManagedWalkKind::AbortTransfer | HewManagedWalkKind::ResumeTransfer
            ) {
                self.finish_typed_transfer(key);
            }
            0
        }
    }
}
pub(crate) use super::item::{QueueItem, Slot};

/// A reserved, unpublished send borrowing its enclosing operation's typed slot.
/// The parent remains responsible for that slot until poll returns acceptance.
pub(crate) struct TypedWrite {
    core: Arc<ChannelCore>,
    input: *mut c_void,
    layout: HewValueLayout,
    parent: *const crate::coro_state::HewCoroState,
    waker: Arc<OwnedWaker>,
    transfer: Option<transfer::ValueTransfer>,
    backing: Option<crate::owned_value_budget::BackingChange>,
    reserved: bool,
    accepted: bool,
}

impl TypedWrite {
    /// # Safety
    /// The retained parent pins its initialized input until acceptance/cleanup.
    pub(crate) unsafe fn new(
        core: Arc<ChannelCore>,
        input: *mut c_void,
        layout: HewValueLayout,
        parent: *const crate::coro_state::HewCoroState,
        waker: Arc<OwnedWaker>,
    ) -> Box<Self> {
        Box::new(Self {
            core,
            input,
            layout,
            parent,
            waker,
            transfer: None,
            backing: None,
            reserved: false,
            accepted: false,
        })
    }

    pub(crate) fn cancel(&mut self) {
        if !self.accepted {
            self.withdraw(&mut self.core.locked());
        }
        // Aborting nested provider gates must precede releasing core admission.
        self.transfer.take();
        self.backing.take();
        if self.reserved {
            self.reserved = false;
            self.core.finish_typed_activity();
        }
    }

    /// Quiesce the child protocol before the parent's input graph is visited.
    /// # Safety
    /// The operation retains this receipt and its input through the walk.
    pub(crate) unsafe fn visit_protocol(
        &mut self,
        visitor: *const HewManagedStorageVisitor,
    ) -> i32 {
        // SAFETY: the enclosing operation pins this synchronous visitor.
        if unsafe { (*visitor).kind } == HewManagedWalkKind::PrepareTransfer {
            self.cancel();
        }
        0
    }

    // A wake can come from the payload's transfer independently of the
    // channel. Withdraw this operation's previous wait on every new poll.
    fn withdraw(&self, inner: &mut super::Inner) {
        inner.native_producers.retain(|entry| {
            entry.is_live()
                && !matches!(entry, NativeRegistration::Observe(target)
                    if std::ptr::addr_eq(target.as_ptr(), Arc::as_ptr(&self.waker)))
        });
    }

    fn park(&self, inner: &mut super::Inner) {
        inner
            .native_producers
            .push(NativeRegistration::Observe(Arc::<OwnedWaker>::downgrade(
                &self.waker,
            )));
    }

    fn reserve(&mut self) -> Result<(), i32> {
        let (owner, binding, old, width) = {
            let mut inner = self.core.locked();
            self.withdraw(&mut inner);
            if inner.stream_closed || inner.sink_closed || inner.sink_fault {
                return Err(2);
            }
            let state = inner.typed.as_ref().expect("typed Pipe write");
            if state.active || state.frozen.is_some() || inner.queue.len() >= inner.capacity {
                self.park(&mut inner);
                return Err(0);
            }
            let Ok(old) = ChannelCore::typed_bytes(inner.queue.len(), state.width) else {
                std::process::abort();
            };
            let state = inner.typed.as_mut().expect("typed Pipe write");
            state.active = true;
            (state.owner.clone(), state.binding.clone(), old, state.width)
        };
        self.reserved = true;
        if let Some(owner) = &owner {
            let Some(bytes) = old.checked_add(width) else {
                return Err(self.refuse(owner));
            };
            match owner.prepare_in_place_change(
                ManagedStorage {
                    identity: Arc::as_ptr(&self.core) as usize,
                    bytes: old,
                },
                bytes,
            ) {
                Ok(backing) => self.backing = Some(backing),
                Err(_) => return Err(self.refuse(owner)),
            }
        }
        // SAFETY: the enclosing operation retains its parent and input;
        // this reservation prevents transfer of the receiving provider.
        let source =
            unsafe { crate::owned_value_budget::materialize::invocation_owner(self.parent) };
        // SAFETY: the parent pins the same initialized input until commit/drop.
        let mut transfer = unsafe {
            transfer::ValueTransfer::begin(source, owner, &raw const self.layout, self.input)
        };
        transfer.set_destination_binding(binding);
        transfer.set_waker((*self.waker).clone());
        self.transfer = Some(transfer);
        Ok(())
    }

    // Subscribe to channel closure only if the transfer actually parked.
    // The check and subscription share the lock with close. Registering an
    // immediately accepted write would wake its own next suspension.
    fn channel_closed(&self, pending: bool) -> bool {
        let mut inner = self.core.locked();
        self.withdraw(&mut inner);
        let closed = inner.stream_closed || inner.sink_closed || inner.sink_fault;
        if pending && !closed {
            self.park(&mut inner);
        }
        closed
    }

    /// Reserve actual space before acquiring the recipient's typed graph.
    pub(crate) fn poll(&mut self) -> i32 {
        if self.accepted {
            return 1;
        }
        if !self.reserved {
            if let Err(status) = self.reserve() {
                return status;
            }
        }
        // Every terminal edge refuses unpublished input while providers quiesce.
        if self.channel_closed(false) {
            self.cancel();
            return 2;
        }
        // SAFETY: the source and destination remain pinned by this receipt.
        match unsafe {
            self.transfer
                .as_mut()
                .expect("reserved Pipe transfer")
                .poll_prepare()
        } {
            Ok(false) => {
                if self.channel_closed(true) {
                    self.cancel();
                    return 2;
                }
                return 0;
            }
            Err(error) => {
                let owner = self
                    .core
                    .locked()
                    .typed
                    .as_ref()
                    .and_then(|s| s.owner.clone());
                self.cancel();
                if error == hew_cabi::managed::HEAP_EXCEEDED {
                    self.core.prepare_typed_close(None);
                    if let Some(owner) = owner {
                        owner.heap_exceeded();
                    }
                    return 2;
                }
                crate::channel_common::abort_elem_witness(
                    "typed Pipe write",
                    "typed transfer descriptor failed",
                );
            }
            Ok(true) => {}
        }
        if self.channel_closed(false) {
            self.cancel();
            return 2;
        }
        // The active gate linearizes this accepted send before any later close.
        // The unpublished image borrows owners until the common graph commit.
        // SAFETY: reservation pins the unchanged input and its exact layout.
        let slot = unsafe { Slot::copy_image(self.layout, self.input) };
        // SAFETY: capacity and destination acquisition are accepted; publish follows resume.
        if unsafe {
            self.transfer
                .take()
                .expect("prepared Pipe transfer")
                .commit()
        }
        .is_err()
        {
            std::process::abort();
        }
        if let Some(backing) = self.backing.take() {
            backing.commit(Arc::as_ptr(&self.core) as usize);
        }
        {
            let mut inner = self.core.locked();
            if let Some(ActorResult::Pending(_, is_error)) = inner.actor_result {
                // SAFETY: the core pins its result descriptor and this fresh
                // committed image. The generated test only loads its tag.
                if unsafe { is_error(slot.as_ptr()) } != 0 {
                    // The declared error is final even if cleanup also faults.
                    inner.actor_result = Some(ActorResult::Declared);
                }
            }
            inner.queue.push_back(QueueItem::Typed(slot));
        }
        self.accepted = true;
        self.reserved = false;
        self.core.finish_typed_activity();
        1
    }

    fn refuse(&mut self, owner: &ValueOwner) -> i32 {
        self.cancel();
        self.core.prepare_typed_close(None);
        owner.heap_exceeded();
        2
    }
}
impl Drop for TypedWrite {
    fn drop(&mut self) {
        self.cancel();
    }
}
// SAFETY: the enclosing invocation serializes polling and pins the borrowed slot.
unsafe impl Send for TypedWrite {}

/// A granted machine-state view reserves the queue head until its caller takes
/// the state. A losing or cancelled receive drops the transfer without ever
/// removing the token. The original receiver remains the heap authority.
struct WatchRead {
    core: Arc<ChannelCore>,
    transfer: Option<transfer::ValueTransfer>,
    layout: HewValueLayout,
    failure: Option<i32>,
}

impl WatchRead {
    fn poll(&mut self, waker: &Arc<OwnedWaker>) -> i32 {
        if self.transfer.is_none() {
            let mut inner = self.core.locked();
            if inner.stream_closed
                || inner.sink_fault
                || (inner.sink_closed && inner.queue.is_empty())
            {
                return 2;
            }
            let state = inner.typed.as_ref().expect("typed state pipe");
            if state.active || state.frozen.is_some() || inner.queue.is_empty() {
                inner.native_consumer = Some(NativeRegistration::Observe(
                    Arc::<OwnedWaker>::downgrade(waker),
                ));
                return 0;
            }
            let Some(QueueItem::Typed(slot)) = inner.queue.front() else {
                unreachable!()
            };
            assert_eq!(slot.layout.managed, self.layout.managed);
            let pointer = slot.as_ptr();
            let source = state.owner.clone();
            inner.typed.as_mut().expect("typed state").active = true;
            drop(inner);
            // SAFETY: the active gate pins the source slot until take or cancel.
            let mut transfer = unsafe {
                transfer::ValueTransfer::begin(
                    source,
                    current_owner(),
                    &raw const self.layout,
                    pointer,
                )
            };
            transfer.set_destination_binding(transfer::current_binding());
            transfer.set_waker((**waker).clone());
            self.transfer = Some(transfer);
        }
        // SAFETY: the gate still retains the queue head.
        match unsafe {
            self.transfer
                .as_mut()
                .expect("reserved state")
                .poll_prepare()
        } {
            Ok(ready) => i32::from(ready),
            Err(error) => {
                self.failure = Some(if error == hew_cabi::managed::HEAP_EXCEEDED {
                    crate::internal::types::HEW_TRAP_HEAP_EXCEEDED
                } else {
                    crate::internal::types::HEW_TRAP_USER_PANIC
                });
                self.cancel();
                3
            }
        }
    }

    fn cancel(&mut self) {
        if let Some(transfer) = self.transfer.take() {
            drop(transfer);
            self.core.finish_typed_activity();
        }
    }

    /// # Safety
    /// Caller won admission and supplies writable storage for the state.
    unsafe fn take(&mut self, out: *mut c_void) -> bool {
        let Some(transfer) = self.transfer.take() else {
            return false;
        };
        // SAFETY: poll acquired the destination with the source slot pinned.
        unsafe { transfer.commit() }.expect("prepared state transfer");
        let (slot, owner, old, width) = {
            let mut inner = self.core.locked();
            let state = inner.typed.as_ref().expect("typed state");
            let (owner, width) = (state.owner.clone(), state.width);
            let old =
                ChannelCore::typed_bytes(inner.queue.len(), width).expect("retained state size");
            let Some(QueueItem::Typed(slot)) = inner.queue.pop_front() else {
                unreachable!()
            };
            (slot, owner, old, width)
        };
        if let Some(owner) = owner {
            let identity = Arc::as_ptr(&self.core) as usize;
            owner
                .prepare_in_place_change(
                    ManagedStorage {
                        identity,
                        bytes: old,
                    },
                    old - width,
                )
                .expect("refund the claimed state slot")
                .commit(identity);
        }
        // SAFETY: transfer moved the initialized image into the caller's account.
        unsafe {
            core::ptr::copy_nonoverlapping(
                slot.as_ptr().cast::<u8>(),
                out.cast(),
                self.layout.size,
            );
        }
        self.core.finish_typed_activity();
        true
    }
}

impl Drop for WatchRead {
    fn drop(&mut self) {
        self.cancel();
    }
}

/// An acquired read owns one shallow slot independently of the receiving queue.
pub(crate) struct TypedRead {
    core: Arc<ChannelCore>,
    waker: Option<Arc<OwnedWaker>>,
    slot: Option<Slot>,
    owner: Option<ValueOwner>,
    watch: Option<Box<WatchRead>>,
    terminal: Option<Terminal>,
    pipe_wait: Option<crate::actor_native::wait_graph::join::Hold>,
    deadline: WaitDeadline,
    pub(crate) wait: super::actor::ReadWait,
}
impl TypedRead {
    pub(crate) fn new(core: Arc<ChannelCore>, waker: Arc<OwnedWaker>) -> Box<Self> {
        Self::unobserved(core, Some(waker))
    }
    pub(crate) fn unobserved(core: Arc<ChannelCore>, waker: Option<Arc<OwnedWaker>>) -> Box<Self> {
        Box::new(Self {
            core,
            waker,
            slot: None,
            owner: None,
            watch: None,
            terminal: None,
            pipe_wait: None,
            deadline: WaitDeadline::default(),
            wait: super::actor::ReadWait::new(std::ptr::null()),
        })
    }
    pub(crate) fn watch(
        core: Arc<ChannelCore>,
        layout: HewValueLayout,
        waker: Arc<OwnedWaker>,
    ) -> Box<Self> {
        let mut read = Self::new(Arc::clone(&core), waker);
        read.watch = Some(Box::new(WatchRead {
            core,
            layout,
            transfer: None,
            failure: None,
        }));
        read
    }
    fn failure_code(&self) -> Option<i32> {
        if Self::refused(&self.core.locked()) {
            return Some(crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED);
        }
        self.watch.as_ref().and_then(|watch| watch.failure)
    }

    fn refused(inner: &super::Inner) -> bool {
        inner.actor_result.is_none()
            && inner
                .typed
                .as_ref()
                .and_then(|s| s.producer.as_ref())
                .is_some_and(|p| p.refused)
    }
    pub(crate) fn poll(&mut self) -> i32 {
        if self
            .core
            .locked()
            .typed
            .as_ref()
            .is_some_and(|state| state.producer.is_some())
        {
            let fallback;
            let waker = if let Some(waker) = &self.waker {
                waker.as_ref()
            } else {
                fallback = crate::wake::blocking::Readiness::new().1;
                &fallback
            };
            if self.deadline.expired(&self.core, waker) {
                self.core.expire_actor_read();
            }
            self.wait.prepare(self.core.start_actor_read(waker));
            let status = self.poll_queue();
            if status != 0 || self.waker.is_none() {
                self.core
                    .end_actor_read(status == 2 || self.terminal.is_some());
            }
            return status;
        }
        self.pipe_wait = None;
        let status = self.poll_queue();
        if status == 0 && self.waker.is_some() && self.watch.is_none() {
            let inner = self.core.locked();
            if inner.sink_handles == 1 && inner.queue.is_empty() {
                if let Some(owner) = inner.typed.as_ref().and_then(|state| state.pipe_owner) {
                    let actor = crate::actor::hew_actor_self();
                    // SAFETY: the active handler pins its own actor through this poll.
                    let target =
                        unsafe { crate::lifetime::live_actors::ActorIncarnation::of(actor) };
                    if !target.is_none() {
                        self.pipe_wait =
                            Some(crate::actor_native::wait_graph::join::Hold::install(
                                target, owner, true,
                            ));
                    }
                }
            }
        }
        status
    }

    fn poll_queue(&mut self) -> i32 {
        if let Some(watch) = &mut self.watch {
            return watch.poll(self.waker.as_ref().expect("live state observer"));
        }
        if self.slot.is_some() || self.terminal.is_some() {
            return 1;
        }
        let (slot, owner, old, width) = {
            let mut inner = self.core.locked();
            let state = inner.typed.as_ref().expect("typed Pipe read");
            if state.active || state.frozen.is_some() {
                if let Some(waker) = &self.waker {
                    inner.native_consumer = Some(NativeRegistration::Observe(
                        Arc::<OwnedWaker>::downgrade(waker),
                    ));
                }
                return 0;
            }
            if inner.queue.is_empty() {
                if let Some(terminal) = inner
                    .actor_result
                    .as_mut()
                    .and_then(ActorResult::take_ready)
                {
                    self.terminal = Some(terminal);
                    return 1;
                }
                if inner.sink_fault || Self::refused(&inner) {
                    return 3;
                }
                if inner.sink_closed || inner.stream_closed {
                    return 2;
                }
                if let Some(waker) = &self.waker {
                    inner.native_consumer = Some(NativeRegistration::Observe(
                        Arc::<OwnedWaker>::downgrade(waker),
                    ));
                }
                return 0;
            }
            let old = ChannelCore::typed_bytes(inner.queue.len(), state.width)
                .expect("retained Pipe width");
            let state = inner.typed.as_mut().expect("typed Pipe read");
            state.active = true;
            let owner = state.owner.clone();
            let width = state.width;
            let Some(QueueItem::Typed(slot)) = inner.queue.pop_front() else {
                std::process::abort();
            };
            (slot, owner, old, width)
        };
        if let Some(owner) = &owner {
            owner
                .repartition_backing(
                    ManagedStorage {
                        identity: Arc::as_ptr(&self.core) as usize,
                        bytes: old,
                    },
                    &[
                        ManagedStorage {
                            identity: Arc::as_ptr(&self.core) as usize,
                            bytes: old - width,
                        },
                        ManagedStorage {
                            identity: self as *const Self as usize,
                            bytes: width,
                        },
                    ],
                )
                .expect("a Pipe read preserves its exact managed payload");
        }
        self.owner = owner;
        self.slot = Some(slot);
        self.core.finish_typed_activity();
        1
    }
    pub(crate) fn fault(&self) -> *mut crate::fault::HewFault {
        if let Some(code) = self.failure_code() {
            return crate::fault::hew_fault_new(code);
        }
        let message = if self.core.locked().sink_fault {
            self.core.fault_message()
        } else {
            "typed stream failed".to_owned()
        };
        Box::into_raw(Box::new(crate::fault::HewFault::with_message(
            crate::internal::types::HEW_TRAP_USER_PANIC,
            message,
        )))
    }

    pub(crate) fn cancel(&mut self) {
        self.pipe_wait = None;
        self.core.end_actor_read(false);
        if let Some(watch) = &mut self.watch {
            watch.cancel();
        }
        self.waker = None;
    }

    /// # Safety
    /// Output is writable storage of the exact element descriptor.
    pub(crate) unsafe fn take(&mut self, out: *mut c_void) -> bool {
        if let Some(watch) = &mut self.watch {
            // SAFETY: forwarded from this successful take.
            return unsafe { watch.take(out) };
        }
        if let Some(terminal) = self.terminal.take() {
            // SAFETY: this receipt retains the core and its code root. The
            // caller provides the exact output type of this actor pipe.
            unsafe { terminal.take(out) };
            return true;
        }
        let Some(slot) = self.slot.take() else {
            return false;
        };
        if slot.layout.size != 0 {
            // SAFETY: this receipt owns the exact image and output is disjoint writable storage.
            unsafe {
                core::ptr::copy_nonoverlapping(
                    slot.as_ptr().cast::<u8>(),
                    out.cast::<u8>(),
                    slot.layout.size,
                );
            };
        }
        if let Some(owner) = &self.owner {
            // SAFETY: the descriptor/code root stays retained by the slot.
            let width = unsafe { (*slot.layout.managed).slot_bytes };
            owner.release_backing((self as *const Self).cast(), width);
        }
        true
    }

    /// # Safety
    /// This receipt and its initialized value stay pinned for the walk.
    pub(crate) unsafe fn visit(&mut self, visitor: *const HewManagedStorageVisitor) -> i32 {
        if let Some(watch) = &mut self.watch {
            // SAFETY: the traversal retains this live visitor.
            if unsafe { (*visitor).kind } == HewManagedWalkKind::PrepareTransfer {
                watch.cancel();
            }
            return 0;
        }
        let Some(slot) = &self.slot else {
            return 0;
        };
        // SAFETY: the acquired slot retains canonical managed metadata.
        let width = unsafe { (*slot.layout.managed).slot_bytes };
        // SAFETY: the enclosing provider pins this synchronous visitor and receipt.
        match unsafe {
            ((*visitor).storage)((*visitor).context, (self as *const Self).cast(), width)
        } {
            SKIP_DESCENDANTS => return 0,
            DESCEND => {}
            error => return error,
        }
        // SAFETY: the live visitor lends the explicit transfer phase.
        if unsafe { (*visitor).kind } == HewManagedWalkKind::CommitTransfer {
            // SAFETY: only the runtime's CommitTransfer visitor reaches this branch.
            self.owner = unsafe { transfer::destination_owner(visitor) };
        }
        // SAFETY: the receipt pins its initialized image and defining layout.
        unsafe { visit_value(&slot.layout, slot.as_ptr(), visitor) }
    }

    pub(crate) fn release_begin(self: Box<Self>) -> *mut crate::release_walker::HewReleaseCursor {
        use crate::release_walker::{HewReleaseCursor, ReleaseItem};
        if self.slot.is_none() {
            return core::ptr::null_mut();
        }
        let owner = self.owner.clone();
        let ptr = Box::into_raw(self);
        // SAFETY: the cursor now uniquely owns the stable receipt and image.
        let slot = unsafe { (*ptr).slot.as_ref().expect("acquired Pipe read") };
        // SAFETY: the retained image pins canonical metadata until cursor retirement.
        let width = unsafe { (*slot.layout.managed).slot_bytes };
        let cursor = HewReleaseCursor::new(vec![
            ReleaseItem::Storage {
                owner: ptr.cast(),
                free: free_read,
            },
            ReleaseItem::ManagedBacking {
                pointer: ptr.cast(),
                bytes: width,
                free: no_free,
            },
            ReleaseItem::Value {
                slot: slot.as_ptr(),
                layout: slot.layout,
            },
        ]);
        // SAFETY: this fresh cursor remains exclusively owned before publication.
        unsafe { (*cursor).set_value_owner(owner) };
        cursor
    }
}
// SAFETY: one enclosing operation exclusively polls or transfers the receipt.
unsafe impl Send for TypedRead {}

impl ChannelCore {
    pub(crate) fn typed_owner(&self) -> Option<ValueOwner> {
        self.locked()
            .typed
            .as_ref()
            .and_then(|state| state.owner.clone())
    }

    /// Close admission, then await the one unpublished sender without holding
    /// the queue lock across provider abort, cleanup or scheduler notification.
    pub(crate) fn prepare_typed_close(&self, waker: Option<OwnedWaker>) -> bool {
        self.retire_actor_stream();
        let (ready, writers, reader, actor_stream_cancellation, notify_foreign) = {
            let mut inner = self.locked();
            inner.stream_closed = true;
            let state = inner.typed.as_mut().expect("typed Pipe close");
            let ready = !state.active && state.frozen.is_none();
            if !ready {
                if let Some(waker) = waker {
                    state.transfer_wakes.push(waker);
                }
            }
            (
                ready,
                std::mem::take(&mut inner.native_producers),
                inner.native_consumer.take(),
                inner.actor_stream_cancellation.take(),
                inner.foreign_waiters != 0,
            )
        };
        if let Some(cancellation) = actor_stream_cancellation {
            cancellation.close_reader();
        }
        Self::wake_native(writers);
        if let Some(waker) = reader.and_then(NativeRegistration::into_waker) {
            waker.wake();
        }
        if notify_foreign {
            self.cv.notify_all();
        }
        ready
    }

    /// Transfer the aggregate root and queued slots to ordinary semantic
    /// cleanup. Each aligned image remains pinned until its children finish.
    pub(crate) fn expand_typed_close(&self, pending: &mut Vec<crate::release_walker::ReleaseItem>) {
        use crate::release_walker::ReleaseItem;
        let (slots, bytes) = {
            let mut inner = self.locked();
            let state = inner.typed.as_mut().expect("typed Pipe cleanup");
            assert!(!state.active && state.frozen.is_none());
            if !state.root_live {
                return;
            }
            state.root_live = false;
            let width = state.width;
            let bytes = Self::typed_bytes(inner.queue.len(), width).expect("retained Pipe bytes");
            let slots = inner
                .queue
                .drain(..)
                .map(|item| match item {
                    QueueItem::Typed(slot) => slot,
                    QueueItem::Content(_) => std::process::abort(),
                })
                .collect::<Vec<_>>();
            (slots, bytes)
        };
        let slots = Box::into_raw(Box::new(slots));
        pending.push(ReleaseItem::Storage {
            owner: slots.cast(),
            free: free_slots,
        });
        pending.push(ReleaseItem::ManagedBacking {
            pointer: (self as *const Self).cast_mut().cast(),
            bytes,
            free: no_free,
        });
        // SAFETY: the cursor retains this vector unchanged until all values close.
        for slot in unsafe { &*slots }.iter().rev() {
            pending.push(ReleaseItem::Value {
                slot: slot.as_ptr(),
                layout: slot.layout,
            });
        }
    }

    pub(crate) fn close_typed_sync(&self) {
        use crate::release_walker::HewReleaseCursor;
        let request = self.take_actor_request();
        if !self.prepare_typed_close(None) {
            crate::channel_common::abort_elem_witness(
                "typed Pipe close",
                "synchronous close cannot drain an active provider",
            );
        }
        let mut pending = Vec::new();
        self.expand_typed_close(&mut pending);
        let cursor = HewReleaseCursor::new(pending);
        // SAFETY: the queue's current account and pinned images move to this cursor.
        unsafe {
            (*cursor).set_value_owner(self.typed_owner());
            crate::release_walker::hew_release_sync(HewReleaseCursor::join([request, cursor]));
        }
    }

    /// Content adapters retain their established byte-oriented contract; only
    /// this explicit host boundary encodes a raw typed Pipe element.
    pub(crate) fn typed_content_recv(self: &Arc<Self>, blocking: bool) -> Option<Vec<u8>> {
        let mut read = TypedRead::unobserved(self.clone(), None);
        loop {
            match read.poll() {
                1 => break,
                0 if blocking => {
                    let mut guard = self.locked();
                    let state = guard.typed.as_ref().expect("typed content read");
                    if !state.active
                        && state.frozen.is_none()
                        && (!guard.queue.is_empty()
                            || guard.sink_closed
                            || guard.stream_closed
                            || guard.sink_fault)
                    {
                        continue;
                    }
                    // Register under the publication predicate lock, before wait releases it.
                    guard.foreign_waiters += 1;
                    #[cfg(test)]
                    self.rendezvous_before_wait();
                    let (mut guard, _) = self
                        .cv
                        .wait_timeout(guard, std::time::Duration::from_millis(10))
                        .unwrap_or_else(std::sync::PoisonError::into_inner);
                    guard.foreign_waiters -= 1;
                }
                0 | 2 => return None,
                3 => panic!("{}", self.fault_message()),
                _ => unreachable!(),
            }
        }
        if let Some(terminal) = read.terminal.take() {
            let slot = self.content_slot();
            // SAFETY: this fresh aligned slot has the pipe's exact result layout.
            unsafe { terminal.take(slot.as_ptr()) };
            read.slot = Some(slot);
        }
        let slot = read.slot.as_ref().expect("received typed image");
        // SAFETY: encoding borrows the exact live value; its original typed
        // ownership then follows the ordinary receiving cleanup recipe.
        let content = unsafe {
            crate::channel_common::encode_elem_envelope(
                slot.as_ptr(),
                &slot.layout,
                "typed Pipe content adapter",
            )
        };
        // SAFETY: this synchronous foreign adapter owns the acquired receipt and selected recipe.
        unsafe { crate::release_walker::hew_release_sync(read.release_begin()) };
        Some(content)
    }
}

impl ChannelCore {
    fn content_slot(&self) -> Slot {
        let layout = self
            .locked()
            .elem_layout
            .expect("typed Pipe element layout");
        let zero = vec![0_u8; layout.size];
        // SAFETY: the caller initializes the representation before publication.
        unsafe { Slot::copy_image(layout, zero.as_ptr().cast()) }
    }

    /// Legacy foreign content writers create a typed image only at this
    /// explicit boundary. Generated source uses the borrowing checked writer.
    pub(crate) fn typed_content_send(self: &Arc<Self>, content: &[u8]) {
        unsafe extern "C" fn no_op(_: *mut c_void) {}
        if current_owner().is_some() {
            crate::channel_common::abort_elem_witness(
                "typed Pipe content writer",
                "a bounded invocation requires the checked typed operation",
            );
        }
        let slot = self.content_slot();
        let layout = slot.layout;
        // SAFETY: decode initializes fresh aligned storage of this exact descriptor.
        if unsafe {
            crate::channel_common::decode_elem_envelope(
                Some(content.to_vec()),
                slot.as_ptr(),
                &layout,
                "typed Pipe content writer",
            )
        } != 1
        {
            return;
        }
        // SAFETY: these static no-op callbacks never dereference the null context.
        let waker = Arc::new(unsafe {
            OwnedWaker::retain(&crate::wake::HewWaker {
                context: core::ptr::null_mut(),
                wake: no_op,
                retain: no_op,
                release: no_op,
            })
        });
        // SAFETY: this synchronous frame retains its fresh image until terminal completion.
        let mut write = unsafe {
            TypedWrite::new(
                self.clone(),
                slot.as_ptr(),
                layout,
                core::ptr::null(),
                waker,
            )
        };
        loop {
            match write.poll() {
                1 => return,
                0 => {
                    let mut guard = self.locked();
                    let state = guard.typed.as_ref().expect("typed content write");
                    if guard.sink_closed
                        || guard.stream_closed
                        || guard.sink_fault
                        || (!state.active
                            && state.frozen.is_none()
                            && guard.queue.len() < guard.capacity)
                    {
                        continue;
                    }
                    // Register under the publication predicate lock, before wait releases it.
                    guard.foreign_waiters += 1;
                    #[cfg(test)]
                    self.rendezvous_before_wait();
                    let (mut guard, _) = self
                        .cv
                        .wait_timeout(guard, std::time::Duration::from_millis(10))
                        .unwrap_or_else(std::sync::PoisonError::into_inner);
                    guard.foreign_waiters -= 1;
                }
                2 => {
                    // SAFETY: no semantic transfer occurred; the foreign-created image
                    // still owns its children independently of the receiver.
                    unsafe {
                        crate::release_walker::hew_release_sync(
                            crate::release_walker::HewReleaseCursor::detached(
                                slot.as_ptr(),
                                layout,
                            ),
                        );
                    };
                    return;
                }
                _ => unreachable!(),
            }
        }
    }
}

unsafe fn no_free(_: *mut c_void) {}
unsafe fn free_read(owner: *mut c_void) {
    // SAFETY: the consuming cursor drained all typed children before retiring this unique Box.
    unsafe { drop(Box::from_raw(owner.cast::<TypedRead>())) };
}
unsafe fn free_slots(owner: *mut c_void) {
    // SAFETY: the consuming cursor retained this exact Box until every slot closed.
    unsafe { drop(Box::from_raw(owner.cast::<Vec<Slot>>())) };
}

#[cfg(test)]
#[allow(
    clippy::undocumented_unsafe_blocks,
    reason = "Each fixture owns its fresh typed slots, descriptors and protocol lifetimes."
)]
mod tests {
    use super::*;
    use crate::owned_value_budget::with_value_owner;
    use hew_cabi::managed::HewManagedValueDescriptor;
    use hew_cabi::vec::HewTypeOwnershipKind;

    static PLAIN: HewManagedValueDescriptor = HewManagedValueDescriptor {
        slot_bytes: 8,
        visit: None,
    };
    static STRING: HewManagedValueDescriptor = HewManagedValueDescriptor {
        slot_bytes: 8,
        visit: Some(crate::owned_value_budget::visit::hew_managed_visit_string),
    };
    unsafe extern "C-unwind" fn drop_string(slot: *mut c_void) {
        // A queue's shallow payload stays charged through child cleanup.
        let owner = current_owner().expect("typed cleanup owner");
        assert!(owner.live_bytes() >= 8 + 6);
        unsafe {
            crate::string::hew_string_drop_managed(
                *slot.cast::<*mut hew_cabi::string::HewString>(),
            );
        };
    }
    fn layout(string: bool) -> HewValueLayout {
        HewValueLayout {
            code_owner: core::ptr::null(),
            managed: if string {
                &raw const STRING
            } else {
                &raw const PLAIN
            },
            release_start: None,
            size: 8,
            align: 8,
            ownership_kind: if string {
                HewTypeOwnershipKind::String
            } else {
                HewTypeOwnershipKind::Plain
            },
            release_flags: 0,
            clone_fn: None,
            drop_fn: string.then_some(drop_string),
        }
    }
    fn waker() -> Arc<OwnedWaker> {
        unsafe extern "C" fn no_op(_: *mut c_void) {}
        Arc::new(unsafe {
            OwnedWaker::retain(&crate::wake::HewWaker {
                context: core::ptr::null_mut(),
                wake: no_op,
                retain: no_op,
                release: no_op,
            })
        })
    }
    fn core(owner: &ValueOwner, capacity: usize, layout: HewValueLayout) -> Arc<ChannelCore> {
        with_value_owner(&Some(owner.clone()), || unsafe {
            ChannelCore::new_typed(capacity, layout)
        })
    }
    fn send(core: Arc<ChannelCore>, value: *mut c_void, layout: HewValueLayout) -> Box<TypedWrite> {
        unsafe { TypedWrite::new(core, value, layout, core::ptr::null(), waker()) }
    }

    fn observed_send(
        core: &Arc<ChannelCore>,
        input: *mut c_void,
        layout: HewValueLayout,
    ) -> (Box<TypedWrite>, Arc<crate::wake::blocking::Readiness>) {
        let (ready, waker) = crate::wake::blocking::Readiness::new();
        let write = unsafe {
            TypedWrite::new(
                core.clone(),
                input,
                layout,
                core::ptr::null(),
                Arc::new(waker),
            )
        };
        (write, ready)
    }

    #[test]
    fn expired_actor_read_delivers_one_timeout_before_eof() {
        unsafe extern "C" fn write_status(
            out: *mut c_void,
            status: i32,
            _: *const c_void,
            _: *const c_void,
        ) {
            // SAFETY: the test supplies a writable i64 output slot.
            unsafe { out.cast::<i64>().write(i64::from(status)) };
        }
        unsafe extern "C" fn no_error(_: *const c_void) -> i32 {
            0
        }
        // SAFETY: the plain layout uses a static descriptor and no callbacks.
        let core = unsafe { ChannelCore::new_typed(1, layout(false)) };
        let observer = waker();
        let mut deadline = WaitDeadline::default();
        let _context = crate::execution_context::TestExecutionContext::install(
            crate::execution_context::HewExecutionContext {
                request_deadline: crate::request_deadline::RequestDeadline::from_raw(0),
                ..Default::default()
            },
        );
        assert!(!deadline.expired(&core, &observer), "ordinary pipe");
        core.locked().actor_result = Some(ActorResult::Pending(write_status, no_error));
        assert!(deadline.expired(&core, &observer));
        assert_eq!(
            core.poll_recv_ready(&observer),
            0,
            "observation is not a read"
        );
        core.expire_actor_read();
        assert_eq!(core.poll_recv_ready(&observer), 1);
        let mut read = TypedRead::new(core.clone(), observer.clone());
        assert_eq!(read.poll(), 1);
        assert_eq!(read.poll(), 1);
        let mut outcome = 0_i64;
        // SAFETY: the registered status writer initializes this i64 exactly once.
        assert!(unsafe { read.take((&raw mut outcome).cast()) });
        assert_eq!(
            outcome,
            i64::from(crate::internal::types::AskError::Timeout as i32)
        );
        // A late cleanup fault cannot reopen the terminal result slot.
        core.fault_close(7);
        assert_eq!(core.poll_recv_ready(&observer), 2);
        assert_eq!(read.poll(), 2);
        core.close_typed_sync();
    }

    #[test]
    fn accepted_writes_wake_blocked_peers_but_not_their_own_next_wait() {
        let layout = layout(false);
        let core = unsafe { ChannelCore::new_typed(1, layout) };
        let mut value = 41_i64;
        let (mut write, ready) = observed_send(&core, (&raw mut value).cast(), layout);
        assert_eq!(write.poll(), 1);
        assert!(!ready.take_ready(), "an admitted write woke its own turn");

        let mut second = 42_i64;
        let (mut blocked, waiting) = observed_send(&core, (&raw mut second).cast(), layout);
        assert_eq!(blocked.poll(), 0);
        assert_eq!(blocked.poll(), 0);
        assert_eq!(core.locked().native_producers.len(), 1);
        assert!(!waiting.take_ready());

        let mut third = 43_i64;
        let (mut cancelled, retired) = observed_send(&core, (&raw mut third).cast(), layout);
        assert_eq!(cancelled.poll(), 0);
        cancelled.cancel();
        assert_eq!(
            core.typed_content_recv(false),
            Some(41_i64.to_ne_bytes().to_vec())
        );
        assert!(waiting.take_ready(), "making space must wake the writer");
        assert!(
            !retired.take_ready(),
            "a cancelled write was still registered"
        );
        assert_eq!(blocked.poll(), 1);
        assert!(!waiting.take_ready(), "a resumed writer woke itself");
        assert_eq!(
            core.typed_content_recv(false),
            Some(42_i64.to_ne_bytes().to_vec())
        );
        core.close_typed_sync();
    }

    #[test]
    fn foreign_typed_receive_registers_and_retires_under_publication_lock() {
        use std::sync::Barrier;
        let metadata = hew_cabi::managed::HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: None,
        };
        let layout = HewValueLayout {
            size: 8,
            align: 8,
            ownership_kind: hew_cabi::value::HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: core::ptr::null(),
            managed: &raw const metadata,
        };
        // SAFETY: the descriptor and metadata outlive the scoped foreign reader and queue.
        let core = unsafe { ChannelCore::new_typed(1, layout) };
        let rendezvous = Arc::new(Barrier::new(2));
        *core.wait_probe.lock().unwrap() = Some(rendezvous.clone());
        std::thread::scope(|scope| {
            let reader = scope.spawn(|| core.typed_content_recv(true));
            rendezvous.wait();
            // The reader holds the predicate lock until its condvar wait.
            assert_eq!(core.locked().foreign_waiters, 1);
            core.typed_content_send(&41_i64.to_ne_bytes());
            assert_eq!(reader.join().unwrap(), Some(41_i64.to_ne_bytes().to_vec()));
        });
        assert_eq!(core.locked().foreign_waiters, 0);
        core.close_typed_sync();
    }

    #[test]
    fn typed_pipe_preserves_string_identity_and_receiver_charge_through_cleanup() {
        let source = ValueOwner::new(Some(6));
        let receiver = ValueOwner::new(Some(14));
        let layout = layout(true);
        let core = core(&receiver, 1, layout);
        let mut value = hew_cabi::string::string_from_str("retain");
        unsafe {
            source
                .acquire_value(&layout, (&raw const value).cast())
                .unwrap()
                .commit();
        };
        let mut write = send(core.clone(), (&raw mut value).cast(), layout);
        assert_eq!(with_value_owner(&Some(source.clone()), || write.poll()), 1);
        assert_eq!(source.live_bytes(), 0);
        assert_eq!(receiver.live_bytes(), 14);
        let inner = core.locked();
        let Some(QueueItem::Typed(slot)) = inner.queue.front() else {
            panic!("typed value");
        };
        assert_eq!(
            unsafe { *slot.as_ptr().cast::<*mut hew_cabi::string::HewString>() },
            value
        );
        drop(inner);
        core.close_typed_sync();
        assert_eq!(receiver.live_bytes(), 0);
    }

    #[test]
    fn typed_read_repartitions_at_limit_and_take_refunds_only_shallow_slot() {
        let owner = ValueOwner::new(Some(8));
        let layout = layout(false);
        let core = core(&owner, 1, layout);
        let mut value = 41_i64;
        assert_eq!(
            with_value_owner(&Some(owner.clone()), || send(
                core.clone(),
                (&raw mut value).cast(),
                layout
            )
            .poll()),
            1
        );
        let mut second = send(core.clone(), (&raw mut value).cast(), layout);
        assert_eq!(with_value_owner(&Some(owner.clone()), || second.poll()), 0);
        assert!(!core.locked().stream_closed);
        let mut read = TypedRead::new(core.clone(), waker());
        assert_eq!(read.poll(), 1);
        assert_eq!(owner.live_bytes(), 8);
        let mut out = 0_i64;
        assert!(unsafe { read.take((&raw mut out).cast()) });
        assert_eq!(out, 41);
        assert_eq!(owner.live_bytes(), 0);
        assert_eq!(with_value_owner(&Some(owner.clone()), || second.poll()), 1);
        core.close_typed_sync();
        assert_eq!(owner.live_bytes(), 0);
    }

    #[test]
    fn typed_pipe_refusal_preserves_source_and_closes_recipient_admission() {
        let receiver = ValueOwner::new(Some(13));
        let source = ValueOwner::new(Some(6));
        let layout = layout(true);
        let core = core(&receiver, 1, layout);
        let mut value = hew_cabi::string::string_from_str("retain");
        unsafe {
            source
                .acquire_value(&layout, (&raw const value).cast())
                .unwrap()
                .commit();
        };
        assert_eq!(
            with_value_owner(&Some(source.clone()), || send(
                core.clone(),
                (&raw mut value).cast(),
                layout
            )
            .poll()),
            2
        );
        assert_eq!(source.live_bytes(), 6);
        assert_eq!(receiver.live_bytes(), 0);
        assert!(core.locked().stream_closed);
        assert_eq!(
            unsafe { hew_cabi::string::string_as_bytes(value) },
            b"retain"
        );
        with_value_owner(&Some(source.clone()), || unsafe {
            crate::string::hew_string_drop_managed(value);
        });
        core.close_typed_sync();
        assert_eq!(source.live_bytes(), 0);
    }

    unsafe extern "C-unwind" fn drop_bytes(slot: *mut c_void) {
        unsafe {
            crate::bytes::hew_bytes_drop_managed((*slot.cast::<crate::bytes::BytesTriple>()).ptr);
        };
    }
    #[test]
    fn typed_bytes_slice_keeps_original_backing_and_uses_canonical_handle_width() {
        static BYTES: HewManagedValueDescriptor = HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: Some(crate::owned_value_budget::visit::hew_managed_visit_bytes),
        };
        let layout = HewValueLayout {
            code_owner: core::ptr::null(),
            managed: &raw const BYTES,
            release_start: None,
            size: size_of::<crate::bytes::BytesTriple>(),
            align: align_of::<crate::bytes::BytesTriple>(),
            ownership_kind: HewTypeOwnershipKind::Bytes,
            release_flags: 0,
            clone_fn: None,
            drop_fn: Some(drop_bytes),
        };
        let source = ValueOwner::new(Some(32));
        let receiver = ValueOwner::new(Some(40));
        let core = core(&receiver, 1, layout);
        let full = unsafe {
            crate::bytes::hew_bytes_from_static(b"0123456789abcdef0123456789abcdef".as_ptr(), 32)
        };
        let mut slice =
            unsafe { crate::bytes::hew_bytes_slice(full.ptr, full.offset, full.len, 0, 1) };
        for slot in [(&raw const full).cast(), (&raw const slice).cast()] {
            unsafe { source.acquire_value(&layout, slot).unwrap().commit() };
        }
        let mut write = send(core.clone(), (&raw mut slice).cast(), layout);
        assert_eq!(with_value_owner(&Some(source.clone()), || write.poll()), 1);
        assert_eq!(
            source.live_bytes(),
            32,
            "the sender still owns its distinct original alias"
        );
        assert_eq!(
            receiver.live_bytes(),
            40,
            "canonical handle8 plus full retained backing32"
        );
        let mut read = TypedRead::new(core.clone(), waker());
        assert_eq!(read.poll(), 1);
        let mut out = crate::bytes::BytesTriple {
            ptr: core::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
        assert!(unsafe { read.take((&raw mut out).cast()) });
        assert_eq!(out.ptr, full.ptr);
        assert_eq!(out.len, 1);
        assert_eq!(receiver.live_bytes(), 32);
        with_value_owner(&Some(receiver.clone()), || unsafe {
            crate::bytes::hew_bytes_drop_managed(out.ptr);
        });
        assert_eq!(receiver.live_bytes(), 0);
        assert_eq!(unsafe { *full.ptr }, b'0');
        with_value_owner(&Some(source.clone()), || unsafe {
            crate::bytes::hew_bytes_drop_managed(full.ptr);
        });
        core.close_typed_sync();
        assert_eq!(source.live_bytes(), 0);
    }

    unsafe extern "C" fn visit_stream(
        slot: *const c_void,
        visitor: *const HewManagedStorageVisitor,
    ) -> i32 {
        unsafe { (&**slot.cast::<*const ChannelCore>()).visit_typed(visitor) }
    }
    #[derive(Clone, Copy)]
    enum TerminalEdge {
        ReaderClosed,
        SinkClosed,
        ProducerFault,
    }
    impl TerminalEdge {
        fn publish(self, core: &ChannelCore) {
            match self {
                Self::ReaderClosed => {
                    core.prepare_typed_close(None);
                }
                Self::SinkClosed => core.close_sink(),
                Self::ProducerFault => core.fault_close(73),
            }
        }
    }
    struct ProtocolProbe {
        core: Arc<ChannelCore>,
        ready: bool,
        terminal_on_prepare: Option<TerminalEdge>,
        terminal_on_commit: Option<TerminalEdge>,
        aborted: Arc<std::sync::atomic::AtomicBool>,
        resumed: Arc<std::sync::atomic::AtomicBool>,
    }
    unsafe extern "C" fn visit_probe(
        slot: *const c_void,
        visitor: *const HewManagedStorageVisitor,
    ) -> i32 {
        use std::sync::atomic::Ordering;
        let probe = unsafe { &**slot.cast::<*mut ProtocolProbe>() };
        let identity = (probe as *const ProtocolProbe).cast();
        match unsafe { ((*visitor).storage)((*visitor).context, identity, 0) } {
            SKIP_DESCENDANTS => return 0,
            DESCEND => {}
            error => return error,
        }
        match unsafe { (*visitor).kind } {
            HewManagedWalkKind::PrepareTransfer => {
                if let Some(edge) = probe.terminal_on_prepare {
                    edge.publish(&probe.core);
                }
                if probe.ready {
                    0
                } else {
                    TRANSFER_PENDING
                }
            }
            HewManagedWalkKind::CommitTransfer => {
                if let Some(edge) = probe.terminal_on_commit {
                    edge.publish(&probe.core);
                }
                0
            }
            HewManagedWalkKind::ResumeTransfer => {
                assert!(
                    probe.core.locked().queue.is_empty(),
                    "resume precedes publication"
                );
                probe.resumed.store(true, Ordering::SeqCst);
                0
            }
            HewManagedWalkKind::AbortTransfer => {
                probe.aborted.store(true, Ordering::SeqCst);
                0
            }
            _ => 0,
        }
    }
    unsafe extern "C-unwind" fn drop_probe(slot: *mut c_void) {
        let probe = unsafe { *slot.cast::<*mut ProtocolProbe>() };
        if let Some(owner) = current_owner() {
            owner.release_backing(probe.cast(), 0);
        }
        unsafe { drop(Box::from_raw(probe)) };
    }
    fn probe_layout() -> HewValueLayout {
        static PROBE: HewManagedValueDescriptor = HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: Some(visit_probe),
        };
        let mut layout = layout(false);
        layout.managed = &raw const PROBE;
        layout.drop_fn = Some(drop_probe);
        layout.ownership_kind = HewTypeOwnershipKind::LayoutManaged;
        layout
    }
    fn probe(core: Arc<ChannelCore>, ready: bool, close_on_commit: bool) -> *mut ProtocolProbe {
        Box::into_raw(Box::new(ProtocolProbe {
            core,
            ready,
            terminal_on_prepare: None,
            terminal_on_commit: close_on_commit.then_some(TerminalEdge::ReaderClosed),
            aborted: Arc::default(),
            resumed: Arc::default(),
        }))
    }

    #[test]
    fn receiver_close_aborts_unpublished_pending_provider_and_reserved_capacity() {
        use std::sync::atomic::Ordering;
        let source = ValueOwner::new(Some(0));
        let receiver = ValueOwner::new(Some(8));
        let layout = probe_layout();
        let core = core(&receiver, 1, layout);
        let mut value = probe(core.clone(), false, false);
        let aborted = unsafe { (*value).aborted.clone() };
        unsafe {
            source
                .acquire_value(&layout, (&raw const value).cast())
                .unwrap()
                .commit();
        };
        let (mut write, waiting) = observed_send(&core, (&raw mut value).cast(), layout);
        assert_eq!(with_value_owner(&Some(source.clone()), || write.poll()), 0);
        assert!(core.locked().queue.is_empty());
        assert!(!waiting.take_ready());
        assert!(!core.prepare_typed_close(Some((*waker()).clone())));
        assert!(waiting.take_ready(), "closing must wake a pending transfer");
        assert_eq!(write.poll(), 2);
        assert!(aborted.load(Ordering::SeqCst));
        assert!(core.prepare_typed_close(None));
        // The rolled-back reservation leaves all eight bytes available.
        let reservation = receiver
            .acquire(&[ManagedStorage {
                identity: 123,
                bytes: 8,
            }])
            .unwrap();
        drop(reservation);
        with_value_owner(&Some(source), || unsafe {
            drop_probe((&raw mut value).cast());
        });
        core.close_typed_sync();
        assert_eq!(receiver.live_bytes(), 0);
    }

    #[test]
    fn producer_fault_aborts_unpublished_pending_provider_and_releases_reader() {
        use std::sync::atomic::Ordering;
        let source = ValueOwner::new(Some(0));
        let receiver = ValueOwner::new(Some(8));
        let layout = probe_layout();
        let core = core(&receiver, 1, layout);
        let mut value = probe(core.clone(), false, false);
        let aborted = unsafe { (*value).aborted.clone() };
        unsafe {
            source
                .acquire_value(&layout, (&raw const value).cast())
                .unwrap()
                .commit();
        }
        let mut write = send(core.clone(), (&raw mut value).cast(), layout);
        assert_eq!(with_value_owner(&Some(source.clone()), || write.poll()), 0);
        core.fault_close(73);
        let status = write.poll();
        let read_status = TypedRead::new(core.clone(), waker()).poll();
        let was_aborted = aborted.load(Ordering::SeqCst);
        // Clean the fixture even when exercising the broken implementation.
        write.cancel();
        with_value_owner(&Some(source.clone()), || unsafe {
            drop_probe((&raw mut value).cast());
        });
        core.close_typed_sync();
        assert_eq!(source.live_bytes(), 0);
        assert_eq!(receiver.live_bytes(), 0);
        assert_eq!(status, 2, "producer fault must refuse unpublished input");
        assert!(
            was_aborted,
            "producer fault must abort provider acquisition"
        );
        assert_eq!(read_status, 3, "reader must observe the producer fault");
    }

    #[test]
    fn terminal_edges_during_prepare_refuse_input_and_return_capacity() {
        use std::sync::atomic::Ordering;
        for edge in [
            TerminalEdge::ReaderClosed,
            TerminalEdge::SinkClosed,
            TerminalEdge::ProducerFault,
        ] {
            let source = ValueOwner::new(Some(0));
            let receiver = ValueOwner::new(Some(8));
            let layout = probe_layout();
            let core = core(&receiver, 1, layout);
            let mut value = probe(core.clone(), false, false);
            let aborted = unsafe { (*value).aborted.clone() };
            unsafe {
                source
                    .acquire_value(&layout, (&raw const value).cast())
                    .unwrap()
                    .commit();
            }
            let mut write = send(core.clone(), (&raw mut value).cast(), layout);
            assert_eq!(with_value_owner(&Some(source.clone()), || write.poll()), 0);
            unsafe {
                (*value).ready = true;
                (*value).terminal_on_prepare = Some(edge);
            }
            assert_eq!(write.poll(), 2);
            assert!(aborted.load(Ordering::SeqCst));
            assert!(core.locked().queue.is_empty());
            let expected = if matches!(edge, TerminalEdge::ProducerFault) {
                3
            } else {
                2
            };
            assert_eq!(TypedRead::new(core.clone(), waker()).poll(), expected);
            let reservation = receiver
                .acquire(&[ManagedStorage {
                    identity: 123,
                    bytes: 8,
                }])
                .unwrap();
            drop(reservation);
            with_value_owner(&Some(source.clone()), || unsafe {
                drop_probe((&raw mut value).cast());
            });
            core.close_typed_sync();
            assert_eq!(source.live_bytes(), 0);
            assert_eq!(receiver.live_bytes(), 0);
        }
    }

    #[test]
    fn producer_fault_during_commit_preserves_accepted_item_before_fault() {
        use std::sync::atomic::Ordering;
        let source = ValueOwner::new(Some(0));
        let receiver = ValueOwner::new(Some(8));
        let layout = probe_layout();
        let core = core(&receiver, 1, layout);
        let mut value = probe(core.clone(), true, false);
        let resumed = unsafe { (*value).resumed.clone() };
        unsafe {
            (*value).terminal_on_commit = Some(TerminalEdge::ProducerFault);
            source
                .acquire_value(&layout, (&raw const value).cast())
                .unwrap()
                .commit();
        }
        let mut write = send(core.clone(), (&raw mut value).cast(), layout);
        assert_eq!(with_value_owner(&Some(source.clone()), || write.poll()), 1);
        assert!(resumed.load(Ordering::SeqCst));
        let mut read = TypedRead::new(core.clone(), waker());
        assert_eq!(read.poll(), 1);
        let mut output = core::ptr::null_mut::<ProtocolProbe>();
        unsafe {
            assert!(read.take((&raw mut output).cast()));
        }
        assert_eq!(output, value);
        with_value_owner(&Some(receiver.clone()), || unsafe {
            drop_probe((&raw mut output).cast());
        });
        assert_eq!(TypedRead::new(core.clone(), waker()).poll(), 3);
        core.close_typed_sync();
        assert_eq!(source.live_bytes(), 0);
        assert_eq!(receiver.live_bytes(), 0);
    }

    #[test]
    fn late_close_drains_only_after_graph_commit_and_final_resume() {
        use std::sync::atomic::Ordering;
        let source = ValueOwner::new(Some(0));
        let receiver = ValueOwner::new(Some(8));
        let layout = probe_layout();
        let core = core(&receiver, 1, layout);
        let mut value = probe(core.clone(), true, true);
        let resumed = unsafe { (*value).resumed.clone() };
        let aborted = unsafe { (*value).aborted.clone() };
        unsafe {
            source
                .acquire_value(&layout, (&raw const value).cast())
                .unwrap()
                .commit();
        };
        let mut write = send(core.clone(), (&raw mut value).cast(), layout);
        assert_eq!(with_value_owner(&Some(source.clone()), || write.poll()), 1);
        assert!(resumed.load(Ordering::SeqCst));
        assert!(!aborted.load(Ordering::SeqCst));
        assert_eq!(core.locked().queue.len(), 1);
        assert_eq!(receiver.live_bytes(), 8);
        assert!(core.prepare_typed_close(None));
        core.close_typed_sync();
        assert_eq!(receiver.live_bytes(), 0);
    }

    static STREAM: HewManagedValueDescriptor = HewManagedValueDescriptor {
        slot_bytes: 8,
        visit: Some(visit_stream),
    };
    #[test]
    fn typed_stream_transfer_adopts_queued_graph_without_sink_membership() {
        let source = ValueOwner::new(Some(14));
        let receiver = ValueOwner::new(Some(14));
        let element = layout(true);
        let core = core(&source, 1, element);
        let mut value = hew_cabi::string::string_from_str("retain");
        unsafe {
            source
                .acquire_value(&element, (&raw const value).cast())
                .unwrap()
                .commit();
        };
        assert_eq!(
            with_value_owner(&Some(source.clone()), || send(
                core.clone(),
                (&raw mut value).cast(),
                element
            )
            .poll()),
            1
        );
        let stream = Arc::as_ptr(&core);
        let mut descriptor = layout(false);
        descriptor.managed = &raw const STREAM;
        let transfer = unsafe {
            transfer::ValueTransfer::prepare(
                Some(source.clone()),
                Some(receiver.clone()),
                &raw const descriptor,
                (&raw const stream).cast(),
            )
        }
        .unwrap();
        unsafe { transfer.commit() }.unwrap();
        assert_eq!(source.live_bytes(), 0);
        assert_eq!(receiver.live_bytes(), 14);
        core.close_typed_sync();
        assert_eq!(receiver.live_bytes(), 0);
    }

    fn stream_layout() -> HewValueLayout {
        HewValueLayout {
            managed: &raw const STREAM,
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            ..layout(false)
        }
    }
    /// The new hold a move takes before it ends the old one.
    fn hold(owner: &ValueOwner, core: &Arc<ChannelCore>) {
        let slot = Arc::as_ptr(core);
        // SAFETY: the slot names the live channel for the whole walk.
        unsafe { owner.acquire_value(&stream_layout(), (&raw const slot).cast()) }
            .unwrap()
            .commit();
    }
    fn end_hold(owner: &ValueOwner, core: &Arc<ChannelCore>) {
        let slot = Arc::as_ptr(core);
        // SAFETY: as in `hold`.
        unsafe { owner.release_value(&stream_layout(), (&raw const slot).cast()) }.unwrap();
    }
    fn write(core: &Arc<ChannelCore>, layout: HewValueLayout) -> i32 {
        let mut value = 7_i64;
        with_value_owner(&Some(ValueOwner::new(Some(64))), || {
            send(core.clone(), (&raw mut value).cast(), layout).poll()
        })
    }

    thread_local! {
        static MOVE_DURING: std::cell::RefCell<
            Option<(ValueOwner, Arc<ChannelCore>, HewManagedWalkKind)>,
        > = const { std::cell::RefCell::new(None) };
    }
    /// Payload walk of a write, which runs between its reservation and commit.
    unsafe extern "C" fn move_the_stream(
        _: *const c_void,
        visitor: *const HewManagedStorageVisitor,
    ) -> i32 {
        // SAFETY: the runtime lends a live visitor.
        let kind = unsafe { (*visitor).kind };
        let due = MOVE_DURING.with_borrow_mut(|pending| {
            pending
                .take_if(|(_, _, during)| *during == kind)
                .map(|(owner, core, _)| (owner, core))
        });
        if let Some((owner, core)) = due {
            hold(&owner, &core);
        }
        0
    }
    static MOVING: HewManagedValueDescriptor = HewManagedValueDescriptor {
        slot_bytes: 8,
        visit: Some(move_the_stream),
    };

    #[test]
    fn a_stream_may_move_while_a_write_waits_to_commit() {
        let payload = || HewValueLayout {
            managed: &raw const MOVING,
            ..layout(false)
        };
        for kind in [
            HewManagedWalkKind::PrepareTransfer,
            HewManagedWalkKind::ResumeTransfer,
        ] {
            for queued in [0, 3] {
                let owner = ValueOwner::new(Some(1024));
                let core = core(&owner, 16, payload());
                for _ in 0..queued {
                    assert_eq!(write(&core, payload()), 1);
                }
                MOVE_DURING.set(Some((owner.clone(), core.clone(), kind)));
                assert_eq!(write(&core, payload()), 1);
                assert!(MOVE_DURING.take().is_none(), "the write walks its payload");
                assert_eq!(owner.live_bytes(), 8 * (queued + 1));
                end_hold(&owner, &core);
                assert_eq!(owner.live_bytes(), 8 * (queued + 1));
                let mut read = TypedRead::new(core.clone(), waker());
                assert_eq!(read.poll(), 1);
                let mut out = 0_i64;
                // SAFETY: the read was admitted and the slot is an `i64`.
                assert!(unsafe { read.take((&raw mut out).cast()) });
                assert_eq!((out, owner.live_bytes()), (7, 8 * queued));
                with_value_owner(&Some(owner.clone()), || core.close_typed_sync());
                assert_eq!(owner.live_bytes(), 0);
            }
        }
    }

    #[test]
    fn a_stream_may_move_before_a_committed_write_is_queued() {
        let owner = ValueOwner::new(Some(1024));
        let core = core(&owner, 16, layout(false));
        let identity = Arc::as_ptr(&core) as usize;
        let empty = ManagedStorage { identity, bytes: 0 };
        owner
            .prepare_in_place_change(empty, 8)
            .unwrap()
            .commit(identity);
        // Every walk still reads an empty queue.
        for _ in 0..2 {
            hold(&owner, &core);
            assert_eq!(owner.live_bytes(), 8);
            end_hold(&owner, &core);
            assert_eq!(owner.live_bytes(), 8);
        }
        with_value_owner(&Some(owner.clone()), || core.close_typed_sync());
        assert_eq!(owner.live_bytes(), 0);
    }

    #[test]
    fn a_write_during_a_move_needs_room_for_its_own_value_only() {
        let owner = ValueOwner::new(Some(64));
        let core = core(&owner, 16, layout(false));
        for _ in 0..5 {
            assert_eq!(write(&core, layout(false)), 1);
        }
        hold(&owner, &core);
        assert_eq!(write(&core, layout(false)), 1);
        assert_eq!(owner.live_bytes(), 48);
        end_hold(&owner, &core);
        with_value_owner(&Some(owner.clone()), || core.close_typed_sync());
        assert_eq!(owner.live_bytes(), 0);
    }
}
