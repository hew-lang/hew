//! Transfer histories on the real [`ValueTransfer`], checked against an
//! independent ledger.
//!
//! Each history moves value slots between budget accounts through the
//! production transfer protocol: `begin`, up to three destination binds (a
//! retained binding, a live actor or none) and wakers in any order before the
//! first poll, then a commit, or an abort before polling, while a provider is
//! pending, after the freeze or after acquisition, or the one-call `prepare`.
//! Source and destination may be the same account, and either may be unbounded.
//! One account belongs to a registered actor and one to an actor that is gone.
//! Two transfers that reach one provider at once are checked apart.
//!
//! The test provider follows the contract production providers do. In every
//! phase it first reports its identity and stops where the walk has been
//! already. It keeps a gate that only its own transfer opens, and while a
//! publication is running it keeps the transfer's waker and wakes it when the
//! publication ends.
//!
//! The oracle knows only which account owns each slot and which backings and
//! providers each slot reaches. At rest an account holds exactly the backings
//! of the slots it owns, one reference per occurrence and each backing's bytes
//! charged once, with nothing reserved. In flight, a destination holds the
//! value before ownership moves while the source still holds it. A destination
//! refuses exactly the values that cannot fit, including at its limit: a value
//! that fills it exactly is accepted and one a byte over is refused. Within
//! one account only the charge is fixed: the account may hold the value a
//! second time in flight or not.
//!
//! A provider the value reaches, through however many fields, is rebound
//! exactly once by a commit that changes its account or supplies a binding, and
//! never otherwise. It is rebound to that account, once the source has released
//! it, and to the execution identity the client bound last, else the live actor
//! the account belongs to, else none. A commit resumes it last and once. A
//! provider a transfer waits on is handed the waker supplied last, or none. A
//! waker it replaced is never woken, and nothing keeps a waker once the transfer
//! ends.
//!
//! A value whose walk freezes a provider and then refuses is never moved. A
//! refused transfer stays refused however often it is asked, and holds nothing.
//! Every abort, of a refused or misused transfer too, leaves both accounts as
//! they were and every gate open, and every account is empty once its owners
//! release their slots.

use super::transfer::{
    current_binding, destination_binding, destination_owner, is_inert, transfer_identity,
    transfer_waker, DestinationBinding, ValueTransfer,
};
use super::ValueOwner;
use crate::execution_context::{HewExecutionContext, TestExecutionContext};
use crate::lifetime::live_actors::ActorIncarnation;
use crate::rc::RcAllocations;
use crate::task_scope::checked::{hew_checked_scope_close, hew_checked_scope_new};
use crate::test_actor::{stub_actor, TrackedTestActor};
use crate::wake::{HewWaker, OwnedWaker};
use core::ffi::c_void;
use hew_cabi::managed::{
    visit_value, HewManagedStorageVisitor, HewManagedValueDescriptor, HewManagedWalkKind, DESCEND,
    HEAP_EXCEEDED, SKIP_DESCENDANTS, TRANSFER_PENDING, UNDESCRIBED,
};
use hew_cabi::string::{string_from_str, string_release, string_retain, HewString};
use hew_cabi::value::{HewTypeOwnershipKind, HewValueLayout};
use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::panic::{catch_unwind, AssertUnwindSafe};
use std::rc::Rc;
use std::sync::Arc;

/// Account limits. Each holds its starting values; the third, holding a
/// 20-byte field, takes the 6-byte provider exactly to its limit and refuses
/// the 7-byte string by one byte, and a wide value is refused by the second.
const LIMITS: [u64; 3] = [96, 80, 26];

/// An execution identity: an actor incarnation and the owner of its `Rc`s.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Identity {
    turn: ActorIncarnation,
    rc: Option<*const RcAllocations>,
}

impl From<DestinationBinding> for Identity {
    fn from(binding: DestinationBinding) -> Self {
        Self {
            turn: binding.actor_turn,
            rc: binding.rc_owner.as_ref().map(Arc::as_ptr),
        }
    }
}

/// A registered actor with an `Rc` owner.
struct NativeActor(TrackedTestActor);

impl NativeActor {
    fn install() -> Self {
        let mut actor = stub_actor();
        actor.native = Some(crate::actor_native::NativeActor::default());
        Self(TrackedTestActor::install(actor))
    }

    fn rc(&self) -> &Arc<RcAllocations> {
        &self.0.native.as_ref().expect("installed above").cleanup.rc
    }

    fn identity(&self) -> Identity {
        Identity {
            turn: self.0.incarnation(),
            rc: Some(Arc::as_ptr(self.rc())),
        }
    }

    /// This actor's identity, as a client that retained it binds it.
    fn binding(&self) -> DestinationBinding {
        DestinationBinding {
            actor_turn: self.0.incarnation(),
            rc_owner: Some(Arc::clone(self.rc())),
        }
    }
}

/// The actors whose identities the histories bind, in their own runtime.
struct Actors {
    /// Owns the second account.
    owner: NativeActor,
    /// Owned the third account, and is gone.
    retired: NativeActor,
    /// The live actor a client binds.
    bound: NativeActor,
    _runtime: crate::RuntimeTestGuard,
}

impl Actors {
    fn install() -> Self {
        let runtime = crate::runtime_test_guard();
        let actors = Self {
            owner: NativeActor::install(),
            retired: NativeActor::install(),
            bound: NativeActor::install(),
            _runtime: runtime,
        };
        actors.retired.0.untrack();
        actors
    }
}

/// What a provider was rebound to.
#[derive(Debug)]
struct Rebind {
    account: Option<ValueOwner>,
    identity: Option<Identity>,
    /// References each account held to the provider as it was rebound.
    references: [u64; LIMITS.len()],
}

/// The client of one transfer: the notification target its waker names. Every
/// waker of it holds one of its references.
#[derive(Debug, Default)]
struct Client {
    wakes: Cell<u32>,
}

unsafe extern "C" fn wake_client(context: *mut c_void) {
    // SAFETY: the waker holds a reference to its client.
    let client = unsafe { &*context.cast::<Client>() };
    client.wakes.set(client.wakes.get() + 1);
}

unsafe extern "C" fn retain_client(context: *mut c_void) {
    // SAFETY: the caller holds a reference to the client.
    unsafe { Rc::increment_strong_count(context.cast::<Client>()) };
}

unsafe extern "C" fn release_client(context: *mut c_void) {
    // SAFETY: consumes one reference a waker of this client holds.
    unsafe { Rc::decrement_strong_count(context.cast::<Client>()) };
}

impl Client {
    fn waker(self: &Rc<Self>) -> OwnedWaker {
        let descriptor = HewWaker {
            context: Rc::as_ptr(self).cast_mut().cast(),
            wake: wake_client,
            retain: retain_client,
            release: release_client,
        };
        // SAFETY: this reference keeps the client live, and every waker of it
        // stays on this thread.
        unsafe { OwnedWaker::retain(&descriptor) }
    }

    /// Wakers of this client the transfer or a provider still holds.
    fn held(self: &Rc<Self>) -> usize {
        Rc::strong_count(self) - 1
    }
}

/// The clients that supply wakers to one transfer.
type Clients = [Rc<Client>; 2];

/// A managed value that freezes for a transfer and is pending while
/// publications into it are running.
#[derive(Debug)]
struct Provider {
    /// Payload bytes it reports for its one backing.
    bytes: u64,
    /// Every account that may hold it.
    accounts: [ValueOwner; LIMITS.len()],
    /// Publications still running.
    publishing: Cell<u8>,
    /// The transfer holding the gate.
    gate: Cell<Option<usize>>,
    /// Wakers of the transfers waiting on it.
    waiting: RefCell<Vec<OwnedWaker>>,
    /// The transfer that last rebound it, and the one that last resumed it.
    rebound: Cell<Option<usize>>,
    resumed: Cell<Option<usize>>,
    /// Phases out of order; a callback cannot unwind, so it counts.
    misplaced: Cell<u32>,
    /// Every rebind since the last check.
    rebinds: RefCell<Vec<Rebind>>,
}

impl Provider {
    fn new(bytes: u64, accounts: &[ValueOwner; LIMITS.len()]) -> Rc<Self> {
        Rc::new(Self {
            bytes,
            accounts: accounts.clone(),
            publishing: Cell::default(),
            gate: Cell::default(),
            waiting: RefCell::default(),
            rebound: Cell::default(),
            resumed: Cell::default(),
            misplaced: Cell::default(),
            rebinds: RefCell::default(),
        })
    }

    fn frozen(&self) -> bool {
        self.gate.get().is_some()
    }

    /// A commit needs the gate, a resume follows its commit, and a resumed
    /// transfer is done.
    fn enter(&self, key: usize, phase: HewManagedWalkKind) {
        let rebound = self.rebound.get() == Some(key);
        let resumed = self.resumed.get() == Some(key);
        let in_order = match phase {
            HewManagedWalkKind::CommitTransfer => !rebound && self.gate.get() == Some(key),
            HewManagedWalkKind::ResumeTransfer => rebound && !resumed,
            _ => !rebound,
        };
        if !in_order {
            self.misplaced.set(self.misplaced.get() + 1);
        }
    }

    fn prepare(&self, key: usize, waker: Option<OwnedWaker>) -> i32 {
        let held_elsewhere = self.gate.get().is_some_and(|holder| holder != key);
        if !held_elsewhere {
            self.gate.set(Some(key));
        }
        if held_elsewhere || self.publishing.get() > 0 {
            self.waiting.borrow_mut().extend(waker);
            return TRANSFER_PENDING;
        }
        0
    }

    fn commit(&self, key: usize, account: Option<ValueOwner>, identity: Option<Identity>) {
        self.rebound.set(Some(key));
        let backing = core::ptr::from_ref(self) as usize;
        let references = self.accounts.each_ref().map(|account| {
            let ledger = account.ledger();
            let held = ledger.storage.get(&backing);
            held.map_or(0, |retention| retention.references)
        });
        self.rebinds.borrow_mut().push(Rebind {
            account,
            identity,
            references,
        });
    }

    /// Open the gate if `key` holds it, and notify the transfers waiting.
    fn open(&self, key: usize) {
        if self.gate.get() == Some(key) {
            self.gate.set(None);
            self.notify();
        }
    }

    /// One publication ends and notifies the transfers waiting on it.
    fn publish(&self) {
        self.publishing.set(self.publishing.get() - 1);
        self.notify();
    }

    fn notify(&self) {
        for waker in self.waiting.take() {
            waker.wake();
        }
    }
}

unsafe extern "C" fn visit_provider(
    slot: *const c_void,
    visitor: *const HewManagedStorageVisitor,
) -> i32 {
    // SAFETY: the provider layout's slot holds a pointer to its live provider.
    let provider = unsafe { &*slot.cast::<*const Provider>().read() };
    // SAFETY: the walk lends its visitor for this synchronous callback.
    let walk = unsafe { &*visitor };
    let identity = core::ptr::from_ref(provider).cast();
    // SAFETY: the live provider and the walk share this visitor.
    match unsafe { (walk.storage)(walk.context, identity, provider.bytes) } {
        DESCEND => {}
        SKIP_DESCENDANTS => return 0,
        failure => return failure,
    }
    if !walk.kind.is_transfer() {
        return 0;
    }
    // SAFETY: a transfer phase lends its own visitor.
    let key = unsafe { transfer_identity(visitor) } as usize;
    provider.enter(key, walk.kind);
    match walk.kind {
        HewManagedWalkKind::PrepareTransfer => {
            // SAFETY: as above.
            provider.prepare(key, unsafe { transfer_waker(visitor) })
        }
        HewManagedWalkKind::CommitTransfer => {
            // SAFETY: as above.
            let (account, binding) =
                unsafe { (destination_owner(visitor), destination_binding(visitor)) };
            provider.commit(key, account, binding.map(Identity::from));
            0
        }
        HewManagedWalkKind::ResumeTransfer => {
            provider.resumed.set(Some(key));
            provider.open(key);
            0
        }
        _ => {
            provider.open(key);
            0
        }
    }
}

static PROVIDER: HewValueLayout = HewValueLayout {
    size: size_of::<*const Provider>(),
    align: align_of::<*const Provider>(),
    ownership_kind: HewTypeOwnershipKind::LayoutManaged,
    release_flags: 0,
    clone_fn: None,
    drop_fn: None,
    release_start: None,
    code_owner: core::ptr::null(),
    managed: &HewManagedValueDescriptor {
        slot_bytes: 8,
        visit: Some(visit_provider),
    },
};

/// A record of two string fields, visited through the runtime's string
/// descriptor; the fields may share one backing.
unsafe extern "C" fn visit_pair(
    slot: *const c_void,
    visitor: *const HewManagedStorageVisitor,
) -> i32 {
    let fields = slot.cast::<*mut HewString>();
    for index in 0..2 {
        // SAFETY: the pair layout's slot holds two string fields.
        let status =
            unsafe { super::visit::hew_managed_visit_string(fields.add(index).cast(), visitor) };
        if status != 0 {
            return status;
        }
    }
    0
}

static PAIR: HewValueLayout = HewValueLayout {
    size: size_of::<[*mut HewString; 2]>(),
    align: align_of::<[*mut HewString; 2]>(),
    ownership_kind: HewTypeOwnershipKind::LayoutManaged,
    release_flags: 0,
    clone_fn: None,
    drop_fn: None,
    release_start: None,
    code_owner: core::ptr::null(),
    managed: &HewManagedValueDescriptor {
        slot_bytes: 16,
        visit: Some(visit_pair),
    },
};

/// A record whose four fields reach two providers, each through two fields.
unsafe extern "C" fn visit_group(
    slot: *const c_void,
    visitor: *const HewManagedStorageVisitor,
) -> i32 {
    let fields = slot.cast::<*const Provider>();
    for index in 0..GROUP_FIELDS.len() {
        // SAFETY: the group layout's slot holds that many provider fields.
        let status = unsafe { visit_value(&PROVIDER, fields.add(index).cast(), visitor) };
        if status != 0 {
            return status;
        }
    }
    0
}

/// Which of a group's providers each of its fields reaches.
const GROUP_FIELDS: [usize; 4] = [0, 1, 1, 0];

static GROUP: HewValueLayout = HewValueLayout {
    size: size_of::<[*const Provider; GROUP_FIELDS.len()]>(),
    align: align_of::<[*const Provider; GROUP_FIELDS.len()]>(),
    ownership_kind: HewTypeOwnershipKind::LayoutManaged,
    release_flags: 0,
    clone_fn: None,
    drop_fn: None,
    release_start: None,
    code_owner: core::ptr::null(),
    managed: &HewManagedValueDescriptor {
        slot_bytes: 32,
        visit: Some(visit_group),
    },
};

/// A record of a provider and a field no transfer can describe.
unsafe extern "C" fn visit_refusing(
    slot: *const c_void,
    visitor: *const HewManagedStorageVisitor,
) -> i32 {
    // SAFETY: the refusing layout's slot starts with a provider field.
    let status = unsafe { visit_value(&PROVIDER, slot, visitor) };
    // SAFETY: the walk lends its visitor for this synchronous callback.
    if status == 0 && unsafe { &*visitor }.kind.is_transfer() {
        return UNDESCRIBED;
    }
    status
}

static REFUSING: HewValueLayout = HewValueLayout {
    size: size_of::<*const Provider>(),
    align: align_of::<*const Provider>(),
    ownership_kind: HewTypeOwnershipKind::LayoutManaged,
    release_flags: 0,
    clone_fn: None,
    drop_fn: None,
    release_start: None,
    code_owner: core::ptr::null(),
    managed: &HewManagedValueDescriptor {
        slot_bytes: 8,
        visit: Some(visit_refusing),
    },
};

#[derive(Debug)]
enum Value {
    Text(Box<*mut HewString>),
    Pair(Box<[*mut HewString; 2]>),
    Provider(Box<*const Provider>),
    Group(Box<[*const Provider; GROUP_FIELDS.len()]>),
    Refusing(Box<*const Provider>),
}

#[derive(Debug)]
struct Slot {
    value: Value,
    /// Backings this slot reaches and their payload bytes, one entry per
    /// occurrence, as the slot was built.
    backings: Vec<(usize, u64)>,
    /// The distinct providers this slot reaches, in the order a walk does.
    providers: Vec<Rc<Provider>>,
    owner: Option<usize>,
}

impl Slot {
    fn text(handle: *mut HewString, text: &str, owner: Option<usize>) -> Self {
        Self {
            backings: backing_of(handle, text).into_iter().collect(),
            value: Value::Text(Box::new(handle)),
            providers: Vec::new(),
            owner,
        }
    }

    fn pair(fields: [(*mut HewString, &str); 2], owner: Option<usize>) -> Self {
        Self {
            backings: fields
                .iter()
                .filter_map(|&(handle, text)| backing_of(handle, text))
                .collect(),
            value: Value::Pair(Box::new(fields.map(|(handle, _)| handle))),
            providers: Vec::new(),
            owner,
        }
    }

    fn provider(provider: Rc<Provider>, owner: Option<usize>) -> Self {
        Self {
            backings: vec![(Rc::as_ptr(&provider) as usize, provider.bytes)],
            value: Value::Provider(Box::new(Rc::as_ptr(&provider))),
            providers: vec![provider],
            owner,
        }
    }

    fn refusing(provider: Rc<Provider>, owner: Option<usize>) -> Self {
        Self {
            value: Value::Refusing(Box::new(Rc::as_ptr(&provider))),
            ..Self::provider(provider, owner)
        }
    }

    fn group(providers: [Rc<Provider>; 2], owner: Option<usize>) -> Self {
        let fields = GROUP_FIELDS.map(|index| Rc::as_ptr(&providers[index]));
        Self {
            backings: GROUP_FIELDS
                .iter()
                .map(|&index| (fields[index] as usize, providers[index].bytes))
                .collect(),
            value: Value::Group(Box::new(fields)),
            providers: providers.into(),
            owner,
        }
    }

    fn layout(&self) -> &'static HewValueLayout {
        match self.value {
            Value::Text(_) => &crate::layout_intrinsics::hew_layout_val_string,
            Value::Pair(_) => &PAIR,
            Value::Provider(_) => &PROVIDER,
            Value::Group(_) => &GROUP,
            Value::Refusing(_) => &REFUSING,
        }
    }

    fn slot(&self) -> *const c_void {
        match &self.value {
            Value::Text(handle) => (&raw const **handle).cast(),
            Value::Pair(fields) => (&raw const **fields).cast(),
            Value::Provider(handle) | Value::Refusing(handle) => (&raw const **handle).cast(),
            Value::Group(fields) => (&raw const **fields).cast(),
        }
    }

    /// The first provider a walk reaches whose publications are running.
    fn publishing(&self) -> Option<&Provider> {
        self.providers
            .iter()
            .map(Rc::as_ref)
            .find(|provider| provider.publishing.get() > 0)
    }
}

/// The backing a string handle reaches: none for the empty string.
fn backing_of(handle: *mut HewString, text: &str) -> Option<(usize, u64)> {
    (!handle.is_null()).then_some((handle as usize, text.len() as u64))
}

/// One thing supplied to a transfer between `begin` and the first poll.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Supply {
    /// A waker of one of the two clients.
    Waker(usize),
    /// The destination's identity, cleared.
    Unbind,
    /// A retained binding, of an actor that has since gone.
    Binding,
    /// A live destination actor.
    Actor,
}

/// What a transfer is supplied, in order, before its first poll.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Prelude([Option<Supply>; 3]);

impl Prelude {
    const NOTHING: Self = Self([None; 3]);
    /// A waker, then a binding.
    const WAKER_THEN_BINDING: Self = Self([Some(Supply::Waker(0)), Some(Supply::Binding), None]);

    const fn only(supply: Supply) -> Self {
        Self([Some(supply), None, None])
    }

    /// Nothing, or any one, two or three supplies in any order.
    fn every() -> Vec<Self> {
        let supplies = [
            Supply::Waker(0),
            Supply::Waker(1),
            Supply::Unbind,
            Supply::Binding,
            Supply::Actor,
        ]
        .map(Some);
        let mut every = vec![Self::NOTHING];
        for first in supplies {
            every.push(Self([first, None, None]));
            for second in supplies {
                every.push(Self([first, second, None]));
                every.extend(supplies.map(|third| Self([first, second, third])));
            }
        }
        every
    }

    fn supplies(self) -> impl DoubleEndedIterator<Item = Supply> {
        self.0.into_iter().flatten()
    }

    /// The last destination supplied, if only to clear it.
    fn destination(self) -> Option<Supply> {
        let mut last = self.supplies().rev();
        last.find(|supply| !matches!(supply, Supply::Waker(_)))
    }

    fn binds(self) -> bool {
        self.destination().is_some()
    }

    /// The identity the last destination supplied names.
    fn identity(self, actors: &Actors) -> Option<Identity> {
        match self.destination()? {
            Supply::Binding => Some(actors.retired.identity()),
            Supply::Actor => Some(actors.bound.identity()),
            Supply::Waker(_) | Supply::Unbind => None,
        }
    }

    /// The client whose waker was supplied last.
    fn waker(self) -> Option<usize> {
        self.supplies().rev().find_map(|supply| match supply {
            Supply::Waker(client) => Some(client),
            _ => None,
        })
    }

    fn apply(self, transfer: &mut ValueTransfer, actors: &Actors, clients: &Clients) {
        for supply in self.supplies() {
            match supply {
                Supply::Waker(client) => transfer.set_waker(clients[client].waker()),
                Supply::Unbind => transfer.set_destination_binding(None),
                Supply::Binding => {
                    transfer.set_destination_binding(Some(actors.retired.binding()));
                }
                // SAFETY: the actor outlives every transfer.
                Supply::Actor => unsafe { transfer.set_destination_actor(actors.bound.0.ptr()) },
            }
        }
    }
}

/// How a transfer ends.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum End {
    AbortUnpolled,
    /// Abort at the first pending poll, before a later provider is reached.
    AbortFirstPending,
    /// Abort at the last pending poll, with every earlier provider frozen.
    AbortLastPending,
    AbortFrozen,
    AbortAcquired,
    Commit,
    /// The one-call `ValueTransfer::prepare`, committed when it succeeds.
    Prepare,
}

impl End {
    const ALL: [Self; 7] = [
        Self::AbortUnpolled,
        Self::AbortFirstPending,
        Self::AbortLastPending,
        Self::AbortFrozen,
        Self::AbortAcquired,
        Self::Commit,
        Self::Prepare,
    ];

    fn while_pending(self) -> bool {
        matches!(self, Self::AbortFirstPending | Self::AbortLastPending)
    }
}

#[derive(Clone, Copy, Debug)]
struct Step {
    slot: usize,
    to: Option<usize>,
    prelude: Prelude,
    end: End,
    /// Publications running in each of the value's providers as it starts.
    pending: u8,
}

/// The oracle's expectations for one step, fixed before it runs.
#[derive(Debug)]
struct Plan {
    step: Step,
    context: String,
    from: Option<usize>,
    same: bool,
    /// Whether the transfer waits for and rebinds the value's providers.
    rebinds: bool,
    /// The execution identity it rebinds them to.
    identity: Option<Identity>,
    /// The destination's charge once it takes the value, and its limit, when
    /// the value moves into a different bounded account.
    admission: Option<(u64, u64)>,
    /// What the transfer answers once no provider is pending.
    answer: Result<(), i32>,
    /// Polls the transfer waits for the providers it rebinds.
    pending: u32,
}

/// Paths a run must reach, so a generator change cannot silently skip one.
#[derive(Debug, Default)]
struct Reach {
    commits: u32,
    same_account_rebound_commits: u32,
    same_account_unbound_commits: u32,
    refusals: u32,
    walk_refusals: u32,
    exact_fits: u32,
    one_byte_over: u32,
    aborts_while_pending: u32,
    aborts_after_freeze: u32,
    aborts_after_acquire: u32,
    pending_polls: u32,
    wakes: u32,
    bound_rebinds: u32,
    owner_rebinds: u32,
    ownerless_rebinds: u32,
    cleared_rebinds: u32,
    into_holder: u32,
    to_unbounded: u32,
    from_unbounded: u32,
    empty_values: u32,
    repeated_providers: u32,
}

impl Reach {
    fn assert_all_reached(&self) {
        let reached = [
            ("commit", self.commits),
            (
                "same-account commit after a bind",
                self.same_account_rebound_commits,
            ),
            (
                "same-account commit without a bind",
                self.same_account_unbound_commits,
            ),
            ("refusal by a destination", self.refusals),
            ("refusal after a freeze", self.walk_refusals),
            ("value filling its destination exactly", self.exact_fits),
            (
                "value one byte over its destination's limit",
                self.one_byte_over,
            ),
            ("abort while pending", self.aborts_while_pending),
            ("abort after freeze", self.aborts_after_freeze),
            ("abort after acquisition", self.aborts_after_acquire),
            ("pending poll", self.pending_polls),
            ("wake of a pending transfer", self.wakes),
            ("provider rebind to a client's identity", self.bound_rebinds),
            ("provider rebind to its account's actor", self.owner_rebinds),
            (
                "provider rebind to an account whose actor is gone",
                self.ownerless_rebinds,
            ),
            ("provider rebind a client unbinds", self.cleared_rebinds),
            (
                "transfer into an account holding a backing",
                self.into_holder,
            ),
            ("transfer to an unbounded owner", self.to_unbounded),
            ("transfer from an unbounded owner", self.from_unbounded),
            ("empty value", self.empty_values),
            (
                "commit of a value reaching a provider twice",
                self.repeated_providers,
            ),
        ];
        for (path, count) in reached {
            assert!(count > 0, "no history reached: {path}");
        }
    }
}

type Holdings = HashMap<usize, (u64, u64)>;

struct World<'a> {
    actors: &'a Actors,
    accounts: [ValueOwner; LIMITS.len()],
    slots: Vec<Slot>,
}

impl<'a> World<'a> {
    /// One string with an alias in each of the first two accounts, a provider,
    /// a group of two providers and a refusing record in the first, a wide
    /// string in the second, the empty string unbounded, and a record whose
    /// two fields share one backing in the third.
    fn new(actors: &'a Actors) -> Self {
        const SEVEN: &str = "seven77";
        const FIELD: &str = "a twenty-byte field.";
        let wide = "w".repeat(65);
        let accounts = LIMITS.map(|limit| ValueOwner::new(Some(limit)));
        // SAFETY: both actors outlive the accounts bound to them.
        unsafe {
            accounts[1].bind_incarnation(actors.owner.0.ptr());
            accounts[2].bind_incarnation(actors.retired.0.ptr());
        }
        let seven = string_from_str(SEVEN);
        let field = string_from_str(FIELD);
        // SAFETY: each retain adds an owner of a live string.
        let (seven_alias, field_alias) = unsafe { (string_retain(seven), string_retain(field)) };
        let provider = |bytes| Provider::new(bytes, &accounts);
        let world = Self {
            actors,
            slots: vec![
                Slot::text(seven, SEVEN, Some(0)),
                Slot::text(seven_alias, SEVEN, Some(1)),
                Slot::text(string_from_str(&wide), &wide, Some(1)),
                Slot::text(string_from_str(""), "", None),
                Slot::pair([(field, FIELD), (field_alias, FIELD)], Some(2)),
                Slot::provider(provider(6), Some(0)),
                Slot::group([provider(1), provider(2)], Some(0)),
                Slot::refusing(provider(3), Some(0)),
            ],
            accounts,
        };
        for slot in &world.slots {
            world.acquire(slot);
        }
        world.check_ledgers("start", None);
        world
    }

    /// Charge `slot` to the account that owns it.
    fn acquire(&self, slot: &Slot) {
        if let Some(owner) = slot.owner {
            // SAFETY: the slot is live and unchanged for this walk.
            unsafe { self.accounts[owner].acquire_value(slot.layout(), slot.slot()) }
                .expect("starting values fit their accounts")
                .commit();
        }
    }

    fn owner(&self, account: Option<usize>) -> Option<ValueOwner> {
        account.map(|index| self.accounts[index].clone())
    }

    /// What `account` must hold: the backings of the slots it owns, plus one
    /// more copy of `extra`'s backings for a value it holds in flight.
    fn expected(&self, account: usize, extra: Option<usize>) -> Holdings {
        let owned = self
            .slots
            .iter()
            .enumerate()
            .filter(|(_, slot)| slot.owner == Some(account))
            .map(|(index, _)| index)
            .chain(extra);
        let mut held = Holdings::new();
        for index in owned {
            for &(identity, bytes) in &self.slots[index].backings {
                held.entry(identity).or_insert((bytes, 0)).1 += 1;
            }
        }
        held
    }

    /// What `account` is charged once it takes `slot`'s value beside what
    /// it holds: each backing it does not yet hold, once.
    fn charge_with(&self, slot: usize, account: usize) -> u64 {
        let held = self.expected(account, None);
        let live: u64 = held.values().map(|&(bytes, _)| bytes).sum();
        let mut added = HashMap::new();
        for &(identity, bytes) in &self.slots[slot].backings {
            if !held.contains_key(&identity) {
                added.insert(identity, bytes);
            }
        }
        live + added.values().sum::<u64>()
    }

    /// What `account`'s ledger holds.
    fn holdings(&self, account: usize) -> Holdings {
        self.accounts[account]
            .ledger()
            .storage
            .iter()
            .map(|(&identity, retention)| (identity, (retention.bytes, retention.references)))
            .collect()
    }

    /// Every account holds exactly what the oracle says, with nothing
    /// reserved. `in_flight` is a destination still holding a value it was
    /// charged for before ownership moves.
    fn check_ledgers(&self, context: &str, in_flight: Option<(usize, usize)>) {
        for (index, account) in self.accounts.iter().enumerate() {
            let extra = in_flight.and_then(|(to, slot)| (to == index).then_some(slot));
            let expected = self.expected(index, extra);
            assert_eq!(
                self.holdings(index),
                expected,
                "{context}: account {index} holdings"
            );
            let ledger = account.ledger();
            assert_eq!(
                ledger.live,
                expected.values().map(|&(bytes, _)| bytes).sum::<u64>(),
                "{context}: account {index} charge"
            );
            assert_eq!(ledger.reserved, 0, "{context}: account {index} reservation");
            assert!(
                ledger.live <= LIMITS[index],
                "{context}: account {index} over its limit"
            );
        }
    }

    /// While a provider is pending the sender still owns everything, each
    /// provider the walk reached keeps its gate, and the pending one holds the
    /// waker supplied last. Returns the pending provider.
    fn check_pending(&self, plan: &Plan, clients: &Clients) -> &Provider {
        let context = &plan.context;
        self.check_ledgers(context, None);
        let slot = &self.slots[plan.step.slot];
        let pending = slot
            .publishing()
            .unwrap_or_else(|| panic!("{context}: pending with no publication running"));
        for provider in &slot.providers {
            assert!(
                provider.frozen(),
                "{context}: provider gate released while pending"
            );
            if core::ptr::eq(&raw const **provider, pending) {
                break;
            }
        }
        let wakers: Vec<_> = pending
            .waiting
            .borrow()
            .iter()
            .map(|waker| waker.descriptor().context.cast_const().cast::<Client>())
            .collect();
        let supplied: Vec<_> = plan
            .step
            .prelude
            .waker()
            .iter()
            .map(|&client| Rc::as_ptr(&clients[client]))
            .collect();
        assert_eq!(wakers, supplied, "{context}: waker of a pending transfer");
        pending
    }

    /// The pending provider's publication ends, which wakes the client whose
    /// waker was supplied last.
    fn settle(&self, plan: &Plan, clients: &Clients, reach: &mut Reach) {
        let client = plan.step.prelude.waker().map(|client| &clients[client]);
        let wakes = || client.map(|client| client.wakes.get());
        let before = wakes();
        self.check_pending(plan, clients).publish();
        assert_eq!(
            wakes(),
            before.map(|wakes| wakes + 1),
            "{}: wakes of a transfer whose provider settled",
            plan.context
        );
        reach.pending_polls += 1;
        reach.wakes += u32::from(client.is_some());
    }

    fn check_at_rest(&self, context: &str) {
        self.check_ledgers(context, None);
        for provider in self.slots.iter().flat_map(|slot| &slot.providers) {
            assert!(!provider.frozen(), "{context}: provider left frozen");
            assert!(
                provider.waiting.borrow().is_empty(),
                "{context}: provider keeps the waker of an ended transfer"
            );
            assert_eq!(
                provider.misplaced.get(),
                0,
                "{context}: provider visited out of order"
            );
            // Another transfer may take the last one's address.
            provider.rebound.set(None);
            provider.resumed.set(None);
        }
    }

    /// What the oracle expects of `step` before it runs.
    fn plan(&self, step: Step) -> Plan {
        let from = self.slots[step.slot].owner;
        let same = from == step.to;
        // Within one account, only a supplied destination changes a provider.
        let binds = step.end != End::Prepare && step.prelude.binds();
        let rebinds = !same || binds;
        let identity = if binds {
            step.prelude.identity(self.actors)
        } else {
            // The second account alone belongs to a live actor.
            (step.to == Some(1)).then(|| self.actors.owner.identity())
        };
        let admission = step
            .to
            .filter(|_| !same)
            .map(|to| (self.charge_with(step.slot, to), LIMITS[to]));
        Plan {
            context: format!("{step:?}"),
            step,
            from,
            same,
            rebinds,
            identity,
            admission,
            answer: if rebinds && matches!(self.slots[step.slot].value, Value::Refusing(_)) {
                Err(UNDESCRIBED)
            } else if admission.is_some_and(|(charge, limit)| charge > limit) {
                Err(HEAP_EXCEEDED)
            } else {
                Ok(())
            },
            pending: if rebinds {
                let providers = self.slots[step.slot].providers.len();
                u32::from(step.pending) * u32::try_from(providers).expect("few providers")
            } else {
                0
            },
        }
    }

    fn run(&mut self, step: Step, reach: &mut Reach) {
        let plan = self.plan(step);
        for provider in &self.slots[step.slot].providers {
            provider.publishing.set(step.pending);
        }
        let clients = Clients::default();
        let (source, destination) = (self.owner(plan.from), self.owner(step.to));
        let (layout, slot) = (self.slots[step.slot].layout(), self.slots[step.slot].slot());
        let committed = if step.end == End::Prepare {
            // SAFETY: the slot stays live and unchanged until commit or drop.
            let prepared = unsafe { ValueTransfer::prepare(source, destination, layout, slot) };
            self.finish_prepare(&plan, prepared, reach)
        } else {
            // SAFETY: the slot stays live and unchanged until commit or drop.
            let mut transfer = unsafe { ValueTransfer::begin(source, destination, layout, slot) };
            step.prelude.apply(&mut transfer, self.actors, &clients);
            self.finish(&plan, transfer, &clients, reach)
        };
        let context = &plan.context;
        for (index, client) in clients.iter().enumerate() {
            assert_eq!(client.held(), 0, "{context}: waker kept past its transfer");
            if step.prelude.waker() != Some(index) {
                assert_eq!(client.wakes.get(), 0, "{context}: woke a replaced waker");
            }
        }
        self.check_rebinds(&plan, committed, reach);
        if committed {
            self.record_commit(&plan, reach);
        }
        self.check_at_rest(&plan.context);
    }

    /// References each account holds to `backing` once `step` moves its slot.
    fn references_after(&self, step: Step, backing: usize) -> [u64; LIMITS.len()] {
        let mut references = [0; LIMITS.len()];
        for (index, slot) in self.slots.iter().enumerate() {
            let owner = if index == step.slot {
                step.to
            } else {
                slot.owner
            };
            if let Some(owner) = owner {
                let reached = slot.backings.iter();
                references[owner] += reached.filter(|&&(held, _)| held == backing).count() as u64;
            }
        }
        references
    }

    /// Each provider of the moved value was rebound once, to its new account
    /// and identity, if the transfer committed and rebinds it; no other
    /// provider was.
    fn check_rebinds(&self, plan: &Plan, committed: bool, reach: &mut Reach) {
        let context = &plan.context;
        for (index, slot) in self.slots.iter().enumerate() {
            let expected = committed && plan.rebinds && index == plan.step.slot;
            for provider in &slot.providers {
                let rebinds = provider.rebinds.take();
                if !expected {
                    assert!(rebinds.is_empty(), "{context}: rebound {rebinds:?}");
                    continue;
                }
                let [rebind] = &rebinds[..] else {
                    panic!("{context}: rebound {rebinds:?}, not once");
                };
                assert_eq!(
                    self.account_of(rebind),
                    plan.step.to,
                    "{context}: rebound to another account"
                );
                assert_eq!(
                    rebind.identity, plan.identity,
                    "{context}: rebound to another identity"
                );
                assert_eq!(
                    rebind.references,
                    self.references_after(plan.step, Rc::as_ptr(provider) as usize),
                    "{context}: rebound before its owner changed"
                );
                let supplied = plan.step.end != End::Prepare && plan.step.prelude.binds();
                *match (supplied, rebind.identity) {
                    (true, Some(_)) => &mut reach.bound_rebinds,
                    (true, None) => &mut reach.cleared_rebinds,
                    (false, Some(_)) => &mut reach.owner_rebinds,
                    (false, None) if plan.step.to == Some(2) => &mut reach.ownerless_rebinds,
                    (false, None) => continue,
                } += 1;
            }
        }
    }

    /// Which of the accounts a provider was rebound to.
    fn account_of(&self, rebind: &Rebind) -> Option<usize> {
        rebind.account.as_ref().map(|account| {
            self.accounts
                .iter()
                .position(|known| account.same_account(known))
                .expect("a provider is rebound to a known account")
        })
    }

    /// The one-call `prepare`: commit what it accepts.
    fn finish_prepare(
        &self,
        plan: &Plan,
        prepared: Result<ValueTransfer, i32>,
        reach: &mut Reach,
    ) -> bool {
        let context = &plan.context;
        let answer = prepared.as_ref().map(|_| ()).map_err(|&status| status);
        if plan.pending > 0 {
            assert_eq!(answer, Err(TRANSFER_PENDING), "{context}: prepare");
            return false;
        }
        admitted(plan, answer, reach);
        let Ok(transfer) = prepared else {
            return false;
        };
        self.check_in_flight(plan);
        // SAFETY: the prepared transfer still holds its slot.
        unsafe { transfer.commit() }.expect("commit");
        true
    }

    /// End a begun transfer as the step says; true when it committed.
    fn finish(
        &self,
        plan: &Plan,
        mut transfer: ValueTransfer,
        clients: &Clients,
        reach: &mut Reach,
    ) -> bool {
        let context = &plan.context;
        match plan.step.end {
            End::AbortUnpolled => false,
            End::AbortFirstPending | End::AbortLastPending => {
                let last = match plan.step.end {
                    End::AbortFirstPending => plan.pending.min(1),
                    _ => plan.pending,
                };
                for poll in 1..=last {
                    // SAFETY: the slot stays live and unchanged until drop.
                    let frozen = unsafe { transfer.poll_freeze() };
                    assert_eq!(frozen, Ok(false), "{context}: freeze while publishing");
                    if poll < last {
                        self.settle(plan, clients, reach);
                    } else {
                        self.check_pending(plan, clients);
                        reach.aborts_while_pending += 1;
                    }
                }
                false
            }
            End::AbortFrozen => {
                // SAFETY: the slot stays live and unchanged until drop.
                let frozen =
                    self.poll_ready(plan, clients, reach, || unsafe { transfer.poll_freeze() });
                if plan.answer == Err(UNDESCRIBED) {
                    assert_eq!(frozen, plan.answer, "{context}: freeze");
                    reach.walk_refusals += 1;
                } else {
                    assert_eq!(frozen, Ok(()), "{context}: freeze");
                    reach.aborts_after_freeze += 1;
                }
                self.check_ledgers(context, None);
                false
            }
            End::AbortAcquired | End::Commit => {
                // SAFETY: the slot stays live and unchanged until commit or drop.
                let answer =
                    self.poll_ready(plan, clients, reach, || unsafe { transfer.poll_prepare() });
                admitted(plan, answer, reach);
                if answer.is_err() {
                    self.check_ledgers(context, None);
                    return false;
                }
                self.check_in_flight(plan);
                if plan.step.end == End::AbortAcquired {
                    reach.aborts_after_acquire += 1;
                    return false;
                }
                // SAFETY: the prepared transfer still holds its slot.
                unsafe { transfer.commit() }.expect("commit");
                true
            }
            End::Prepare => unreachable!("prepare is one call"),
        }
    }

    /// Poll until the transfer is ready or refused, ending one publication
    /// after each pending poll. Polling a settled transfer again changes
    /// nothing.
    fn poll_ready(
        &self,
        plan: &Plan,
        clients: &Clients,
        reach: &mut Reach,
        mut poll: impl FnMut() -> Result<bool, i32>,
    ) -> Result<(), i32> {
        let context = &plan.context;
        let mut polls = 0;
        let settled = loop {
            let answer = poll();
            if answer != Ok(false) {
                break answer;
            }
            polls += 1;
            assert!(polls <= plan.pending, "{context}: never settles");
            self.settle(plan, clients, reach);
        };
        assert_eq!(polls, plan.pending, "{context}: pending polls");
        assert_eq!(poll(), settled, "{context}: polled again");
        settled.map(|_| ())
    }

    /// A prepared transfer: the destination holds the value beside the
    /// source, and a provider keeps its gate until the transfer rebinds it.
    /// Within one account the value is already held, once or twice.
    fn check_in_flight(&self, plan: &Plan) {
        let slot = plan.step.slot;
        let held = plan
            .step
            .to
            .filter(|&to| !plan.same || self.holdings(to) == self.expected(to, Some(slot)));
        self.check_ledgers(&plan.context, held.map(|to| (to, slot)));
        for provider in &self.slots[slot].providers {
            assert_eq!(
                provider.frozen(),
                plan.rebinds,
                "{}: provider gate in flight",
                plan.context
            );
        }
    }

    fn record_commit(&mut self, plan: &Plan, reach: &mut Reach) {
        let Step { slot, to, .. } = plan.step;
        reach.commits += 1;
        if plan.same && plan.from.is_some() {
            if plan.rebinds {
                reach.same_account_rebound_commits += 1;
            } else {
                reach.same_account_unbound_commits += 1;
            }
        }
        if let Some(to) = to.filter(|_| !plan.same) {
            let held = self.expected(to, None);
            if self.slots[slot]
                .backings
                .iter()
                .any(|(identity, _)| held.contains_key(identity))
            {
                reach.into_holder += 1;
            }
        }
        if plan.from.is_some() && to.is_none() {
            reach.to_unbounded += 1;
        }
        if plan.from.is_none() && to.is_some() {
            reach.from_unbounded += 1;
        }
        if self.slots[slot].backings.is_empty() {
            reach.empty_values += 1;
        }
        if plan.rebinds && matches!(self.slots[slot].value, Value::Group(_)) {
            reach.repeated_providers += 1;
        }
        self.slots[slot].owner = to;
    }

    /// Each owner releases its slots; every account must then be empty.
    fn release(self) {
        for slot in &self.slots {
            if let Some(owner) = slot.owner {
                // SAFETY: the owner holds this live slot, released once here.
                unsafe { self.accounts[owner].release_value(slot.layout(), slot.slot()) }
                    .expect("an owner releases the value it holds");
            }
        }
        for (index, account) in self.accounts.iter().enumerate() {
            let ledger = account.ledger();
            assert!(ledger.storage.is_empty(), "account {index} keeps a backing");
            assert_eq!(
                (ledger.live, ledger.reserved),
                (0, 0),
                "account {index} keeps a charge"
            );
        }
        for slot in self.slots {
            match slot.value {
                // SAFETY: each slot owns one handle of its strings.
                Value::Text(handle) => unsafe { string_release(*handle) },
                Value::Pair(fields) => {
                    for handle in *fields {
                        // SAFETY: as above.
                        unsafe { string_release(handle) };
                    }
                }
                Value::Provider(_) | Value::Group(_) | Value::Refusing(_) => {}
            }
        }
    }
}

/// Check a settled transfer's answer against the oracle, counting the
/// admission boundaries it reached.
fn admitted(plan: &Plan, answer: Result<(), i32>, reach: &mut Reach) {
    assert_eq!(answer, plan.answer, "{}: answer", plan.context);
    match answer {
        Ok(()) => {}
        Err(HEAP_EXCEEDED) => reach.refusals += 1,
        Err(_) => {
            reach.walk_refusals += 1;
            return;
        }
    }
    match plan.admission {
        Some((charge, limit)) if charge == limit => reach.exact_fits += 1,
        Some((charge, limit)) if charge == limit + 1 => reach.one_byte_over += 1,
        _ => {}
    }
}

/// Run one history on a fresh world; a failure names the steps up to the one
/// that failed.
fn history(actors: &Actors, steps: &[Step], reach: &mut Reach) {
    let ran = Cell::new(0);
    let outcome = catch_unwind(AssertUnwindSafe(|| {
        let mut world = World::new(actors);
        for &step in steps {
            ran.set(ran.get() + 1);
            world.run(step, reach);
        }
        world.release();
    }));
    if let Err(payload) = outcome {
        let message = payload
            .downcast_ref::<String>()
            .map(String::as_str)
            .or_else(|| payload.downcast_ref::<&str>().copied())
            .unwrap_or("non-text panic");
        panic!("history {:?} failed: {message}", &steps[..ran.get()]);
    }
}

const PROVIDER_SLOT: usize = 5;
const GROUP_SLOT: usize = 6;
const REFUSING_SLOT: usize = 7;

fn pendings(slot: usize) -> &'static [u8] {
    match slot {
        PROVIDER_SLOT | GROUP_SLOT => &[0, 1, 2],
        REFUSING_SLOT => &[0, 1],
        _ => &[0],
    }
}

/// Every step: each slot to each owner, through each prelude and ending.
fn every_step(slots: &[usize], preludes: &[Prelude], ends: &[End]) -> Vec<Step> {
    let mut steps = Vec::new();
    for &slot in slots {
        for to in [None, Some(0), Some(1), Some(2)] {
            for &end in ends {
                for &prelude in preludes {
                    if end == End::Prepare && prelude != Prelude::NOTHING {
                        continue;
                    }
                    for &pending in pendings(slot) {
                        if end.while_pending() && pending == 0 {
                            continue;
                        }
                        steps.push(Step {
                            slot,
                            to,
                            prelude,
                            end,
                            pending,
                        });
                    }
                }
            }
        }
    }
    steps
}

#[test]
fn every_single_transfer_keeps_each_account_exact() {
    let actors = Actors::install();
    let mut reach = Reach::default();
    for step in every_step(&[0, 1, 2, 3, 4, 5, 6, 7], &Prelude::every(), &End::ALL) {
        history(&actors, &[step], &mut reach);
    }
    reach.assert_all_reached();
}

#[test]
fn every_pair_of_transfers_keeps_each_account_exact() {
    let mut steps = every_step(
        &[0, 1, 3, 4, 5, 6, 7],
        &[Prelude::NOTHING, Prelude::WAKER_THEN_BINDING],
        &[
            End::AbortLastPending,
            End::AbortFrozen,
            End::AbortAcquired,
            End::Commit,
        ],
    );
    steps.extend(every_step(
        &[5, 6],
        &[Prelude::only(Supply::Unbind)],
        &[End::Commit],
    ));
    let actors = Actors::install();
    let mut reach = Reach::default();
    for &first in &steps {
        for &second in &steps {
            history(&actors, &[first, second], &mut reach);
        }
    }
    reach.assert_all_reached();
}

/// Fixed-seed `SplitMix64`, so every run replays the same histories.
struct SplitMix(u64);

impl SplitMix {
    fn next(&mut self) -> u64 {
        self.0 = self.0.wrapping_add(0x9E37_79B9_7F4A_7C15);
        let mut z = self.0;
        z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
        z ^ (z >> 31)
    }

    #[expect(
        clippy::cast_possible_truncation,
        reason = "the bound fits in usize, so the remainder does"
    )]
    fn below(&mut self, bound: usize) -> usize {
        (self.next() % bound as u64) as usize
    }
}

#[test]
fn generated_transfer_histories_keep_each_account_exact() {
    let preludes = [
        Prelude::NOTHING,
        Prelude::only(Supply::Waker(0)),
        Prelude::only(Supply::Unbind),
        Prelude::WAKER_THEN_BINDING,
        // As a receiver supplies them.
        Prelude([Some(Supply::Binding), Some(Supply::Waker(0)), None]),
        // As actor construction and delivery supply them.
        Prelude([Some(Supply::Actor), Some(Supply::Waker(0)), None]),
        Prelude([Some(Supply::Binding), Some(Supply::Actor), None]),
    ];
    let alphabet = every_step(&[0, 1, 2, 3, 4, 5, 6, 7], &preludes, &End::ALL);
    let actors = Actors::install();
    let mut random = SplitMix(0x4D45_4D2D_3038);
    let mut reach = Reach::default();
    for _ in 0..256 {
        let steps: Vec<Step> = (0..48)
            .map(|_| alphabet[random.below(alphabet.len())])
            .collect();
        history(&actors, &steps, &mut reach);
    }
    reach.assert_all_reached();
}

#[test]
fn a_transfer_waits_for_a_provider_another_transfer_holds() {
    const ALIAS: usize = REFUSING_SLOT + 1;
    let actors = Actors::install();
    for (holder_commits, waiter_stays) in
        [(false, false), (false, true), (true, false), (true, true)]
    {
        let context = format!("holder commits {holder_commits}, waiter stays {waiter_stays}");
        let mut world = World::new(&actors);
        let provider = Rc::clone(&world.slots[PROVIDER_SLOT].providers[0]);
        let alias = Slot::provider(Rc::clone(&provider), Some(0));
        world.acquire(&alias);
        world.slots.push(alias);
        let (holder_client, waiter_client) = (Rc::<Client>::default(), Rc::<Client>::default());
        let begin = |slot: usize, to, client: &Rc<Client>| {
            let (source, destination) = (world.owner(Some(0)), world.owner(Some(to)));
            let slot = &world.slots[slot];
            // SAFETY: the slot stays live and unchanged until commit or drop.
            let mut transfer =
                unsafe { ValueTransfer::begin(source, destination, slot.layout(), slot.slot()) };
            transfer.set_waker(client.waker());
            transfer
        };
        let mut holder = begin(PROVIDER_SLOT, 1, &holder_client);
        // SAFETY: the slot stays live and unchanged until commit or drop.
        assert_eq!(unsafe { holder.poll_prepare() }, Ok(true), "{context}");
        let gate = provider.gate.get();
        let mut waiter = begin(ALIAS, 2, &waiter_client);
        for _ in 0..2 {
            // SAFETY: as above.
            assert_eq!(unsafe { waiter.poll_prepare() }, Ok(false), "{context}");
            assert_eq!(provider.gate.get(), gate, "{context}: another's gate");
            world.check_ledgers(&context, Some((1, PROVIDER_SLOT)));
        }
        let waiter = waiter_stays.then_some(waiter);
        assert_eq!(provider.gate.get(), gate, "{context}: another's gate");
        assert_eq!(waiter_client.wakes.get(), 0, "{context}: woken early");
        if holder_commits {
            // SAFETY: the prepared transfer still holds its slot.
            unsafe { holder.commit() }.expect("commit");
            world.slots[PROVIDER_SLOT].owner = Some(1);
        } else {
            drop(holder);
        }
        assert!(waiter_client.wakes.get() > 0, "{context}: never woken");
        if let Some(mut waiter) = waiter {
            // SAFETY: the slot stays live and unchanged until commit or drop.
            assert_eq!(unsafe { waiter.poll_prepare() }, Ok(true), "{context}");
            // SAFETY: the prepared transfer still holds its slot.
            unsafe { waiter.commit() }.expect("commit");
            world.slots[ALIAS].owner = Some(2);
        }
        let rebinds: Vec<_> = provider
            .rebinds
            .take()
            .iter()
            .map(|rebind| world.account_of(rebind))
            .collect();
        let mut expected = Vec::new();
        expected.extend(holder_commits.then_some(Some(1)));
        expected.extend(waiter_stays.then_some(Some(2)));
        assert_eq!(rebinds, expected, "{context}: rebinds");
        assert_eq!(holder_client.held(), 0, "{context}: holder's waker kept");
        assert_eq!(waiter_client.held(), 0, "{context}: waiter's waker kept");
        world.check_at_rest(&context);
        world.release();
    }
}

type Misuse = fn(ValueTransfer, &Actors);

#[test]
fn a_transfer_taken_out_of_order_panics_and_aborts() {
    let actors = Actors::install();
    let world = World::new(&actors);
    let slot = &world.slots[PROVIDER_SLOT];
    let steps: [(&str, Misuse); 4] = [
        ("acquire before freezing", |mut transfer, _| {
            // SAFETY: the slot outlives the transfer.
            let _ = unsafe { transfer.acquire() };
        }),
        ("commit before acquiring", |mut transfer, _| {
            // SAFETY: as above.
            assert_eq!(unsafe { transfer.poll_freeze() }, Ok(true));
            // SAFETY: as above.
            let _ = unsafe { transfer.commit() };
        }),
        ("bind after acquiring", |mut transfer, actors| {
            // SAFETY: as above.
            assert_eq!(unsafe { transfer.poll_prepare() }, Ok(true));
            transfer.set_destination_binding(Some(actors.bound.binding()));
        }),
        ("bind an actor after acquiring", |mut transfer, actors| {
            // SAFETY: as above.
            assert_eq!(unsafe { transfer.poll_prepare() }, Ok(true));
            // SAFETY: the actor outlives the transfer.
            unsafe { transfer.set_destination_actor(actors.bound.0.ptr()) };
        }),
    ];
    for (context, step) in steps {
        let (source, destination) = (world.owner(Some(0)), world.owner(Some(1)));
        // SAFETY: the slot stays live and unchanged until the transfer drops.
        let transfer =
            unsafe { ValueTransfer::begin(source, destination, slot.layout(), slot.slot()) };
        let outcome = catch_unwind(AssertUnwindSafe(|| step(transfer, &actors)));
        assert!(outcome.is_err(), "{context}: allowed");
        world.check_at_rest(context);
    }
    world.release();
}

#[test]
fn a_commit_whose_source_lacks_the_value_changes_nothing() {
    let actors = Actors::install();
    let world = World::new(&actors);
    let slot = &world.slots[PROVIDER_SLOT];
    // The first account owns the slot.
    let (source, destination) = (world.owner(Some(1)), world.owner(Some(2)));
    // SAFETY: the slot stays live and unchanged until the transfer ends.
    unsafe {
        let transfer = ValueTransfer::prepare(source, destination, slot.layout(), slot.slot())
            .expect("the destination takes the value");
        assert_eq!(transfer.commit(), Err(UNDESCRIBED));
    }
    assert!(slot.providers[0].rebinds.take().is_empty());
    world.check_at_rest("refused commit");
    world.release();
}

/// The identity a receiver supplies names the running task scope, even one
/// that names none, else the running actor, else none.
#[test]
fn a_receiver_supplies_the_identity_of_its_running_scope_or_actor() {
    let actors = Actors::install();
    let current = || Identity::from(current_binding());
    let run = |task_scope| {
        TestExecutionContext::install(HewExecutionContext {
            actor: actors.owner.0.ptr(),
            task_scope,
            ..HewExecutionContext::default()
        })
    };
    let none = Identity {
        turn: ActorIncarnation::NONE,
        rc: None,
    };
    assert_eq!(current(), none);
    let owner = actors.owner.identity();
    let scope = {
        let _running = run(core::ptr::null_mut());
        assert_eq!(current(), owner);
        // SAFETY: a scope without a parent.
        unsafe { hew_checked_scope_new(core::ptr::null_mut()) }
    };
    // SAFETY: the scope is live and this test's alone until it closes.
    unsafe {
        assert_eq!((*scope).actor_turn, owner.turn);
        let binding = actors.bound.binding();
        (*scope).actor_turn = binding.actor_turn;
        (*scope).rc_owner = crate::rc::ScopeOwner::new(binding.rc_owner);
    }
    let running = run(scope);
    assert_eq!(current(), actors.bound.identity());
    // SAFETY: as above.
    unsafe {
        (*scope).actor_turn = ActorIncarnation::NONE;
        (*scope).rc_owner = crate::rc::ScopeOwner::new(None);
    }
    assert_eq!(current(), none);
    drop(running);
    // SAFETY: the scope has no tasks.
    unsafe { hew_checked_scope_close(scope) };
}

#[test]
fn only_an_unaccounted_value_with_nothing_to_visit_skips_its_transfer() {
    static NOTHING: HewManagedValueDescriptor = HewManagedValueDescriptor {
        slot_bytes: 8,
        visit: None,
    };
    let plain = HewValueLayout {
        managed: &raw const NOTHING,
        ..PROVIDER
    };
    let undescribed = HewValueLayout {
        managed: core::ptr::null(),
        ..PROVIDER
    };
    let account = || Some(ValueOwner::new(None));
    for (source, destination) in [
        (None, None),
        (account(), None),
        (None, account()),
        (account(), account()),
    ] {
        let unaccounted = source.is_none() && destination.is_none();
        // SAFETY: each layout is null or live.
        let inert = |layout| unsafe { is_inert(source.as_ref(), destination.as_ref(), layout) };
        assert_eq!(inert(&raw const plain), unaccounted);
        assert!(!inert(&raw const PROVIDER));
        assert!(!inert(&raw const undescribed));
        assert!(!inert(core::ptr::null()));
    }
}

#[test]
fn unchanged_or_unbounded_ownership_does_not_read_value_metadata() {
    let owner = ValueOwner::new(Some(0));
    // SAFETY: these no-op paths must never inspect a slot or descriptor.
    unsafe {
        ValueTransfer::prepare(None, None, core::ptr::null(), core::ptr::null())
            .unwrap()
            .commit()
            .unwrap();
        ValueTransfer::prepare(
            Some(owner.clone()),
            Some(owner),
            core::ptr::null(),
            core::ptr::null(),
        )
        .unwrap()
        .commit()
        .unwrap();
    }
}
