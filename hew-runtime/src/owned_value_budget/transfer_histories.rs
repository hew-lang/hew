//! Transfer histories on the real [`ValueTransfer`], checked against an
//! independent ledger.
//!
//! Each history moves value slots between budget accounts through the
//! production transfer protocol, in the orders its clients use: `begin`, any
//! destination binds (a retained binding or a live actor) and a waker before
//! the first poll, then a commit, or an abort before polling, after the freeze
//! or after acquisition, or the one-call `prepare`. Source and destination may
//! be the same account, and either may be unbounded.
//!
//! The oracle knows only which account owns each slot and which backings each
//! slot reaches. At rest an account holds exactly the backings of the slots it
//! owns, one reference per occurrence and each backing's bytes charged once,
//! with nothing reserved. In flight, a destination holds the value before
//! ownership moves while the source still holds it. A destination refuses
//! exactly the values that cannot fit, including at its limit: a value that
//! fills it exactly is accepted and one a byte over is refused. Within one
//! account only the charge is fixed: the account may hold the value a second
//! time in flight or not. A provider the value reaches is rebound exactly once
//! by a commit that changes its account or supplies a binding, to that account
//! and binding, and never otherwise. Every abort leaves both accounts as they
//! were, and every account is empty once its owners release their slots.

use super::transfer::{destination_binding, destination_owner, DestinationBinding, ValueTransfer};
use super::ValueOwner;
use core::ffi::c_void;
use hew_cabi::managed::{
    HewManagedStorageVisitor, HewManagedValueDescriptor, HewManagedWalkKind, HEAP_EXCEEDED,
    SKIP_DESCENDANTS, TRANSFER_PENDING,
};
use hew_cabi::string::{string_from_str, string_release, string_retain, HewString};
use hew_cabi::value::{HewTypeOwnershipKind, HewValueLayout};
use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::panic::{catch_unwind, AssertUnwindSafe};

/// Account limits. Each holds its starting values; the third, holding a
/// 20-byte field, takes the 6-byte provider exactly to its limit and refuses
/// the 7-byte string by one byte, and a wide value is refused by the second.
const LIMITS: [u64; 3] = [96, 80, 26];

/// Payload bytes a provider value reports for its one backing.
const PROVIDER_BYTES: u64 = 6;

/// The account and execution identity a provider was rebound to.
#[derive(Debug)]
struct Rebind {
    account: Option<ValueOwner>,
    bound: bool,
}

/// A managed value that freezes for a transfer and may report itself pending
/// for a number of prepare passes before it is quiescent.
#[derive(Debug, Default)]
struct Provider {
    pending: Cell<u8>,
    frozen: Cell<bool>,
    /// Commits seen while not frozen; a callback cannot unwind, so it counts.
    unfrozen_commits: Cell<u32>,
    /// Every rebind since the last check.
    rebinds: RefCell<Vec<Rebind>>,
}

unsafe extern "C" fn visit_provider(
    slot: *const c_void,
    visitor: *const HewManagedStorageVisitor,
) -> i32 {
    // SAFETY: the provider layout's slot holds a pointer to its live provider.
    let provider = unsafe { &*slot.cast::<*const Provider>().read() };
    // SAFETY: the walk lends its visitor for this synchronous callback.
    let walk = unsafe { &*visitor };
    match walk.kind {
        HewManagedWalkKind::PrepareTransfer => {
            provider.frozen.set(true);
            let pending = provider.pending.get();
            if pending == 0 {
                0
            } else {
                provider.pending.set(pending - 1);
                TRANSFER_PENDING
            }
        }
        HewManagedWalkKind::CommitTransfer => {
            if !provider.frozen.get() {
                provider
                    .unfrozen_commits
                    .set(provider.unfrozen_commits.get() + 1);
            }
            // SAFETY: the transfer's commit walk lends its own visitor.
            let (account, binding) =
                unsafe { (destination_owner(visitor), destination_binding(visitor)) };
            provider.rebinds.borrow_mut().push(Rebind {
                account,
                bound: binding.is_some(),
            });
            0
        }
        HewManagedWalkKind::ResumeTransfer | HewManagedWalkKind::AbortTransfer => {
            provider.frozen.set(false);
            0
        }
        _ => {
            // SAFETY: the live provider and the walk share this visitor.
            let status = unsafe {
                (walk.storage)(
                    walk.context,
                    core::ptr::from_ref(provider).cast(),
                    PROVIDER_BYTES,
                )
            };
            if status == SKIP_DESCENDANTS {
                0
            } else {
                status
            }
        }
    }
}

static PROVIDER: HewValueLayout = HewValueLayout {
    size: size_of::<*const Provider>(),
    align: align_of::<*const Provider>(),
    ownership_kind: HewTypeOwnershipKind::LayoutManaged,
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
    clone_fn: None,
    drop_fn: None,
    release_start: None,
    code_owner: core::ptr::null(),
    managed: &HewManagedValueDescriptor {
        slot_bytes: 16,
        visit: Some(visit_pair),
    },
};

#[derive(Debug)]
enum Value {
    Text(Box<*mut HewString>),
    Pair(Box<[*mut HewString; 2]>),
    Provider(Box<*const Provider>, Box<Provider>),
}

#[derive(Debug)]
struct Slot {
    value: Value,
    /// Backings this slot reaches and their payload bytes, one entry per
    /// occurrence, as the slot was built.
    backings: Vec<(usize, u64)>,
    owner: Option<usize>,
}

impl Slot {
    fn text(handle: *mut HewString, text: &str, owner: Option<usize>) -> Self {
        Self {
            backings: backing_of(handle, text).into_iter().collect(),
            value: Value::Text(Box::new(handle)),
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
            owner,
        }
    }

    fn provider(owner: Option<usize>) -> Self {
        let provider = Box::<Provider>::default();
        let handle = Box::new(core::ptr::from_ref(&*provider));
        Self {
            backings: vec![(*handle as usize, PROVIDER_BYTES)],
            value: Value::Provider(handle, provider),
            owner,
        }
    }

    fn layout(&self) -> &'static HewValueLayout {
        match self.value {
            Value::Text(_) => &crate::layout_intrinsics::hew_layout_val_string,
            Value::Pair(_) => &PAIR,
            Value::Provider(..) => &PROVIDER,
        }
    }

    fn slot(&self) -> *const c_void {
        match &self.value {
            Value::Text(handle) => (&raw const **handle).cast(),
            Value::Pair(fields) => (&raw const **fields).cast(),
            Value::Provider(handle, _) => (&raw const **handle).cast(),
        }
    }

    fn provider_state(&self) -> Option<&Provider> {
        match &self.value {
            Value::Provider(_, provider) => Some(provider),
            _ => None,
        }
    }
}

/// The backing a string handle reaches: none for the empty string.
fn backing_of(handle: *mut HewString, text: &str) -> Option<(usize, u64)> {
    (!handle.is_null()).then_some((handle as usize, text.len() as u64))
}

/// What one destination bind, waker or both a client supplies between
/// `begin` and the first poll.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Prelude {
    Nothing,
    Waker,
    Unbound,
    WakerThenBinding,
    BindingThenWaker,
    Twice,
    /// A live destination actor, then a waker, as actor construction and
    /// delivery bind them.
    ActorThenWaker,
}

impl Prelude {
    const ALL: [Self; 7] = [
        Self::Nothing,
        Self::Waker,
        Self::Unbound,
        Self::WakerThenBinding,
        Self::BindingThenWaker,
        Self::Twice,
        Self::ActorThenWaker,
    ];

    /// Whether the client supplies a destination, if only to clear it.
    fn binds(self) -> bool {
        !matches!(self, Self::Nothing | Self::Waker)
    }

    /// Whether the last destination supplied names an execution identity; an
    /// account's own identity is unset here.
    fn bound(self) -> bool {
        self.binds() && self != Self::Unbound
    }
}

/// How a transfer ends.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum End {
    AbortUnpolled,
    AbortFrozen,
    AbortAcquired,
    Commit,
    /// The one-call `ValueTransfer::prepare`, committed when it succeeds.
    Prepare,
}

impl End {
    const ALL: [Self; 5] = [
        Self::AbortUnpolled,
        Self::AbortFrozen,
        Self::AbortAcquired,
        Self::Commit,
        Self::Prepare,
    ];
}

#[derive(Clone, Copy, Debug)]
struct Step {
    slot: usize,
    to: Option<usize>,
    prelude: Prelude,
    end: End,
    /// Prepare passes a provider value reports pending in this step.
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
    /// The destination's charge once it takes the value, and its limit, when
    /// the value moves into a different bounded account.
    admission: Option<(u64, u64)>,
    fits: bool,
    /// Polls the transfer waits for a provider it rebinds.
    pending: u32,
}

/// Supply what the client gives a transfer before its first poll.
fn apply_prelude(transfer: &mut ValueTransfer, prelude: Prelude) {
    let binding = || {
        Some(DestinationBinding {
            actor_turn: crate::lifetime::live_actors::ActorIncarnation::NONE,
            rc_owner: None,
        })
    };
    let waker = || crate::wake::blocking::Readiness::new().1;
    match prelude {
        Prelude::Nothing => {}
        Prelude::Waker => transfer.set_waker(waker()),
        Prelude::Unbound => transfer.set_destination_binding(None),
        Prelude::WakerThenBinding => {
            transfer.set_waker(waker());
            transfer.set_destination_binding(binding());
        }
        Prelude::BindingThenWaker => {
            transfer.set_destination_binding(binding());
            transfer.set_waker(waker());
        }
        Prelude::Twice => {
            transfer.set_destination_binding(None);
            transfer.set_destination_binding(binding());
        }
        Prelude::ActorThenWaker => {
            let mut actor = crate::test_actor::stub_actor();
            // SAFETY: the actor lives through the snapshot of its owners.
            unsafe { transfer.set_destination_actor(&raw mut actor) };
            transfer.set_waker(waker());
        }
    }
}

/// Paths a run must reach, so a generator change cannot silently skip one.
#[derive(Debug, Default)]
struct Reach {
    commits: u32,
    same_account_rebound_commits: u32,
    same_account_unbound_commits: u32,
    refusals: u32,
    exact_fits: u32,
    one_byte_over: u32,
    aborts_after_freeze: u32,
    aborts_after_acquire: u32,
    pending_polls: u32,
    bound_rebinds: u32,
    unbound_rebinds: u32,
    into_holder: u32,
    to_unbounded: u32,
    from_unbounded: u32,
    empty_values: u32,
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
            ("refusal", self.refusals),
            ("value filling its destination exactly", self.exact_fits),
            (
                "value one byte over its destination's limit",
                self.one_byte_over,
            ),
            ("abort after freeze", self.aborts_after_freeze),
            ("abort after acquisition", self.aborts_after_acquire),
            ("pending poll", self.pending_polls),
            ("provider rebind to an identity", self.bound_rebinds),
            ("provider rebind to no identity", self.unbound_rebinds),
            (
                "transfer into an account holding a backing",
                self.into_holder,
            ),
            ("transfer to an unbounded owner", self.to_unbounded),
            ("transfer from an unbounded owner", self.from_unbounded),
            ("empty value", self.empty_values),
        ];
        for (path, count) in reached {
            assert!(count > 0, "no history reached: {path}");
        }
    }
}

type Holdings = HashMap<usize, (u64, u64)>;

struct World {
    accounts: [ValueOwner; 3],
    slots: Vec<Slot>,
}

impl World {
    /// One string with an alias in each of the first two accounts, a provider
    /// in the first and a wide string in the second, the empty string
    /// unbounded, and a record whose two fields share one backing in the third.
    fn new() -> Self {
        const SEVEN: &str = "seven77";
        const FIELD: &str = "a twenty-byte field.";
        let wide = "w".repeat(65);
        let accounts = LIMITS.map(|limit| ValueOwner::new(Some(limit)));
        let seven = string_from_str(SEVEN);
        let field = string_from_str(FIELD);
        // SAFETY: each retain adds an owner of a live string.
        let (seven_alias, field_alias) = unsafe { (string_retain(seven), string_retain(field)) };
        let world = Self {
            slots: vec![
                Slot::text(seven, SEVEN, Some(0)),
                Slot::text(seven_alias, SEVEN, Some(1)),
                Slot::text(string_from_str(&wide), &wide, Some(1)),
                Slot::text(string_from_str(""), "", None),
                Slot::pair([(field, FIELD), (field_alias, FIELD)], Some(2)),
                Slot::provider(Some(0)),
            ],
            accounts,
        };
        for slot in &world.slots {
            if let Some(owner) = slot.owner {
                // SAFETY: the slot is live and unchanged for this walk.
                unsafe { world.accounts[owner].acquire_value(slot.layout(), slot.slot()) }
                    .expect("starting values fit their accounts")
                    .commit();
            }
        }
        world.check_ledgers("start", None);
        world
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

    /// While a provider is pending the sender still owns everything and the
    /// provider keeps its gate.
    fn check_pending(&self, plan: &Plan) {
        let context = &plan.context;
        self.check_ledgers(context, None);
        if let Some(provider) = self.slots[plan.step.slot].provider_state() {
            assert!(
                provider.frozen.get(),
                "{context}: provider gate released while pending"
            );
        }
    }

    fn check_at_rest(&self, context: &str) {
        self.check_ledgers(context, None);
        for slot in &self.slots {
            if let Some(provider) = slot.provider_state() {
                assert!(!provider.frozen.get(), "{context}: provider left frozen");
                assert_eq!(
                    provider.unfrozen_commits.get(),
                    0,
                    "{context}: provider committed without being frozen"
                );
            }
        }
    }

    /// What the oracle expects of `step` before it runs.
    fn plan(&self, step: Step) -> Plan {
        let from = self.slots[step.slot].owner;
        let same = from == step.to;
        // Within one account, only a supplied destination changes a provider.
        let rebinds = !same || (step.end != End::Prepare && step.prelude.binds());
        let provider = self.slots[step.slot].provider_state().is_some();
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
            admission,
            fits: admission.is_none_or(|(charge, limit)| charge <= limit),
            pending: if rebinds && provider {
                u32::from(step.pending)
            } else {
                0
            },
        }
    }

    fn run(&mut self, step: Step, reach: &mut Reach) {
        let plan = self.plan(step);
        if let Some(provider) = self.slots[step.slot].provider_state() {
            provider.pending.set(step.pending);
        }
        let (source, destination) = (self.owner(plan.from), self.owner(step.to));
        let (layout, slot) = (self.slots[step.slot].layout(), self.slots[step.slot].slot());
        let committed = if step.end == End::Prepare {
            // SAFETY: the slot stays live and unchanged until commit or drop.
            let prepared = unsafe { ValueTransfer::prepare(source, destination, layout, slot) };
            self.finish_prepare(&plan, prepared, reach)
        } else {
            // SAFETY: the slot stays live and unchanged until commit or drop.
            let mut transfer = unsafe { ValueTransfer::begin(source, destination, layout, slot) };
            apply_prelude(&mut transfer, step.prelude);
            self.finish(&plan, transfer, reach)
        };
        self.check_rebinds(&plan, committed, reach);
        if committed {
            self.record_commit(&plan, reach);
        }
        self.check_at_rest(&plan.context);
    }

    /// The moved provider was rebound once, to its new account and identity,
    /// if the transfer committed and rebinds it; no other provider was.
    fn check_rebinds(&self, plan: &Plan, committed: bool, reach: &mut Reach) {
        let context = &plan.context;
        for (index, slot) in self.slots.iter().enumerate() {
            let Some(provider) = slot.provider_state() else {
                continue;
            };
            let rebinds = provider.rebinds.take();
            if !(committed && plan.rebinds && index == plan.step.slot) {
                assert!(rebinds.is_empty(), "{context}: rebound {rebinds:?}");
                continue;
            }
            let [rebind] = &rebinds[..] else {
                panic!("{context}: rebound {rebinds:?}, not once");
            };
            assert!(
                match (&rebind.account, plan.step.to) {
                    (Some(account), Some(to)) => account.same_account(&self.accounts[to]),
                    (account, to) => account.is_none() && to.is_none(),
                },
                "{context}: rebound to another account"
            );
            assert_eq!(
                rebind.bound,
                plan.step.prelude.bound(),
                "{context}: rebound to another identity"
            );
            if rebind.bound {
                reach.bound_rebinds += 1;
            } else {
                reach.unbound_rebinds += 1;
            }
        }
    }

    /// The one-call `prepare`: commit what it accepts.
    fn finish_prepare(
        &self,
        plan: &Plan,
        prepared: Result<ValueTransfer, i32>,
        reach: &mut Reach,
    ) -> bool {
        let context = &plan.context;
        match prepared {
            Ok(transfer) => {
                admitted(plan, true, reach);
                assert_eq!(plan.pending, 0, "{context}: prepared while pending");
                self.check_in_flight(plan);
                // SAFETY: the prepared transfer still holds its slot.
                unsafe { transfer.commit() }.expect("commit");
                true
            }
            Err(TRANSFER_PENDING) => {
                assert!(
                    plan.pending > 0,
                    "{context}: pending without a pending provider"
                );
                false
            }
            Err(HEAP_EXCEEDED) => {
                admitted(plan, false, reach);
                assert_eq!(plan.pending, 0, "{context}: refused while pending");
                false
            }
            Err(status) => panic!("{context}: prepare failed with {status}"),
        }
    }

    /// End a begun transfer as the step says; true when it committed.
    fn finish(&self, plan: &Plan, mut transfer: ValueTransfer, reach: &mut Reach) -> bool {
        let context = &plan.context;
        match plan.step.end {
            End::AbortUnpolled => false,
            End::AbortFrozen => {
                let mut polls = 0;
                // SAFETY: the slot stays live and unchanged until drop.
                while !unsafe { transfer.poll_freeze() }.expect("freeze") {
                    polls += 1;
                    assert!(polls <= plan.pending, "{context}: freeze never settles");
                    self.check_pending(plan);
                }
                assert_eq!(polls, plan.pending, "{context}: pending freezes");
                reach.pending_polls += polls;
                self.check_ledgers(context, None);
                reach.aborts_after_freeze += 1;
                false
            }
            End::AbortAcquired | End::Commit => {
                let accepted = self.poll_ready(plan, &mut transfer, reach);
                admitted(plan, accepted, reach);
                if !accepted {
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

    /// Poll until the transfer is ready (true) or refused (false).
    fn poll_ready(&self, plan: &Plan, transfer: &mut ValueTransfer, reach: &mut Reach) -> bool {
        let context = &plan.context;
        let mut polls = 0;
        let ready = loop {
            // SAFETY: the slot stays live and unchanged until commit or drop.
            match unsafe { transfer.poll_prepare() } {
                Ok(true) => break true,
                Ok(false) => {
                    polls += 1;
                    assert!(polls <= plan.pending, "{context}: prepare never settles");
                    self.check_pending(plan);
                }
                Err(HEAP_EXCEEDED) => break false,
                Err(status) => panic!("{context}: prepare failed with {status}"),
            }
        };
        assert_eq!(polls, plan.pending, "{context}: pending prepares");
        reach.pending_polls += polls;
        ready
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
        if let Some(provider) = self.slots[slot].provider_state() {
            assert_eq!(
                provider.frozen.get(),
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
                Value::Provider(..) => {}
            }
        }
    }
}

/// Check a destination's answer against the oracle, counting the admission
/// boundaries it reached.
fn admitted(plan: &Plan, accepted: bool, reach: &mut Reach) {
    let context = &plan.context;
    if accepted {
        assert!(plan.fits, "{context}: accepted a value that cannot fit");
    } else {
        assert!(!plan.fits, "{context}: refused a value that fits");
        reach.refusals += 1;
    }
    match plan.admission {
        Some((charge, limit)) if charge == limit => reach.exact_fits += 1,
        Some((charge, limit)) if charge == limit + 1 => reach.one_byte_over += 1,
        _ => {}
    }
}

/// Run one history on a fresh world; a failure names the steps up to the one
/// that failed.
fn history(steps: &[Step], reach: &mut Reach) {
    let ran = Cell::new(0);
    let outcome = catch_unwind(AssertUnwindSafe(|| {
        let mut world = World::new();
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

fn pendings(slot: usize) -> &'static [u8] {
    if slot == PROVIDER_SLOT {
        &[0, 1, 2]
    } else {
        &[0]
    }
}

/// Every step: each slot to each owner, through each prelude and ending.
fn every_step(slots: &[usize], preludes: &[Prelude], ends: &[End]) -> Vec<Step> {
    let mut steps = Vec::new();
    for &slot in slots {
        for to in [None, Some(0), Some(1), Some(2)] {
            for &end in ends {
                for &prelude in preludes {
                    if end == End::Prepare && prelude != Prelude::Nothing {
                        continue;
                    }
                    for &pending in pendings(slot) {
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
    let mut reach = Reach::default();
    for step in every_step(&[0, 1, 2, 3, 4, 5], &Prelude::ALL, &End::ALL) {
        history(&[step], &mut reach);
    }
    reach.assert_all_reached();
}

#[test]
fn every_pair_of_transfers_keeps_each_account_exact() {
    let steps = every_step(
        &[0, 1, 3, 4, 5],
        &[Prelude::Nothing, Prelude::WakerThenBinding],
        &[End::AbortFrozen, End::AbortAcquired, End::Commit],
    );
    let mut reach = Reach::default();
    for &first in &steps {
        for &second in &steps {
            history(&[first, second], &mut reach);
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
    let alphabet = every_step(&[0, 1, 2, 3, 4, 5], &Prelude::ALL, &End::ALL);
    let mut random = SplitMix(0x4D45_4D2D_3038);
    let mut reach = Reach::default();
    for _ in 0..256 {
        let steps: Vec<Step> = (0..48)
            .map(|_| alphabet[random.below(alphabet.len())])
            .collect();
        history(&steps, &mut reach);
    }
    reach.assert_all_reached();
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
