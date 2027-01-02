//! Managed heap ledger and transactional allocation guards used by `ValueOwner`.
use crate::runtime_sync::{Mutex, MutexGuard};
use std::collections::HashMap;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Arc;

/// Count of live `ValueOwner` accounts across the process.
///
/// When zero, no actor or invocation holds a managed heap budget, so
/// `current_owner()` and `invocation_owner()` can return `None` in one
/// `Acquire` load without touching thread-local context or invocation slots.
/// `ValueOwner::new` increments with `Release` before any handle can be
/// published to another thread, and `Account::drop` decrements only after the
/// last `Arc<Account>` handle is released.
static LIVE_VALUE_OWNERS: AtomicUsize = AtomicUsize::new(0);

#[inline]
pub(crate) fn has_live_owners() -> bool {
    LIVE_VALUE_OWNERS.load(Ordering::Acquire) != 0
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct BudgetExceeded {
    pub limit: Option<u64>,
    pub live: u64,
    pub requested: u64,
}

/// A live backing reported by the concrete type's descriptor. Identity is the
/// allocation's stable address, not a value slot, actor role or worker address.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ManagedStorage {
    pub identity: usize,
    pub bytes: u64,
}

#[derive(Clone, Copy, Debug)]
pub(super) struct Retention {
    pub(super) bytes: u64,
    pub(super) references: u64,
    /// The container changes this size without moving, on any worker. A holder
    /// may then read a size from before or after a change, so the size kept
    /// here counts for all of them.
    pub(super) in_place: bool,
}

impl Retention {
    pub(super) const fn new(bytes: u64, references: u64) -> Self {
        Self {
            bytes,
            references,
            in_place: false,
        }
    }

    /// Whether a holder that reports `bytes` means this storage.
    pub(super) const fn holds(&self, bytes: u64) -> bool {
        self.in_place || self.bytes == bytes
    }
}

#[derive(Debug, Default)]
pub(super) struct Ledger {
    pub(super) live: u64,
    pub(super) reserved: u64,
    pub(super) storage: HashMap<usize, Retention>,
    /// Shared storage, by address and size, that pending changes have retired
    /// and still pay for in `reserved`.
    retiring: HashMap<(usize, u64), u64>,
    pub(super) cleanup: CleanupWindow,
}

impl Ledger {
    /// What taking in this storage adds to the account's use. An alias of
    /// storage that a pending change is retiring is paid for by that change.
    pub(super) fn charge_of(&self, identity: usize, bytes: u64) -> u64 {
        if self.retiring.contains_key(&(identity, bytes)) {
            0
        } else {
            bytes
        }
    }

    /// The bytes that both a pending change and a held value account for.
    fn counted_twice(&self) -> u64 {
        self.retiring
            .keys()
            .filter(|(identity, bytes)| {
                self.storage
                    .get(identity)
                    .is_some_and(|held| held.bytes == *bytes)
            })
            .map(|(_, bytes)| bytes)
            .sum()
    }
}

/// The fault cleanup window of one account. It is open while a fault that
/// began in this account's frames is unsettled, or while a crashed
/// incarnation's terminal cleanup runs; the end of terminal cleanup closes it
/// for good.
#[derive(Debug, Default)]
pub(super) struct CleanupWindow {
    faults: u64,
    terminal: bool,
    ended: bool,
    balance: Balance,
}

/// Whether an account must be empty when its last holder goes.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
enum Balance {
    /// Checked cleanup hasn't released what the actor owned. An actor that
    /// skips it drops its state uncounted.
    #[default]
    Open,
    Due,
    /// A trap unwound a turn, whose frames never released their values.
    Lost,
}

impl CleanupWindow {
    pub(super) fn is_open(&self) -> bool {
        !self.ended && (self.faults != 0 || self.terminal)
    }
}

/// One unsettled fault's claim on its account's cleanup window. A fault
/// carries it from where it begins until recovery or disposal; it does not
/// keep the account alive.
#[derive(Debug)]
pub struct CleanupReserve(std::sync::Weak<Account>);

impl Drop for CleanupReserve {
    fn drop(&mut self) {
        if let Some(account) = self.0.upgrade() {
            let owner = ValueOwner(account);
            let mut ledger = owner.ledger();
            ledger.cleanup.faults = ledger.cleanup.faults.saturating_sub(1);
        }
    }
}

#[derive(Debug)]
pub(super) struct Account {
    pub(super) limit: Option<u64>,
    pub(super) ledger: Mutex<Ledger>,
    pub(super) incarnation: std::sync::OnceLock<crate::lifetime::live_actors::ActorIncarnation>,
}

/// Decrement the live-owner counter when the last `Arc<Account>` drops, and
/// verify in debug builds that a bounded actor released all charges.
impl Drop for Account {
    fn drop(&mut self) {
        LIVE_VALUE_OWNERS.fetch_sub(1, Ordering::Release);
        #[cfg(all(debug_assertions, not(test)))]
        {
            let Some(actor) = self.incarnation.get() else {
                return;
            };
            let ledger = self
                .ledger
                .get_mut()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            if ledger.cleanup.balance != Balance::Due {
                return;
            }
            if ledger.live != 0 || ledger.reserved != 0 || !ledger.storage.is_empty() {
                eprintln!(
                    "fatal: actor {} ended with {} byte(s) charged and {} reserved: {:?}",
                    actor.actor_id(),
                    ledger.live,
                    ledger.reserved,
                    ledger.storage,
                );
                std::process::abort();
            }
        }
    }
}

/// Stable actor-incarnation identity, independent of its current worker.
/// The caller represents an unbounded actor with `None`, avoiding an account
/// allocation and any descriptor walk on ordinary unbounded retain/release.
#[derive(Clone, Debug)]
pub struct ValueOwner(pub(super) Arc<Account>);

/// Whether every actor and `main` has an account.
///
/// A debug runtime does that under `HEW_ACCOUNT_EVERYTHING`, so that any
/// program shows a value that changes its owner, or enters from outside Hew,
/// without changing or joining an account.
pub(crate) fn account_everything() -> bool {
    static EVERYTHING: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    cfg!(debug_assertions)
        && *EVERYTHING.get_or_init(|| std::env::var_os("HEW_ACCOUNT_EVERYTHING").is_some())
}

impl ValueOwner {
    #[must_use]
    pub fn new(limit: Option<u64>) -> Self {
        LIVE_VALUE_OWNERS.fetch_add(1, Ordering::Release);
        Self(Arc::new(Account {
            limit,
            ledger: Mutex::new(Ledger::default()),
            incarnation: std::sync::OnceLock::new(),
        }))
    }

    pub(crate) fn ptr_eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }

    /// The account of a new actor, when it has a limit.
    pub(crate) fn for_actor(limit: Option<u64>) -> Option<Self> {
        if account_everything() {
            return Some(Self::new(limit));
        }
        limit.map(|limit| Self::new(Some(limit)))
    }

    /// The account of code that no actor runs, such as `main`: none, but
    /// under `HEW_ACCOUNT_EVERYTHING`.
    pub(crate) fn for_root() -> Option<Self> {
        static ROOT: std::sync::OnceLock<ValueOwner> = std::sync::OnceLock::new();
        account_everything().then(|| ROOT.get_or_init(|| Self::new(None)).clone())
    }

    pub(super) fn ledger(&self) -> MutexGuard<'_, Ledger> {
        self.0
            .ledger
            .lock()
            .expect("managed value account lock poisoned")
    }

    #[must_use]
    pub fn live_bytes(&self) -> u64 {
        self.ledger().live
    }

    /// The bytes a new allocation may take now, or `None` when unbounded.
    #[must_use]
    pub fn headroom(&self) -> Option<u64> {
        let ledger = self.ledger();
        super::budget_limit::window_limit(self.0.limit, ledger.cleanup.is_open())
            .map(|limit| limit.saturating_sub(ledger.live.saturating_add(ledger.reserved)))
    }

    /// Move an exclusive shallow payload charge into its new storage carriers.
    /// Typed descendants retain their existing edges; the total charge never
    /// changes, so a queue pop succeeds even when the account is at its limit.
    ///
    /// # Errors
    /// Returns `UNDESCRIBED` for stale, shared, colliding or unequal geometry.
    pub(crate) fn repartition_backing(
        &self,
        source: ManagedStorage,
        replacements: &[ManagedStorage],
    ) -> Result<(), i32> {
        use hew_cabi::managed::UNDESCRIBED;
        let mut identities = std::collections::HashSet::new();
        let mut total = 0_u64;
        for replacement in replacements {
            if replacement.identity == 0 || !identities.insert(replacement.identity) {
                return Err(UNDESCRIBED);
            }
            total = total.checked_add(replacement.bytes).ok_or(UNDESCRIBED)?;
        }
        if total != source.bytes {
            return Err(UNDESCRIBED);
        }
        let mut ledger = self.ledger();
        if !ledger
            .storage
            .get(&source.identity)
            .is_some_and(|held| held.bytes == source.bytes && held.references == 1)
            || replacements.iter().any(|replacement| {
                replacement.identity != source.identity
                    && ledger.storage.contains_key(&replacement.identity)
            })
        {
            return Err(UNDESCRIBED);
        }
        ledger.storage.remove(&source.identity);
        for replacement in replacements {
            ledger
                .storage
                .insert(replacement.identity, Retention::new(replacement.bytes, 1));
        }
        Ok(())
    }

    pub(super) fn check(&self, ledger: &Ledger, bytes: u64) -> Result<(), BudgetExceeded> {
        let limit = super::budget_limit::window_limit(self.0.limit, ledger.cleanup.is_open());
        let reserved = ledger.reserved - ledger.counted_twice();
        if super::budget_limit::admits(ledger.live, reserved, bytes, limit) {
            Ok(())
        } else {
            Err(BudgetExceeded {
                limit: self.0.limit,
                live: ledger.live,
                requested: bytes,
            })
        }
    }

    /// Open this account's cleanup window for one fault leaving a frame.
    /// Every claim shares one reserve; the window closes when the last claim
    /// is settled. An unbounded or ended account has no window.
    #[must_use]
    pub fn claim_cleanup_reserve(&self) -> Option<CleanupReserve> {
        self.0.limit?;
        let mut ledger = self.ledger();
        if ledger.cleanup.ended {
            return None;
        }
        ledger.cleanup.faults += 1;
        Some(CleanupReserve(Arc::downgrade(&self.0)))
    }

    /// A crashed incarnation's terminal cleanup runs inside the window.
    pub fn begin_terminal_cleanup(&self) {
        self.ledger().cleanup.terminal = true;
    }

    /// The end of terminal cleanup closes the window for good. An account
    /// left above its limit admits nothing until it falls below it again.
    pub fn end_terminal_cleanup(&self) {
        self.ledger().cleanup.ended = true;
    }

    /// Checked cleanup has released what the actor owned.
    pub(crate) fn settle(&self) {
        let balance = &mut self.ledger().cleanup.balance;
        if *balance == Balance::Open {
            *balance = Balance::Due;
        }
    }

    /// A trap unwound a turn, and the values in its frames are lost.
    pub(crate) fn lose_turn(&self) {
        self.ledger().cleanup.balance = Balance::Lost;
    }

    #[must_use]
    pub fn cleanup_reserve_open(&self) -> bool {
        self.ledger().cleanup.is_open()
    }

    /// Acquire an entire typed ownership graph atomically. Repeated backing
    /// identities add references but charge their payload once. No language
    /// callback runs while the account lock is held.
    /// # Errors
    /// Returns a quota refusal if the complete acquisition cannot fit.
    pub fn acquire(&self, storage: &[ManagedStorage]) -> Result<Acquisition, BudgetExceeded> {
        let pending = storage_counts(storage);
        let mut ledger = self.ledger();
        let bytes = additional_bytes(&ledger, &pending).ok_or(BudgetExceeded {
            limit: self.0.limit,
            live: ledger.live,
            requested: u64::MAX,
        })?;
        let charge = pending
            .iter()
            .filter(|(identity, _)| !ledger.storage.contains_key(identity))
            .map(|(identity, acquired)| ledger.charge_of(*identity, acquired.bytes))
            .sum();
        self.check(&ledger, charge)?;
        insert_storage(&mut ledger, pending);
        ledger.live += bytes;
        Ok(Acquisition {
            owner: self.clone(),
            storage: smallvec::SmallVec::from_slice(storage),
            committed: false,
        })
    }

    /// End one backing edge after its typed children finish semantic release.
    /// The caller supplies the same canonical capacity used for acquisition.
    pub(crate) fn release_backing(&self, identity: *const std::ffi::c_void, bytes: u64) {
        self.release(&[ManagedStorage {
            identity: identity as usize,
            bytes,
        }]);
    }

    /// Release exactly the graph whose ownership obligation has ended, even
    /// when cleanup runs on a different worker from the acquisition.
    /// # Panics
    /// Panics if a backing, capacity or reference count differs from its retained ownership.
    pub fn release(&self, storage: &[ManagedStorage]) {
        match storage {
            [backing] if backing.identity != 0 => {
                let release = Retention::new(backing.bytes, 1);
                self.release_counts(std::iter::once((&backing.identity, &release)));
            }
            _ => self.release_counts(storage_counts(storage).iter()),
        }
    }

    fn release_counts<'a>(
        &self,
        pending: impl Iterator<Item = (&'a usize, &'a Retention)> + Clone,
    ) {
        let mut ledger = self.ledger();
        // Validate every backing before refunding the first one.
        for (identity, release) in pending.clone() {
            let retained = ledger
                .storage
                .get(identity)
                .expect("unrelated managed storage release");
            assert!(
                retained.holds(release.bytes),
                "managed backing capacity changed without reservation"
            );
            assert!(
                retained.references >= release.references,
                "managed reference underflow"
            );
        }
        for (identity, release) in pending {
            let retained = ledger.storage.get_mut(identity).unwrap();
            retained.references -= release.references;
            if retained.references == 0 {
                let bytes = retained.bytes;
                ledger.storage.remove(identity);
                ledger.live -= bytes;
            }
        }
    }

    /// A refused recipient acquisition leaves the sender's ownership intact.
    /// Commit the destination before disposing the original request according
    /// to the actor operation's established admission/completion contract.
    /// # Errors
    /// Returns the destination quota refusal, leaving source ownership intact.
    pub fn transfer(
        &self,
        destination: &Self,
        storage: &[ManagedStorage],
    ) -> Result<(), BudgetExceeded> {
        if Arc::ptr_eq(&self.0, &destination.0) {
            return Ok(());
        }
        let acquired = destination.acquire(storage)?;
        self.release(storage);
        acquired.commit();
        Ok(())
    }

    /// Reserve exact new payload capacity before allocating private storage.
    /// The descriptor's post-construction walk supplies its actual identities.
    /// # Errors
    /// Returns a quota refusal if the additional payload cannot fit.
    pub fn reserve_new(&self, bytes: u64) -> Result<StorageReservation, BudgetExceeded> {
        let mut ledger = self.ledger();
        self.check(&ledger, bytes)?;
        ledger.reserved += bytes;
        Ok(StorageReservation {
            owner: self.clone(),
            bytes,
            committed: false,
        })
    }

    /// Reserve one container replacement without holding the ledger while
    /// typed copy callbacks execute. Unique growth credits existing capacity;
    /// COW retains old storage until the final replacement commits.
    ///
    /// # Errors
    /// Returns the unchanged account's budget refusal when growth will not fit.
    /// # Panics
    /// Panics if `old` does not describe this owner's current backing.
    pub fn prepare_backing_change(
        &self,
        old: Option<ManagedStorage>,
        bytes: u64,
        unique: bool,
    ) -> Result<BackingChange, BudgetExceeded> {
        match old {
            Some(old) => self.prepare_backing_replacement(&[(old, unique)], bytes),
            None => self.prepare_backing_replacement(&[], bytes),
        }
    }

    /// Reserve a replacement that retires several flat backing interests.
    /// They leave the ledger here, with their bytes held by the reservation,
    /// because the mutation frees them before it commits: another thread can
    /// then build a value at the same address and move it into this account.
    /// An abandoned change puts them back.
    ///
    /// Each boolean permits credit for an allocation moved without a semantic
    /// copy. Credit applies once per identity and only when all its interests
    /// retire; surviving aliases and COW copies keep the old payload charged.
    ///
    /// # Errors
    /// Returns a budget refusal without retiring any input interest.
    /// # Panics
    /// Panics if an input does not describe its current owned backing or
    /// requests more interests than the account retains.
    pub fn prepare_backing_replacement(
        &self,
        retired: &[(ManagedStorage, bool)],
        bytes: u64,
    ) -> Result<BackingChange, BudgetExceeded> {
        self.prepare_change(retired, bytes, false)
    }

    /// Reserve another payload size for a backing that keeps its allocation.
    /// Its interest stays in the ledger until the commit, so its other
    /// holders can come and go while the change waits.
    ///
    /// # Errors
    /// Returns the unchanged account's budget refusal when growth will not fit.
    /// # Panics
    /// Panics if `storage` does not describe this owner's current backing.
    pub(crate) fn prepare_in_place_change(
        &self,
        storage: ManagedStorage,
        bytes: u64,
    ) -> Result<BackingChange, BudgetExceeded> {
        self.prepare_change(&[(storage, true)], bytes, true)
    }

    fn prepare_change(
        &self,
        retired: &[(ManagedStorage, bool)],
        bytes: u64,
        in_place: bool,
    ) -> Result<BackingChange, BudgetExceeded> {
        let old: Vec<_> = retired.iter().map(|(storage, _)| *storage).collect();
        let counts = storage_counts(&old);
        let mut ledger = self.ledger();
        let mut credit = 0_u64;
        let mut shared = Vec::new();
        for (identity, interests) in &counts {
            let held = ledger
                .storage
                .get(identity)
                .expect("unowned managed mutation");
            assert_eq!(held.bytes, interests.bytes);
            assert!(interests.references <= held.references);
            // A change in place replaces the size for every holder.
            if !in_place && interests.references != held.references {
                continue;
            }
            if retired
                .iter()
                .filter(|(storage, _)| storage.identity == *identity)
                .any(|(_, allow_credit)| !*allow_credit)
            {
                shared.push((*identity, held.bytes));
            } else {
                credit = credit
                    .checked_add(held.bytes)
                    .expect("invalid backing credit");
            }
        }
        let reserved = bytes.saturating_sub(credit);
        self.check(&ledger, reserved)?;
        let retired = if in_place {
            shared.clear();
            for identity in counts.keys() {
                ledger.storage.get_mut(identity).unwrap().in_place = true;
            }
            0
        } else {
            for storage in &shared {
                *ledger.retiring.entry(*storage).or_default() += 1;
            }
            retire_interests(&mut ledger, &old)
        };
        ledger.reserved += reserved + retired;
        Ok(BackingChange {
            owner: self.clone(),
            old,
            bytes,
            reserved,
            retired,
            shared,
            in_place,
            committed: false,
        })
    }

    /// Reserve a unique backing's growth before its allocator can relocate it.
    /// Native COW uniqueness remains the container's authority; a retained
    /// alias also refuses this path and must acquire a distinct backing.
    /// # Errors
    /// Returns shared-storage or quota refusal without changing the backing.
    /// # Panics
    /// Panics if the supplied backing identity or capacity is stale.
    pub fn prepare_resize(
        &self,
        storage: ManagedStorage,
        bytes: u64,
    ) -> Result<ResizePermit<'_>, ResizeError> {
        let mut ledger = self.ledger();
        let retained = ledger
            .storage
            .get(&storage.identity)
            .expect("unowned resize");
        assert_eq!(
            retained.bytes, storage.bytes,
            "stale managed backing capacity"
        );
        if retained.references != 1 {
            return Err(ResizeError::SharedStorage);
        }
        let growth = bytes.saturating_sub(storage.bytes);
        self.check(&ledger, growth).map_err(ResizeError::Exceeded)?;
        ledger.reserved += growth;
        Ok(ResizePermit {
            ledger,
            storage,
            bytes,
            reserved: growth,
            committed: false,
        })
    }
}

fn storage_counts(storage: &[ManagedStorage]) -> HashMap<usize, Retention> {
    let mut pending = HashMap::<usize, Retention>::new();
    for backing in storage {
        if backing.identity == 0 && backing.bytes == 0 {
            continue;
        }
        assert_ne!(
            backing.identity, 0,
            "nonempty managed backing has no identity"
        );
        let retained = pending
            .entry(backing.identity)
            .or_insert(Retention::new(backing.bytes, 0));
        assert_eq!(
            retained.bytes, backing.bytes,
            "inconsistent typed backing capacity"
        );
        retained.references = retained
            .references
            .checked_add(1)
            .expect("managed reference overflow");
    }
    pending
}

fn additional_bytes(ledger: &Ledger, pending: &HashMap<usize, Retention>) -> Option<u64> {
    pending
        .iter()
        .try_fold(0_u64, |bytes, (identity, acquired)| {
            if let Some(retained) = ledger.storage.get(identity) {
                assert!(
                    retained.holds(acquired.bytes),
                    "managed backing capacity changed without reservation"
                );
                Some(bytes)
            } else {
                bytes.checked_add(acquired.bytes)
            }
        })
}

/// End one interest for each of `storage`, and return the bytes no interest
/// keeps any more.
fn retire_interests(ledger: &mut Ledger, storage: &[ManagedStorage]) -> u64 {
    let mut retired = 0;
    for old in storage {
        let entry = ledger
            .storage
            .get_mut(&old.identity)
            .expect("lost managed backing");
        entry.references -= 1;
        if entry.references == 0 {
            ledger.storage.remove(&old.identity);
            ledger.live -= old.bytes;
            retired += old.bytes;
        }
    }
    retired
}

fn insert_storage(ledger: &mut Ledger, pending: HashMap<usize, Retention>) {
    for (identity, acquired) in pending {
        let retained = ledger
            .storage
            .entry(identity)
            .or_insert(Retention::new(acquired.bytes, 0));
        retained.references = retained
            .references
            .checked_add(acquired.references)
            .expect("managed reference overflow");
    }
}

/// Container backing replacement. Typed child edges move with the existing
/// elements; only the changed backing edge is replaced by this permit.
#[derive(Debug)]
pub struct BackingChange {
    owner: ValueOwner,
    old: Vec<ManagedStorage>,
    bytes: u64,
    reserved: u64,
    /// The bytes whose last interest this change has retired.
    retired: u64,
    /// The part of that storage which something else may still share.
    shared: Vec<(usize, u64)>,
    in_place: bool,
    committed: bool,
}
impl BackingChange {
    /// Give back what the change held while it was pending.
    fn settle(&self, ledger: &mut Ledger) {
        ledger.reserved -= self.reserved + self.retired;
        for storage in &self.shared {
            let changes = ledger.retiring.get_mut(storage).expect("retiring storage");
            *changes -= 1;
            if *changes == 0 {
                ledger.retiring.remove(storage);
            }
        }
    }

    /// Publish the replacement backing after the reserved mutation succeeds.
    /// # Panics
    /// Panics if its actual identity contradicts the reserved storage plan.
    pub fn commit(mut self, identity: usize) {
        let mut ledger = self.owner.ledger();
        self.settle(&mut ledger);
        if self.in_place {
            assert_eq!(identity, self.old[0].identity, "backing changed its place");
            // A move inside the account can briefly hold it twice.
            let held = ledger
                .storage
                .get_mut(&identity)
                .expect("lost managed backing");
            let before = std::mem::replace(&mut held.bytes, self.bytes);
            ledger.live = ledger.live - before + self.bytes;
            self.committed = true;
            return;
        }
        let new = storage_counts(&[ManagedStorage {
            identity,
            bytes: self.bytes,
        }]);
        let added = additional_bytes(&ledger, &new).expect("invalid managed replacement");
        // A reservation admitted inside a cleanup window that has closed since
        // commits within its plan even though the plain limit now refuses it.
        assert!(
            added <= self.reserved + self.retired || self.owner.check(&ledger, added).is_ok(),
            "reserved managed replacement exceeded its plan"
        );
        ledger.live += added;
        insert_storage(&mut ledger, new);
        self.committed = true;
    }
}
impl Drop for BackingChange {
    fn drop(&mut self) {
        if !self.committed {
            let mut ledger = self.owner.ledger();
            self.settle(&mut ledger);
            if !self.in_place {
                let old = storage_counts(&self.old);
                ledger.live += additional_bytes(&ledger, &old).expect("restored storage");
                insert_storage(&mut ledger, old);
            }
        }
    }
}

/// A pre-commit acquisition. Refusing the surrounding ownership transition
/// releases every acquired reference, including aliases, without partial state.
#[derive(Debug)]
pub struct Acquisition {
    pub(super) owner: ValueOwner,
    pub(super) storage: smallvec::SmallVec<[ManagedStorage; 1]>,
    pub(super) committed: bool,
}
impl Acquisition {
    pub fn commit(mut self) {
        self.committed = true;
    }
}
impl Drop for Acquisition {
    fn drop(&mut self) {
        if !self.committed {
            self.owner.release(&self.storage);
        }
    }
}

#[derive(Debug)]
pub struct StorageReservation {
    pub(super) owner: ValueOwner,
    pub(super) bytes: u64,
    pub(super) committed: bool,
}
impl StorageReservation {
    /// Publish only already-reserved new payload. Identity sharing discovered
    /// by the actual typed walk refunds the unused part of the reservation.
    /// # Panics
    /// Panics if the published payload exceeds its reservation or changes retained backing geometry.
    pub fn commit(mut self, storage: &[ManagedStorage]) {
        let pending = storage_counts(storage);
        let mut ledger = self.owner.ledger();
        let bytes = additional_bytes(&ledger, &pending).expect("reserved payload overflow");
        assert!(
            bytes <= self.bytes,
            "typed allocation exceeded its reserved payload"
        );
        ledger.reserved -= self.bytes;
        ledger.live += bytes;
        insert_storage(&mut ledger, pending);
        self.committed = true;
    }
}
impl Drop for StorageReservation {
    fn drop(&mut self) {
        if !self.committed {
            self.owner.ledger().reserved -= self.bytes;
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ResizeError {
    Exceeded(BudgetExceeded),
    SharedStorage,
}

#[derive(Debug)]
pub struct ResizePermit<'a> {
    // Keep same-owner admission from adding an alias between uniqueness
    // preflight and relocation. Allocator work runs no language callbacks.
    ledger: MutexGuard<'a, Ledger>,
    storage: ManagedStorage,
    bytes: u64,
    reserved: u64,
    committed: bool,
}
impl ResizePermit<'_> {
    /// # Panics
    /// Panics if the reserved backing changed ownership or its replacement identity collides.
    pub fn commit(mut self, identity: usize) {
        let ledger = &mut self.ledger;
        let previous = ledger
            .storage
            .remove(&self.storage.identity)
            .expect("resized backing lost its owner");
        assert_eq!(
            previous.references, 1,
            "resized backing acquired another alias"
        );
        ledger.reserved -= self.reserved;
        ledger.live = ledger.live - previous.bytes + self.bytes;
        if self.bytes != 0 {
            assert_ne!(identity, 0, "resized backing has no identity");
            assert!(
                ledger
                    .storage
                    .insert(identity, Retention::new(self.bytes, 1))
                    .is_none(),
                "resize collided with retained storage"
            );
        }
        self.committed = true;
    }
}
impl Drop for ResizePermit<'_> {
    fn drop(&mut self) {
        if !self.committed {
            self.ledger.reserved -= self.reserved;
        }
    }
}
