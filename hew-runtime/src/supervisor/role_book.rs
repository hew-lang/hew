//! One supervisor incarnation's roles: which incarnation each slot holds, and
//! which it held last.
//!
//! What a role is doing, and whether it comes back, is the tree's to say
//! ([`Tree`]). A reader that joins the two holds the book lock while it asks
//! the tree, and an install or an end changes both under it, so no reader
//! sees one without the other.

use std::sync::{Arc, Mutex, MutexGuard, OnceLock};

use crate::actor_native::NativeWaitTarget;
use crate::lifetime::live_actors::ActorIncarnation;
use crate::lifetime::local_handles::{HewLocalPidId, RoleOwner};
use crate::monitor::TerminalMonitorReason;
use crate::supervision::{self, NodeId, RoleIx};
use crate::util::MutexExt;

use super::role::Ruling;
use super::tree::Tree;
use super::ChildSlotReason;

/// The incarnation a slot holds.
#[derive(Clone, Debug)]
pub(crate) enum Occupant {
    /// An actor role's child, with the completion `stopped` waits for.
    Actor {
        actor: ActorIncarnation,
        target: Option<NativeWaitTarget>,
    },
    /// A nested role's supervisor: its token, its own book and the completion
    /// `stopped` waits for.
    Nested {
        token: HewLocalPidId,
        book: Arc<RoleBook>,
        target: Option<NativeWaitTarget>,
    },
}

impl Occupant {
    pub(crate) fn target(&self) -> Option<NativeWaitTarget> {
        match self {
            Self::Actor { target, .. } | Self::Nested { target, .. } => target.clone(),
        }
    }

    /// The actor incarnation an actor role holds.
    pub(crate) fn actor(&self) -> Option<ActorIncarnation> {
        match self {
            Self::Actor { actor, .. } => Some(*actor),
            Self::Nested { .. } => None,
        }
    }

    /// The supervisor a nested role holds.
    pub(crate) fn supervisor(&self) -> Option<RoleOwner> {
        match self {
            Self::Nested { token, book, .. } => Some(RoleOwner {
                token: *token,
                book: Arc::clone(book),
            }),
            Self::Actor { .. } => None,
        }
    }

    pub(crate) fn token(&self) -> HewLocalPidId {
        match self {
            Self::Actor { actor, .. } => actor.token(),
            Self::Nested { token, .. } => *token,
        }
    }
}

/// One declared role.
#[derive(Clone, Debug)]
pub(crate) struct RoleState {
    /// The role in its tree.
    role: RoleIx,
    /// A set member's role token is its generation across restarts. An
    /// unpublished member or one held by direct handles has no role yet.
    member: Option<HewLocalPidId>,
    /// The incarnation the slot holds.
    occupant: Option<Occupant>,
    /// The incarnation that last held the slot, kept once it leaves so a role
    /// path through a vacancy still reaches it.
    last: Option<Occupant>,
    /// The last supervisor made for a nested role, also one that is still
    /// under construction.
    below: Option<RoleOwner>,
    /// The end of the last incarnation that left.
    left: Option<NativeWaitTarget>,
    /// How that incarnation ended.
    ended: Option<TerminalMonitorReason>,
}

impl RoleState {
    pub(crate) fn new(role: RoleIx) -> Self {
        Self {
            role,
            member: None,
            occupant: None,
            last: None,
            below: None,
            left: None,
            ended: None,
        }
    }

    pub(super) fn for_member(mut self) -> Self {
        self.member = Some(HewLocalPidId::INVALID);
        self
    }

    pub(crate) fn occupant_or_last(&self) -> Option<&Occupant> {
        self.occupant.as_ref().or(self.last.as_ref())
    }

    pub(super) fn install(&mut self, occupant: Occupant) {
        self.last = Some(occupant.clone());
        self.occupant = Some(occupant);
    }
}

/// Which slot space a role is in.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Slot {
    pub(crate) index: u32,
    pub(crate) nested: bool,
    /// Only handle-based access carries a generation. Internal supervisor
    /// events already address the current occupant by incarnation.
    generation: HewLocalPidId,
}

impl Slot {
    pub(crate) const fn actor(index: u32) -> Self {
        Self::new(index, false)
    }

    pub(crate) const fn nested(index: u32) -> Self {
        Self::new(index, true)
    }

    pub(crate) const fn new(index: u32, nested: bool) -> Self {
        Self {
            index,
            nested,
            generation: HewLocalPidId::INVALID,
        }
    }

    pub(crate) const fn through(mut self, token: HewLocalPidId) -> Self {
        self.generation = token;
        self
    }

    pub(crate) fn retired_end(self) -> Option<TerminalMonitorReason> {
        crate::lifetime::local_handles::retired_member_end(self.generation)
    }

    fn matches(self, state: &RoleState) -> bool {
        self.generation == HewLocalPidId::INVALID
            || state.member.is_none_or(|member| member == self.generation)
    }
}

#[derive(Default, Debug)]
pub(crate) struct Roles {
    actors: Vec<RoleState>,
    /// Published set members indexed by actor slot. The book outlives start
    /// admission, so a sibling can still observe membership during teardown.
    membership: Vec<Option<usize>>,
    nested: Vec<RoleState>,
    /// The declared roles of the supervisor this one replaces, until its own
    /// are declared.
    replaced: Option<Box<Roles>>,
}

impl Roles {
    fn list(&self, nested: bool) -> &Vec<RoleState> {
        if nested {
            &self.nested
        } else {
            &self.actors
        }
    }

    fn list_mut(&mut self, nested: bool) -> &mut Vec<RoleState> {
        if nested {
            &mut self.nested
        } else {
            &mut self.actors
        }
    }

    pub(crate) fn get(&self, slot: Slot) -> Option<&RoleState> {
        self.list(slot.nested)
            .get(slot.index as usize)
            .filter(|state| slot.matches(state))
    }

    pub(super) fn get_mut(&mut self, slot: Slot) -> Option<&mut RoleState> {
        self.list_mut(slot.nested)
            .get_mut(slot.index as usize)
            .filter(|state| slot.matches(state))
    }

    /// Take the incarnation `token`, which `ended`, out of `role`.
    pub(super) fn vacate(
        &mut self,
        role: RoleIx,
        token: HewLocalPidId,
        ended: TerminalMonitorReason,
    ) {
        let Some(state) = self
            .actors
            .iter_mut()
            .chain(&mut self.nested)
            .find(|state| state.role == role)
        else {
            return;
        };
        if state
            .occupant
            .as_ref()
            .is_some_and(|held| held.token() == token)
        {
            state.left = state.occupant.take().and_then(|held| held.target());
            state.ended = Some(ended);
        }
    }

    /// Publish an installed member. Restarting its role keeps its place until
    /// the role is gone.
    pub(super) fn publish_member(&mut self, index: usize, set: usize) {
        if index >= self.membership.len() {
            self.membership.resize(index + 1, None);
        }
        self.membership[index] = Some(set);
    }
}

/// The roles of one supervisor incarnation.
#[derive(Debug)]
pub(crate) struct RoleBook {
    roles: Mutex<Roles>,
    /// The tree its supervisor is part of, and its place there.
    pub(crate) tree: Arc<Tree>,
    pub(crate) node: NodeId,
    /// Stable declaration-to-slot projection, retained after the owner stops.
    pub(super) declarations: OnceLock<Vec<Option<u32>>>,
}

impl RoleBook {
    pub(crate) fn new(tree: Arc<Tree>, node: NodeId) -> Self {
        Self {
            roles: Mutex::default(),
            tree,
            node,
            declarations: OnceLock::new(),
        }
    }

    pub(super) fn lock(&self) -> MutexGuard<'_, Roles> {
        self.roles.lock_or_recover()
    }

    /// The members of `set` that run or come back.
    pub(super) fn member_count(&self, set: usize) -> i64 {
        let roles = self.lock();
        let members = roles
            .membership
            .iter()
            .zip(&roles.actors)
            .filter(|(member, _)| **member == Some(set));
        self.tree.read(|forest| {
            members
                .filter(|(_, state)| {
                    forest.own_ruling(self.node, state.role) != supervision::Ruling::Gone
                })
                .fold(0, |count, _| count + 1)
        })
    }

    /// Declare one more role and return its index. A role of a supervisor that
    /// replaces another carries on from the one it had there.
    pub(crate) fn declare(&self, nested: bool, mut state: RoleState) -> u32 {
        let mut roles = self.lock();
        let index = roles.list(nested).len();
        if let Some(before) = roles
            .replaced
            .as_mut()
            .filter(|_| state.member.is_none())
            .and_then(|replaced| replaced.list_mut(nested).get_mut(index))
        {
            state.last = before.last.take();
            state.below = before.below.take();
            state.left = before.left.take();
            state.ended = before.ended.take();
        }
        let list = roles.list_mut(nested);
        list.push(state);
        u32::try_from(list.len() - 1).unwrap_or(u32::MAX)
    }

    /// Let the roles of `made`, the supervisor made for the nested role `slot`,
    /// carry on from those of the one made before it.
    pub(super) fn carry_on(&self, slot: Slot, made: &RoleBook) {
        let before = self.lock().get(slot).and_then(|state| state.below.clone());
        let Some(before) = before else {
            return;
        };
        let replaced = {
            let roles = before.book.lock();
            let declared = |list: &[RoleState]| {
                let single = |state: &&RoleState| state.member.is_none();
                list.iter().take_while(single).cloned().collect()
            };
            Roles {
                actors: declared(&roles.actors),
                nested: declared(&roles.nested),
                ..Roles::default()
            }
        };
        made.lock().replaced = Some(Box::new(replaced));
    }

    /// Reach the roles below the nested role `slot` through `made`, which has
    /// declared them.
    pub(super) fn link(&self, slot: Slot, made: RoleOwner) {
        made.book.lock().replaced = None;
        if let Some(state) = self.lock().get_mut(slot) {
            state.below = Some(made);
        }
    }

    /// Bind a stable handle to this member before returning it to the caller.
    pub(super) fn bind_member(&self, index: usize, token: HewLocalPidId) {
        self.lock().actors[index].member = Some(token);
    }

    /// Recycle a spent slot. An outstanding handle retains only its terminal
    /// observation, never the replacement's role, completion or control.
    pub(super) fn replace_member(&self, index: usize, state: RoleState) {
        let mut roles = self.lock();
        if let Some(member) = roles.membership.get_mut(index) {
            *member = None;
        }
        let old = std::mem::replace(&mut roles.actors[index], state);
        self.tree.retire(self.node, old.role);
        drop(roles);
        if let Some(token) = old.member.filter(|token| *token != HewLocalPidId::INVALID) {
            let ended = old
                .left
                .as_ref()
                .and_then(|target| target.completion.end())
                .or(old.ended)
                .unwrap_or_else(TerminalMonitorReason::stopped);
            crate::lifetime::local_handles::retire_current_member_role(token, ended);
        }
    }

    /// Read the roles under the book lock.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn read<T>(&self, read: impl FnOnce(&Roles) -> T) -> T {
        read(&self.lock())
    }
}

/// What one read of a role found.
pub(crate) struct RoleView {
    /// The role's ruling, which a supervisor above it that ends decides.
    pub(crate) ruling: Ruling,
    /// Where a request for the role goes: a supervisor and the roles to follow
    /// from it.
    pub(crate) address: (NodeId, Vec<RoleIx>),
    pub(crate) occupant: Option<Occupant>,
    pub(crate) last: Option<Occupant>,
    /// The most recent end that began, or the occupant's when none has.
    pub(crate) latest: Option<NativeWaitTarget>,
    pub(crate) ended: Option<TerminalMonitorReason>,
    /// A request waits for the incarnation that returns.
    pub(crate) held: bool,
    /// The book that holds the role.
    pub(crate) book: Arc<RoleBook>,
}

/// The supervisor that `path`, the nested slots from `root` down, reaches. At
/// an empty slot that is the last one made for it, whose own roles carry on
/// from those before; for the supervisor's own sake (`slot` is `None`) it is
/// the last one that held the slot. The ruling is that of the first empty slot
/// on the way, which decides for everything below it.
///
/// The roles on the way are added to `roles_passed`.
fn walk(
    root: &RoleOwner,
    path: &[u32],
    slot: Option<Slot>,
    roles_passed: &mut Vec<RoleIx>,
) -> Option<(RoleOwner, Option<supervision::Ruling>)> {
    let mut owner = root.clone();
    let mut over = None;
    for &hop in path {
        let book = Arc::clone(&owner.book);
        let roles = book.lock();
        let state = roles.get(Slot::nested(hop))?;
        roles_passed.push(state.role);
        if state.occupant.is_none() && over.is_none() {
            over = Some(book.tree.ruling(book.node, state.role));
        }
        owner = if slot.is_some() {
            state.below.clone()
        } else {
            state.occupant_or_last().and_then(Occupant::supervisor)
        }?;
    }
    Some((owner, over))
}

/// The supervisor `path` reaches from `root`, for its role `slot` if given.
pub(crate) fn owner_at(root: &RoleOwner, path: &[u32], slot: Option<Slot>) -> Option<RoleOwner> {
    walk(root, path, slot, &mut Vec::new()).map(|(owner, _)| owner)
}

/// Read role `slot` reached from `root` through the nested slots `path`.
/// `waker`, when given, hears of every change in the tree.
pub(crate) fn view<T: crate::wake::WakeTarget + 'static>(
    root: &RoleOwner,
    path: &[u32],
    slot: Slot,
    waker: Option<&Arc<T>>,
) -> Option<RoleView> {
    if let Some(waker) = waker {
        root.book.tree.register(waker);
    }
    loop {
        let mut way = Vec::new();
        let (owner, over) = walk(root, path, Some(slot), &mut way)?;
        let book = owner.book;
        let roles = book.lock();
        let state = roles.get(slot)?;
        // A declared role comes back with the supervisor that replaces its
        // own, so it is known by its place in the tree. A set's member belongs
        // to one incarnation of its supervisor.
        let address = if state.member.is_some() {
            (book.node, vec![state.role])
        } else {
            way.push(state.role);
            (root.book.node, way)
        };
        let (found, held) = book.tree.read(|forest| {
            let found = forest.contains(book.node).then(|| {
                (
                    forest.ruling(book.node, state.role),
                    forest.is_leaving(book.node, state.role),
                )
            });
            (found, forest.holds_request_for(address.0, &address.1))
        });
        // A supervisor leaves its tree in one step with its parent's slot, so
        // one that has left while no slot on the way was empty has gone since.
        if found.is_none() && over.is_none() && !path.is_empty() {
            continue;
        }
        let (ruling, leaving) = found.unwrap_or((supervision::Ruling::Gone, false));
        let shut = slot.nested || over.is_some() || book.tree.is_ending(book.node);
        let ruling = Ruling::named(over.unwrap_or(ruling), shut);
        let holds = state.occupant.as_ref().and_then(Occupant::target);
        let latest = if leaving {
            holds
        } else {
            state.left.clone().or(holds)
        };
        let view = RoleView {
            ruling,
            address,
            occupant: state.occupant.clone(),
            last: state.last.clone(),
            latest,
            ended: state.ended,
            held,
            book: Arc::clone(&book),
        };
        drop(roles);
        // A request may have reached an incarnation just after this went past
        // it: `held` is then no longer true of an end that is.
        if over.is_none() || held || Arc::ptr_eq(&owner_at(root, path, Some(slot))?.book, &book) {
            return Some(view);
        }
    }
}

impl Ruling {
    /// `ruling` with the reason a caller is told. A role that is gone with its
    /// supervisor, or was a supervisor, was `shut` down.
    pub(super) fn named(ruling: supervision::Ruling, shut: bool) -> Self {
        match ruling {
            supervision::Ruling::Live => Self::Live,
            supervision::Ruling::Returning { delayed: true } => {
                Self::Returning(ChildSlotReason::BackoffDelay)
            }
            supervision::Ruling::Returning { delayed: false } => {
                Self::Returning(ChildSlotReason::Restarting)
            }
            supervision::Ruling::Gone if shut => Self::Gone(ChildSlotReason::SupervisorShutdown),
            supervision::Ruling::Gone => Self::Gone(ChildSlotReason::BudgetExhausted),
        }
    }
}
