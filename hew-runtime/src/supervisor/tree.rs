//! One supervisor tree's shared supervision state, and the only way to it.
//!
//! Every supervisor of a tree holds the same [`Tree`]. It keeps the
//! [`Forest`], which decides everything about crashes, restarts and stops
//! (`supervision`), behind one lock. A report applies one event under that
//! lock and returns [`Orders`]: the readers to wake and the commands to carry
//! out once every lock is released.
//!
//! Lock order: roster, then role book, then tree, then mailbox, then timer
//! registry. A reader that joins a role's stored facts with its ruling holds
//! the book across both, as does a writer that changes both.

use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex, Weak};

use crate::lifetime::live_actors::ActorPin;
use crate::lifetime::local_handles::HewLocalPidId;
use crate::supervision::{
    Admission, Command, Declared, Event, Forest, NodeId, RoleIx, Ruling,
};
use crate::util::MutexExt as _;

/// The supervisor incarnation `token` names, as its tree knows it.
pub(crate) fn node_id(token: HewLocalPidId) -> NodeId {
    NodeId(actor_id(token))
}

/// The token of the supervisor or actor known as `id`.
pub(crate) fn token_of(id: u64) -> HewLocalPidId {
    HewLocalPidId::from_usize(usize::try_from(id).expect("a token is one target word"))
}

/// The actor incarnation `token` names, as its tree knows it.
pub(crate) fn actor_id(token: HewLocalPidId) -> u64 {
    token.as_usize() as u64
}

/// One supervisor tree.
#[derive(Debug, Default)]
pub(crate) struct Tree {
    forest: Mutex<Forest>,
    /// Role observers of the whole tree, woken after every event.
    wakers: crate::wake::ReadinessRegistrations,
    /// A supervisor of the tree has begun to end. Until then no send needs to
    /// ask who is leaving. Never cleared: an ended subtree can be replaced,
    /// and senders then ask the state.
    ending: AtomicBool,
}

/// Every tree that still has a supervisor, and whether restarts are over.
struct Trees {
    trees: Vec<Weak<Tree>>,
    cut: bool,
}

static TREES: Mutex<Trees> = Mutex::new(Trees {
    trees: Vec::new(),
    cut: false,
});

impl Tree {
    /// A tree for a new top-level supervisor.
    pub(crate) fn new() -> Arc<Self> {
        let tree = Arc::new(Self::default());
        let mut trees = TREES.lock_or_recover();
        if trees.cut {
            let nothing_yet = tree.forest.lock_or_recover().apply(Event::Cut, 0);
            debug_assert!(nothing_yet.is_empty());
        }
        trees.trees.retain(|tree| tree.strong_count() > 0);
        trees.trees.push(Arc::downgrade(&tree));
        drop(trees);
        tree
    }

    /// Apply `event`. The caller may hold a roster and a book; it carries out
    /// the orders once it holds neither.
    pub(super) fn apply(self: &Arc<Self>, event: Event) -> Orders {
        self.change(|forest, now| ((), forest.apply(event, now))).1
    }

    /// Admit a set member the program started (see [`Forest::join`]).
    pub(super) fn join(
        self: &Arc<Self>,
        node: NodeId,
        role: RoleIx,
        declared: Declared,
        actor: u64,
    ) -> (Admission, Orders) {
        self.change(|forest, now| {
            let admission = forest.join(node, role, declared, actor, now);
            (admission, Vec::new())
        })
    }

    fn change<T>(
        self: &Arc<Self>,
        change: impl FnOnce(&mut Forest, u64) -> (T, Vec<Command>),
    ) -> (T, Orders) {
        let mut forest = self.forest.lock_or_recover();
        let (answer, commands) = change(&mut forest, crate::clock::runtime_now_ns());
        let mut closed = Vec::new();
        for command in &commands {
            match command {
                Command::EndNode { .. } => self.ending.store(true, Ordering::SeqCst),
                // An actor stops admitting before a reader can see the ruling
                // its end brings.
                Command::EndActor { actor, request, .. } => {
                    if let Some(pin) = crate::lifetime::live_actors::pin_actor(token_of(*actor)) {
                        let cause = super::executor::end_cause(&pin, *request);
                        // SAFETY: the pin keeps the incarnation live.
                        unsafe { crate::actor::close_for_end(pin.as_ptr(), cause) };
                        closed.push(pin);
                    }
                }
                _ => {}
            }
        }
        drop(forest);
        let orders = Orders {
            tree: Arc::clone(self),
            commands,
            _closed: closed,
        };
        (answer, orders)
    }

    /// Apply `event` and carry out what follows. No supervision lock is held.
    pub(crate) fn report(self: &Arc<Self>, event: Event) {
        self.apply(event).carry_out();
    }

    /// Look at the state under its lock.
    pub(crate) fn read<T>(&self, read: impl FnOnce(&Forest) -> T) -> T {
        read(&self.forest.lock_or_recover())
    }

    pub(super) fn ruling(&self, node: NodeId, role: RoleIx) -> Ruling {
        self.read(|forest| forest.ruling(node, role))
    }

    /// The outermost supervisor at or above `node` that is ending.
    pub(crate) fn outermost_ending(&self, node: NodeId) -> Option<NodeId> {
        if !self.ending.load(Ordering::SeqCst) {
            return None;
        }
        self.read(|forest| forest.outermost_ending(node))
    }

    /// Whether `node` or a supervisor above it is ending.
    pub(crate) fn is_ending(&self, node: NodeId) -> bool {
        self.ending.load(Ordering::SeqCst) && self.read(|forest| forest.is_ending(node))
    }

    pub(crate) fn register<T: crate::wake::WakeTarget + 'static>(&self, waker: &Arc<T>) {
        self.wakers.register(waker);
    }

    /// Forget a set member's role, whose slot another member uses next.
    pub(super) fn retire(&self, node: NodeId, role: RoleIx) {
        self.forest.lock_or_recover().retire(node, role);
    }
}

/// What an event leaves to do once every supervision lock is released.
#[must_use = "a report's commands are carried out after its locks are dropped"]
pub(super) struct Orders {
    tree: Arc<Tree>,
    commands: Vec<Command>,
    /// Each actor whose admission closed stays until its end is requested.
    _closed: Vec<ActorPin>,
}

impl Orders {
    pub(super) fn carry_out(self) {
        self.tree.wakers.notify();
        for command in self.commands {
            super::executor::carry_out(&self.tree, command);
        }
        crate::program_end::idle_edge();
    }
}

fn trees() -> Vec<Arc<Tree>> {
    TREES
        .lock_or_recover()
        .trees
        .iter()
        .filter_map(Weak::upgrade)
        .collect()
}

/// A shutdown request or a termination signal arrived: constructions stop, and
/// a stop held behind one goes ahead (spec 5.3).
pub(crate) fn program_end() {
    for tree in trees() {
        tree.report(Event::ProgramEnd);
    }
}

/// No restart runs from here on, in any tree.
pub(crate) fn cut_restarts() {
    TREES.lock_or_recover().cut = true;
    for tree in trees() {
        tree.report(Event::Cut);
    }
}

/// A new runtime starts without the trees of the one before it.
pub(crate) fn reset() {
    let mut trees = TREES.lock_or_recover();
    trees.trees.clear();
    trees.cut = false;
}

/// The roles that wait out a restart delay, in every tree.
pub(crate) fn delayed_roles() -> Vec<(Arc<Tree>, NodeId, RoleIx)> {
    let mut found = Vec::new();
    for tree in trees() {
        let roles: Vec<_> = tree.read(|forest| forest.delayed().collect());
        found.extend(
            roles
                .into_iter()
                .map(|(node, role)| (Arc::clone(&tree), node, role)),
        );
    }
    found
}

/// The role an actor holds from the moment its supervisor takes it in.
#[derive(Clone, Debug)]
pub(crate) struct Seat {
    pub(crate) tree: Arc<Tree>,
    pub(crate) node: NodeId,
    pub(crate) role: RoleIx,
    /// The role's place in its supervisor's roster.
    pub(crate) index: u32,
    /// The role's declared `stop:` bound in nanoseconds; negative for none.
    pub(crate) stop_ns: i64,
}
