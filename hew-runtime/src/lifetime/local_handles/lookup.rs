//! A lookup is an independently retained handle, but its authority belongs
//! to the publication. The mailbox keeps that authority until dispatch.

use super::{
    allocate, current_handles, hew_actor_handle_retain, Arc, HewLocalPidId, Ordering, PoisonSafe,
};
use std::sync::atomic::AtomicU8;

/// Whether a publication still admits calls, and who ended it if not.
#[derive(Debug)]
struct Standing(AtomicU8);

const LIVE: u8 = 0;
/// Its owner closed it.
const CLOSED: u8 = 1;
/// The published actor ended while it was live.
const ENDED: u8 = 2;

impl Standing {
    fn get(&self) -> u8 {
        self.0.load(Ordering::Acquire)
    }
}

/// Re-publishing a lookup cannot bypass its issuer. Related publications
/// serialize just the dispatch CAS with revocation. Each has its own flag,
/// so closing a descendant cannot affect its parent or its siblings.
#[derive(Clone, Debug)]
pub(crate) struct PublicationAuthority {
    dispatch: Arc<PoisonSafe<()>>,
    standing: Arc<[Arc<Standing>]>,
    messages: Option<Arc<[u32]>>,
}

impl PublicationAuthority {
    pub(crate) fn new(target: HewLocalPidId) -> Self {
        let (dispatch, mut standing, messages) = lookup_authority(target).map_or_else(
            || (Arc::new(PoisonSafe::new(())), Vec::new(), None),
            |parent| (parent.dispatch, parent.standing.to_vec(), parent.messages),
        );
        standing.push(Arc::new(Standing(AtomicU8::new(LIVE))));
        Self {
            dispatch,
            standing: standing.into(),
            messages,
        }
    }

    pub(crate) fn project(&self, messages: &[u32]) -> Self {
        Self {
            messages: Some(messages.into()),
            ..self.clone()
        }
    }

    pub(crate) fn provider_message(&self, message: i32) -> i32 {
        self.messages.as_ref().map_or(message, |messages| {
            messages[message.cast_unsigned() as usize].cast_signed()
        })
    }

    pub(crate) fn is_live(&self) -> bool {
        self.standing.iter().all(|standing| standing.get() == LIVE)
    }

    pub(crate) fn revoke(&self) {
        self.leave(CLOSED);
    }

    /// Revoke because the published actor ended.
    pub(crate) fn end(&self) {
        self.leave(ENDED);
    }

    /// Whether the actor's own end revoked this, and no owner had closed it.
    pub(crate) fn ended(&self) -> bool {
        !self.is_live()
            && self
                .standing
                .iter()
                .all(|standing| standing.get() != CLOSED)
    }

    /// The first reason stays.
    fn leave(&self, reason: u8) {
        self.dispatch.access(|()| {
            let own = self.standing.last().expect("publication has a standing");
            let _ = own
                .0
                .compare_exchange(LIVE, reason, Ordering::AcqRel, Ordering::Acquire);
        });
    }

    pub(crate) fn claim<T>(&self, claim: impl FnOnce() -> T) -> Option<T> {
        self.dispatch.access(|()| self.is_live().then(claim))
    }

    /// Claim to observe the published actor, which its own end does not refuse.
    pub(crate) fn claim_end<T>(&self, claim: impl FnOnce() -> T) -> Option<T> {
        self.dispatch
            .access(|()| (self.is_live() || self.ended()).then(claim))
    }
}

pub(super) struct Lookup {
    target: HewLocalPidId,
    authority: PublicationAuthority,
    pub(super) refs: usize,
}

impl Drop for Lookup {
    fn drop(&mut self) {
        super::hew_actor_handle_release(self.target);
    }
}

/// Retain the underlying identity just once for all copies of the descriptor.
/// In particular a role keeps naming its slot across worker replacement.
pub(crate) fn mint_lookup(
    target: HewLocalPidId,
    authority: PublicationAuthority,
) -> Option<HewLocalPidId> {
    let handles = current_handles()?;
    let _publication = handles.begin_publication().ok()?;
    let token = allocate()?;
    let lookup = Lookup {
        target: hew_actor_handle_retain(super::admitted_actor(target)?),
        authority,
        refs: 1,
    };
    handles.state.access(|state| {
        state.lookups.insert(token, lookup);
    });
    Some(token)
}

fn descriptor<T>(token: HewLocalPidId, read: impl FnOnce(&Lookup) -> T) -> Option<T> {
    if token.actor_address().is_some() {
        return None;
    }
    current_handles()?
        .state
        .access(|state| state.lookups.get(&token).map(read))
}

pub(crate) fn lookup_authority(token: HewLocalPidId) -> Option<PublicationAuthority> {
    descriptor(token, |lookup| lookup.authority.clone())
}

pub(super) fn identity(token: HewLocalPidId) -> HewLocalPidId {
    descriptor(token, |lookup| lookup.target).unwrap_or(token)
}

pub(super) fn admitted(token: HewLocalPidId) -> Option<HewLocalPidId> {
    descriptor(token, |lookup| {
        lookup.authority.is_live().then_some(lookup.target)
    })
    .unwrap_or(Some(token))
}
