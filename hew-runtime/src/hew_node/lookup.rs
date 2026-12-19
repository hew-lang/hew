//! Typed requests for publication grants. Only cluster-wide names are
//! advertised. An unadvertised name is queried directly on admitted peers,
//! keeping filtered names out of initial, retry and reconnect gossip.

use super::service::ServiceExports;
use super::service_api::{actor_location, local_session, with_manager, ImportedService};
use super::{
    names, reply_table, AskError, ConnectionKey, HewRemoteCall, PendingReply, PendingReplyKind,
    ReplyOutcome, ReplyRoutingTable, ReplyStatus,
};
use crate::connection::{self, HewConnMgr, SendClaim};
use crate::envelope::{self, ControlFrame, NodeSessionIdentity, ServiceOfferPayload};
use crate::lifetime::local_handles::{self, HewLocalPidId};
use crate::node_protocol_generated::{LookupRelease, LookupRequest, LookupResult};
use crate::request_deadline::RequestDeadline;
use crate::util::MutexExt;
use crate::wake::OwnedWaker;
use hew_codec::contract::{Comparison, Contract};
use hew_codec::Format;
use std::ffi::c_int;
use std::ptr;
use std::sync::{Arc, Weak};

const GRANTED: u8 = 0;
const NOT_FOUND: u8 = 1;
const TYPE_MISMATCH: u8 = 2;

fn frame(ctrl_kind: u64, payload: Vec<u8>) -> Option<Vec<u8>> {
    envelope::encode_control_frame(&ControlFrame {
        version: envelope::WIRE_VERSION,
        ctrl_kind,
        payload,
    })
    .ok()
}

fn answer(request_id: u64, outcome: Result<Vec<u8>, AskError>) -> Option<Vec<u8>> {
    let status = match outcome {
        Ok(_) => GRANTED,
        Err(AskError::Refused) => TYPE_MISMATCH,
        Err(_) => NOT_FOUND,
    };
    frame(
        envelope::CTRL_LOOKUP_RESULT,
        LookupResult {
            request_id,
            status,
            grant: outcome.unwrap_or_default(),
        }
        .encode(Format::Cbor),
    )
}

pub(crate) fn refuse(control: &ControlFrame) -> Option<Vec<u8>> {
    let request = LookupRequest::decode(Format::Cbor, &control.payload).ok()?;
    answer(request.request_id, Err(AskError::StaleRef))
}

fn issue(
    manager: &HewConnMgr,
    peer: NodeSessionIdentity,
    region: &str,
    request: &LookupRequest,
) -> Result<Vec<u8>, AskError> {
    // An excluded peer cannot distinguish even a malformed contract from
    // an absent name. Drop the retained target on every path.
    let (actor, contract, publication) =
        names::lookup_remote(&request.name, peer, region).ok_or(AskError::StaleRef)?;
    let target = local_session(manager)
        .ok_or(AskError::StaleRef)
        .and_then(|session| actor_location(manager, actor, session));
    local_handles::hew_actor_handle_release(actor);
    let location = target?;
    let contract = contract.ok_or(AskError::Refused)?;
    let required = Contract::decode(&request.contract).map_err(|_| AskError::Refused)?;
    if contract.owner != required.owner
        || contract.compare(&required, Comparison::Admission).is_err()
    {
        return Err(AskError::Refused);
    }
    let grant = manager.service_exports.grant(
        peer,
        request.request_id,
        location,
        contract.projection(&required),
        Some(publication),
        true,
    )?;
    #[cfg(test)]
    manager.service_exports.lookup_issued.hit();
    envelope::encode_service_offer_payload(&grant).map_err(|_| AskError::EncodeFailed)
}

pub(crate) fn handle_frame(
    manager: &HewConnMgr,
    connection: c_int,
    publication: u64,
    peer: NodeSessionIdentity,
    control: &ControlFrame,
) {
    match control.ctrl_kind {
        envelope::CTRL_LOOKUP_REQUEST => {
            let Ok(request) = LookupRequest::decode(Format::Cbor, &control.payload) else {
                return;
            };
            let Some(claim) = connection::claim_send(manager, connection, Some(publication)) else {
                return;
            };
            if request.request_id == 0 || claim.peer_session() != peer {
                return;
            }
            let outcome = issue(manager, peer, &claim.peer_region, &request);
            let issued = outcome.is_ok();
            if answer(request.request_id, outcome).is_none_or(|bytes| claim.send(&bytes) != 0)
                && issued
            {
                manager
                    .service_exports
                    .release_lookup(peer, request.request_id);
            }
        }
        envelope::CTRL_LOOKUP_RESULT => {
            let Ok(result) = LookupResult::decode(Format::Cbor, &control.payload) else {
                return;
            };
            let Some(pending) = reply_table().remove_if_connection(
                result.request_id,
                ConnectionKey::new(manager, connection),
                PendingReplyKind::Lookup(publication, peer),
            ) else {
                return;
            };
            let error = match result.status {
                GRANTED => AskError::None,
                TYPE_MISMATCH if result.grant.is_empty() => AskError::Refused,
                _ => AskError::StaleRef,
            };
            if error == AskError::None {
                ReplyRoutingTable::complete_pending(
                    &pending,
                    ReplyOutcome {
                        status: ReplyStatus::Success,
                        data: result.grant,
                        ask_error: error,
                    },
                );
            } else {
                ReplyRoutingTable::fail_pending_with_reason(&pending, error);
            }
        }
        envelope::CTRL_LOOKUP_RELEASE => {
            if let Ok(release) = LookupRelease::decode(Format::Cbor, &control.payload) {
                manager
                    .service_exports
                    .release_lookup(peer, release.request_id);
            }
        }
        _ => {}
    }
}

/// A pending acquisition owns a release until it transfers that responsibility
/// to the imported descriptor. Cancellation covers both a reply in flight and
/// a reply already deposited but not yet taken.
pub(super) struct LookupLease {
    owner: Weak<ServiceExports>,
    issuer: NodeSessionIdentity,
    request: u64,
}

impl Drop for LookupLease {
    fn drop(&mut self) {
        if let Some(owner) = self.owner.upgrade() {
            owner.relinquish(self.issuer, self.request);
        }
    }
}

struct Attempt {
    pending: Arc<PendingReply>,
    lease: Option<LookupLease>,
}

impl Drop for Attempt {
    fn drop(&mut self) {
        // Preparation checks the registration under the channel send lock.
        // A release therefore follows the request or prevents it entirely.
        reply_table().remove(self.pending.request_id);
    }
}

fn request(
    manager: &HewConnMgr,
    claim: SendClaim,
    name: &str,
    contract: &[u8],
    waker: &OwnedWaker,
) -> Result<Attempt, AskError> {
    let issuer = claim.peer_session();
    let table = Arc::clone(&crate::runtime::rt_current().node.tables().reply_table);
    let (request_id, pending) = table.register_with_waker(
        ConnectionKey::new(manager, claim.connection_id()),
        Some(waker.clone()),
        PendingReplyKind::Lookup(claim.publication_token, issuer),
    );
    let attempt = Attempt {
        pending,
        lease: Some(LookupLease {
            owner: Arc::downgrade(&manager.service_exports),
            issuer,
            request: request_id,
        }),
    };
    let bytes = frame(
        envelope::CTRL_LOOKUP_REQUEST,
        LookupRequest {
            request_id,
            name: name.into(),
            contract: contract.to_vec(),
        }
        .encode(Format::Cbor),
    )
    .ok_or(AskError::EncodeFailed)?;
    let completion = Arc::clone(&table);
    claim.submit(
        move || {
            table
                .pending
                .lock_or_recover()
                .contains_key(&request_id)
                .then_some(bytes)
        },
        move |result| {
            if result.is_err() {
                completion.fail(request_id, AskError::ConnectionDropped);
            }
        },
    )?;
    Ok(attempt)
}

pub(super) struct RemoteLookup {
    recipient: NodeSessionIdentity,
    required: Option<Contract>,
    attempts: Vec<Attempt>,
}

impl RemoteLookup {
    pub(super) fn start(
        manager: &HewConnMgr,
        name: &str,
        required: Option<Contract>,
        waker: &OwnedWaker,
    ) -> Result<Self, AskError> {
        let recipient = local_session(manager).ok_or(AskError::StaleRef)?;
        // SAFETY: the installed manager pins its optional registry.
        let target = unsafe { manager.registry.as_ref() }
            .and_then(|registry| registry.remote_names.lock_or_recover().get(name).copied());
        // An empty descriptor can never receive a grant. Send it so an
        // admitted caller still distinguishes a mismatch from an absent name.
        let contract = required
            .as_ref()
            .map(Contract::encode)
            .transpose()
            .map_err(|_| AskError::Refused)?
            .unwrap_or_default();
        let attempts = connection::lookup_peers(manager, target)
            .into_iter()
            .filter_map(|claim| request(manager, claim, name, &contract, waker).ok())
            .collect::<Vec<_>>();
        if attempts.is_empty() {
            return Err(AskError::StaleRef);
        }
        Ok(Self {
            recipient,
            required,
            attempts,
        })
    }

    #[cfg(test)]
    pub(super) fn request_for_test(&self) -> u64 {
        self.attempts[0].pending.request_id
    }

    pub(super) fn ready(&self) -> bool {
        let mut complete = true;
        for attempt in &self.attempts {
            match attempt.pending.outcome.lock_or_recover().as_ref() {
                Some(reply) if reply.status == ReplyStatus::Success => return true,
                None => complete = false,
                Some(_) => {}
            }
        }
        complete
    }

    fn take(&mut self) -> Result<HewLocalPidId, AskError> {
        let mut error = AskError::StaleRef;
        for attempt in &mut self.attempts {
            let Some(reply) = attempt.pending.outcome.lock_or_recover().take() else {
                continue;
            };
            if reply.status != ReplyStatus::Success {
                if reply.ask_error == AskError::Refused {
                    error = AskError::Refused;
                }
                continue;
            }
            let offer = envelope::decode_service_offer_payload(&reply.data)
                .map_err(|_| AskError::DecodeFailure)?;
            let lease = attempt.lease.take().ok_or(AskError::StaleRef)?;
            let required = self.required.as_ref().ok_or(AskError::Refused)?;
            verify(&offer, &lease, self.recipient, required)?;
            let descriptor = ImportedService::import(lease.owner.clone(), offer, Some(lease));
            return local_handles::register_current_imported_actor(descriptor)
                .map_err(|_| AskError::LocalShutdown);
        }
        Err(error)
    }
}

fn verify(
    offer: &ServiceOfferPayload,
    lease: &LookupLease,
    recipient: NodeSessionIdentity,
    required: &Contract,
) -> Result<(), AskError> {
    if offer.request_id != lease.request
        || offer.target.node() != lease.issuer.node_id
        || offer.target.incarnation() != lease.issuer.session_incarnation
        || offer.recipient != recipient
    {
        return Err(AskError::Unauthorized);
    }
    if offer.contract.owner != required.owner
        || offer.contract.operations.len() != required.operations.len()
        || offer
            .contract
            .compare(required, Comparison::Admission)
            .is_err()
    {
        return Err(AskError::Refused);
    }
    Ok(())
}

pub(super) enum Lookup {
    Local(Option<HewLocalPidId>),
    Remote(RemoteLookup),
}

impl Lookup {
    pub(super) fn ready(&self) -> bool {
        match self {
            Self::Local(_) => true,
            Self::Remote(remote) => remote.ready(),
        }
    }

    pub(super) fn take(&mut self) -> Result<HewLocalPidId, AskError> {
        match self {
            Self::Local(token) => token.take().ok_or(AskError::StaleRef),
            Self::Remote(remote) => remote.take(),
        }
    }
}

impl Drop for Lookup {
    fn drop(&mut self) {
        if let Self::Local(Some(token)) = self {
            local_handles::hew_actor_handle_release(*token);
        }
    }
}

/// Acquire a typed handle locally or through the authenticated lookup protocol.
///
/// # Safety
/// The string, optional contract bytes and waker are borrowed
/// for this call. Generated code releases the operation with `hew_remote_call_free`.
#[no_mangle]
pub unsafe extern "C" fn hew_node_lookup_new(
    name: *const hew_cabi::string::HewString,
    ty: u32,
    data: *const u8,
    len: usize,
    deadline_ns: i64,
    waker: *const crate::wake::HewWaker,
) -> *mut HewRemoteCall {
    let deadline = RequestDeadline::from_raw(deadline_ns);
    let setup = || -> Result<Lookup, AskError> {
        if waker.is_null() || deadline.expired() {
            return Err(AskError::StaleRef);
        }
        // SAFETY: generated code lends both buffers for synchronous setup.
        let name = unsafe { hew_cabi::string::string_as_str(name) };
        if let Some(actor) = names::lookup_local(name, ty)? {
            return Ok(Lookup::Local(Some(actor)));
        }
        if name.is_empty()
            || name.contains('\0')
            || (len != 0 && data.is_null())
            || len > hew_codec::contract::MAX_BYTES
        {
            return Err(AskError::StaleRef);
        }
        let contract = if len == 0 {
            None
        } else {
            // SAFETY: the contract descriptor contains len readable bytes.
            Some(
                Contract::decode(unsafe { std::slice::from_raw_parts(data, len) })
                    .map_err(|_| AskError::Refused)?,
            )
        };
        // SAFETY: the source retains the descriptor until setup returns.
        let owned = unsafe { OwnedWaker::retain(&*waker) };
        with_manager(|manager| RemoteLookup::start(manager, name, contract, &owned))
            .map(Lookup::Remote)
    };
    let route = match setup() {
        Ok(lookup) => super::remote_call::RemoteCallRoute::Lookup(Box::new(lookup)),
        Err(error) => super::remote_call::RemoteCallRoute::Failed(error),
    };
    Box::into_raw(Box::new(HewRemoteCall {
        route,
        timer: if deadline_ns < 0 || waker.is_null() {
            ptr::null_mut()
        } else {
            // SAFETY: the timer retains its own reference to the descriptor.
            unsafe { crate::coro_sleep::hew_coro_sleep_until_new(deadline_ns, waker) }
        },
        timed_out: false,
        deadline,
        dispatch: ptr::null(),
        msg_type: 0,
        reply_size: std::mem::size_of::<HewLocalPidId>(),
        failure: None,
    }))
}
