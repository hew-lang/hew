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
use std::sync::{
    atomic::{AtomicBool, Ordering},
    Mutex,
};
use std::sync::{Arc, Weak};

const GRANTED: u8 = 0;
const NOT_FOUND: u8 = 1;
const TYPE_MISMATCH: u8 = 2;
const AT_CAPACITY: u8 = 3;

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
        Err(AskError::WorkerAtCapacity) => AT_CAPACITY,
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
    exports: &ServiceExports,
    peer: NodeSessionIdentity,
    request: &LookupRequest,
    entry: &names::Entry,
    location: crate::node_identity::Location,
    pending: &Arc<AtomicBool>,
) -> Result<Vec<u8>, AskError> {
    // Validate the contract and check capacity only after visibility admission.
    if !entry.authority.is_live() || !names::live(entry.handle) {
        return Err(AskError::StaleRef);
    }
    let contract = entry.contract.as_ref().ok_or(AskError::Refused)?;
    let required = Contract::decode(&request.contract).map_err(|_| AskError::Refused)?;
    if contract.owner != required.owner
        || contract.compare(&required, Comparison::Admission).is_err()
    {
        return Err(AskError::Refused);
    }
    let grant = exports.grant(
        peer,
        request.request_id,
        location,
        contract.projection(&required),
        Some(entry.authority.clone()),
        Some(pending),
    )?;
    #[cfg(test)]
    exports.lookup_issued.hit();
    envelope::encode_service_offer_payload(&grant).map_err(|_| AskError::EncodeFailed)
}

// Never hold the reader or watchdog on a transport write. Failed delivery
// also returns a grant the recipient could not have acquired.
fn send_answer(
    exports: &Arc<ServiceExports>,
    claim: SendClaim,
    id: u64,
    outcome: Result<Vec<u8>, AskError>,
) {
    let peer = claim.peer_session();
    let issued = outcome.is_ok();
    let Some(bytes) = answer(id, outcome) else {
        if issued {
            exports.release_lookup(peer, id);
        }
        return;
    };
    let owner = Arc::clone(exports);
    if claim
        .submit(
            bytes.len(),
            move || Some(bytes),
            move |result| {
                if issued && result.is_err() {
                    owner.release_lookup(peer, id);
                }
            },
        )
        .is_err()
        && issued
    {
        exports.release_lookup(peer, id);
    }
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
            let exports = Arc::clone(&manager.service_exports);
            let id = request.request_id;
            let Some(entry) = names::current(&request.name) else {
                send_answer(&exports, claim, id, Err(AskError::StaleRef));
                return;
            };
            let Some(pending) = exports.begin_lookup(peer, id) else {
                return;
            };
            let target = local_session(manager)
                .ok_or(AskError::StaleRef)
                .and_then(|session| actor_location(manager, entry.handle, session));
            let publication = Arc::clone(&entry);
            entry.admit(
                manager,
                request.name.clone(),
                peer.node_id,
                Arc::clone(&claim.peer_region),
                claim.publication_removed(),
                move |accepted| {
                    let outcome =
                        if accepted && !claim.publication_removed().load(Ordering::Acquire) {
                            target.and_then(|location| {
                                issue(&exports, peer, &request, &publication, location, &pending)
                            })
                        } else {
                            Err(AskError::StaleRef)
                        };
                    exports.finish_lookup(peer, id, &pending);
                    if pending.load(Ordering::Acquire) {
                        return;
                    }
                    send_answer(&exports, claim, id, outcome);
                },
            );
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
                AT_CAPACITY if result.grant.is_empty() => AskError::WorkerAtCapacity,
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
pub(crate) struct LookupLease {
    owner: Option<Weak<ServiceExports>>,
    issuer: NodeSessionIdentity,
    request: u64,
    acquired: bool,
}

impl LookupLease {
    /// Disarm release when the issuer has already answered with a definitive
    /// refusal (`NotFound`, `TypeMismatch`, `AtCapacity`) and never allocated a grant.
    fn disarm(mut self) {
        self.owner = None;
    }
}

impl Drop for LookupLease {
    fn drop(&mut self) {
        if let Some(owner) = self.owner.as_ref().and_then(Weak::upgrade) {
            owner.relinquish(self.issuer, self.request, self.acquired);
        }
    }
}

/// An observation's share of the grant it was made under.
#[derive(Clone)]
pub(crate) struct GrantHold(Option<Arc<LookupLease>>);

impl GrantHold {
    pub(super) fn new(lease: Arc<LookupLease>) -> Self {
        Self(Some(lease))
    }

    /// Give this share up at once, so that a lookup made next finds the slot
    /// free. The caller holds no lock.
    pub(crate) fn release(mut self) {
        drop(self.0.take().and_then(Arc::into_inner));
    }
}

impl std::fmt::Debug for GrantHold {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("GrantHold").finish_non_exhaustive()
    }
}

impl Drop for GrantHold {
    fn drop(&mut self) {
        // Observations end under the table's lock, where the release must not
        // reach for the connection's.
        if let Some(lease) = self.0.take().and_then(Arc::into_inner) {
            crate::wake::scheduled::enqueue(Arc::new(GrantRelease(Mutex::new(Some(lease)))));
        }
    }
}

struct GrantRelease(Mutex<Option<LookupLease>>);

impl crate::wake::scheduled::ReadyWork for GrantRelease {
    fn poll(self: Arc<Self>) {
        let lease = self.0.lock_or_recover().take();
        drop(lease);
    }
}

fn definitive_issuer_denial(reply: &ReplyOutcome) -> bool {
    reply.status != ReplyStatus::Success
        && matches!(
            reply.ask_error,
            AskError::StaleRef | AskError::Refused | AskError::WorkerAtCapacity
        )
}

struct Attempt {
    pending: Arc<PendingReply>,
    lease: Option<LookupLease>,
}

impl Drop for Attempt {
    fn drop(&mut self) {
        if self
            .pending
            .outcome
            .lock_or_recover()
            .as_ref()
            .is_some_and(definitive_issuer_denial)
        {
            if let Some(lease) = self.lease.take() {
                lease.disarm();
            }
        }
        // Preparation checks the registration as the frame is written.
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
    let mut attempt = Attempt {
        pending,
        lease: None,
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
        bytes.len(),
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
    attempt.lease = Some(LookupLease {
        owner: Some(Arc::downgrade(&manager.service_exports)),
        issuer,
        request: request_id,
        acquired: false,
    });
    Ok(attempt)
}

pub(super) struct RemoteLookup {
    recipient: NodeSessionIdentity,
    required: Option<Contract>,
    attempts: Vec<Attempt>,
    send_error: Option<AskError>,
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
        let mut attempts = Vec::new();
        let mut send_error = None;
        for claim in connection::lookup_peers(manager, target) {
            match request(manager, claim, name, &contract, waker) {
                Ok(attempt) => attempts.push(attempt),
                Err(err) => {
                    // A local blocking-pool failure precedes any publisher
                    // admission check and must never report LookupError.AtCapacity.
                    let mapped = match err {
                        AskError::WorkerAtCapacity => AskError::Partition,
                        other => other,
                    };
                    send_error = Some(match send_error {
                        Some(current) => select_lookup_error(current, mapped),
                        None => mapped,
                    });
                }
            }
        }
        if attempts.is_empty() {
            return Err(send_error.unwrap_or(AskError::StaleRef));
        }
        Ok(Self {
            recipient,
            required,
            attempts,
            send_error,
        })
    }

    #[cfg(test)]
    pub(super) fn request_for_test(&self) -> u64 {
        self.attempts[0].pending.request_id
    }

    #[cfg(test)]
    pub(super) fn requests_for_test(&self) -> Vec<u64> {
        self.attempts
            .iter()
            .map(|attempt| attempt.pending.request_id)
            .collect()
    }

    /// Ready once a peer grants a valid offer or every peer has answered. A
    /// grant that does not decode or verify counts as that peer declining, so
    /// one faulty peer cannot end a lookup another peer can still answer.
    pub(super) fn ready(&self) -> bool {
        let mut complete = true;
        for attempt in &self.attempts {
            match attempt.pending.outcome.lock_or_recover().as_ref() {
                Some(reply) if reply.status == ReplyStatus::Success => {
                    if granted_offer(
                        reply,
                        attempt.lease.as_ref(),
                        self.recipient,
                        self.required.as_ref(),
                    )
                    .is_ok()
                    {
                        return true;
                    }
                }
                None => complete = false,
                Some(_) => {}
            }
        }
        complete
    }

    fn take(&mut self) -> Result<HewLocalPidId, AskError> {
        let mut error = self.send_error.unwrap_or(AskError::StaleRef);
        for attempt in &mut self.attempts {
            let Some(reply) = attempt.pending.outcome.lock_or_recover().take() else {
                continue;
            };
            if reply.status != ReplyStatus::Success {
                if definitive_issuer_denial(&reply) {
                    if let Some(lease) = attempt.lease.take() {
                        lease.disarm();
                    }
                }
                error = select_lookup_error(error, reply.ask_error);
                continue;
            }
            let offer = match granted_offer(
                &reply,
                attempt.lease.as_ref(),
                self.recipient,
                self.required.as_ref(),
            ) {
                Ok(offer) => offer,
                Err(declined) => {
                    // A grant that does not decode, or is not addressed to
                    // this lookup, ranks below the errors a lookup reports,
                    // so record which peer sent it.
                    let issuer = attempt.lease.as_ref().map_or_else(
                        || "an unknown peer".to_owned(),
                        |lease| format!("peer {}", lease.issuer.node_id),
                    );
                    crate::set_last_error(format!(
                        "remote lookup: declined the grant from {issuer}: {declined:?}"
                    ));
                    error = select_lookup_error(error, declined);
                    continue;
                }
            };
            let mut lease = attempt.lease.take().ok_or(AskError::StaleRef)?;
            lease.acquired = true;
            let owner = lease.owner.clone().ok_or(AskError::StaleRef)?;
            let descriptor = ImportedService::import(owner, offer, Some(lease));
            return local_handles::register_current_imported_actor(descriptor)
                .map_err(|_| AskError::LocalShutdown);
        }
        Err(error)
    }
}

/// The offer a granted reply carries, verified against the lookup's lease,
/// recipient and required contract.
fn granted_offer(
    reply: &ReplyOutcome,
    lease: Option<&LookupLease>,
    recipient: NodeSessionIdentity,
    required: Option<&Contract>,
) -> Result<ServiceOfferPayload, AskError> {
    let offer =
        envelope::decode_service_offer_payload(&reply.data).map_err(|_| AskError::DecodeFailure)?;
    let lease = lease.ok_or(AskError::StaleRef)?;
    verify(&offer, lease, recipient, required.ok_or(AskError::Refused)?)?;
    Ok(offer)
}

fn lookup_error_priority(error: AskError) -> u8 {
    match error {
        AskError::WorkerAtCapacity => 5,
        AskError::Refused => 4,
        AskError::VersionMismatch => 3,
        AskError::ConnectionDropped | AskError::Partition | AskError::Timeout => 2,
        AskError::LocalShutdown | AskError::Cancelled => 1,
        _ => 0,
    }
}

fn select_lookup_error(current: AskError, next: AskError) -> AskError {
    if lookup_error_priority(next) > lookup_error_priority(current) {
        next
    } else {
        current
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
    Filtered(Arc<names::Entry>, u32, Arc<Mutex<Option<bool>>>),
    Remote(RemoteLookup),
}

impl Lookup {
    pub(super) fn ready(&self) -> bool {
        match self {
            Self::Local(_) => true,
            Self::Filtered(_, _, admitted) => admitted.lock_or_recover().is_some(),
            Self::Remote(remote) => remote.ready(),
        }
    }

    pub(super) fn take(&mut self) -> Result<HewLocalPidId, AskError> {
        match self {
            Self::Local(token) => token.take().ok_or(AskError::StaleRef),
            Self::Filtered(entry, ty, admitted) => {
                if admitted.lock_or_recover().take() == Some(true) {
                    entry.local(*ty)
                } else {
                    Err(AskError::StaleRef)
                }
            }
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
        if waker.is_null() {
            return Err(AskError::StaleRef);
        }
        if deadline.expired() {
            return Err(AskError::Timeout);
        }
        // SAFETY: generated code lends both buffers for synchronous setup.
        let name = unsafe { hew_cabi::string::string_as_str(name) };
        if let Some(entry) = names::current(name) {
            if !entry.filtered() {
                return entry.local(ty).map(|actor| Lookup::Local(Some(actor)));
            }
            let result = Arc::new(Mutex::new(None));
            let output = Arc::downgrade(&result);
            // SAFETY: setup borrows a live waker.
            let wake = unsafe { OwnedWaker::retain(&*waker) };
            super::with_current_node_snapshot(|node| {
                let node = node?;
                // SAFETY: the current-node guard pins this manager.
                let manager = unsafe { node.conn_mgr.as_ref() }?;
                let peer = node.auth.node_identity()?;
                let region = node
                    .auth
                    .admission()
                    .map_or_else(Arc::default, |admission| Arc::from(admission.region()));
                entry.admit(
                    manager,
                    name.into(),
                    peer,
                    region,
                    Arc::default(),
                    move |accepted| {
                        if let Some(result) = output.upgrade() {
                            *result.lock_or_recover() = Some(accepted);
                            wake.wake();
                        }
                    },
                );
                Some(())
            })
            .ok_or(AskError::StaleRef)?;
            return Ok(Lookup::Filtered(entry, ty, result));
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
        blocked: None,
    }))
}
