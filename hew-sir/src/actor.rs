//! Actor identities, state seats and declaration-order protocol contracts.

use hew_types::{DefId, ResolvedTy};

use crate::{CallableId, SemModule};

/// Identity of one demanded actor declaration in this semantic module.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ActorId(pub u32);

/// A one-way entry adapter for a runtime producer's borrowed input buffer.
/// The selected handler remains the authority for message identity and fields.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ActorIngressAdapter {
    pub actor: ActorId,
    pub message: u32,
}

impl ActorIngressAdapter {
    /// Validate the exact protocol member before realizing its callback.
    ///
    /// # Errors
    /// Rejects an absent member or a handler outside the ingress protocol.
    pub fn handler(self, actors: &[SemActor]) -> Result<&SemActorHandler, String> {
        let handler = actors
            .get(self.actor.0 as usize)
            .filter(|actor| actor.id == self.actor)
            .and_then(|actor| {
                actor
                    .handlers
                    .iter()
                    .find(|handler| handler.message_id == self.message)
            })
            .ok_or("actor ingress adapter has no selected handler")?;
        if handler.return_ty != ResolvedTy::Unit
            || !matches!(
                handler.params.as_slice(),
                [] | [ResolvedTy::Bytes | ResolvedTy::String]
            )
        {
            return Err(
                "actor ingress adapter requires a unit handler with no field, bytes or string"
                    .into(),
            );
        }
        Ok(handler)
    }
}

/// The type of a compiler-synthesized static address handed to the runtime:
/// an actor ingress adapter or the bytes of a string literal. It is never a
/// source-language raw-pointer value.
#[must_use]
pub fn static_address_type() -> ResolvedTy {
    ResolvedTy::Pointer {
        is_mutable: false,
        pointee: Box::new(ResolvedTy::U8),
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemActorField {
    pub ty: ResolvedTy,
    pub mutable: bool,
    /// `init` initializes the field (D447): a spawn supplies no value and
    /// the seat is uninitialized until init's first store.
    pub deferred: bool,
}

/// A checker-selected receive protocol member and its private body.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemActorHandler {
    pub declaration: DefId,
    pub name: String,
    pub message_id: u32,
    pub wire_declaration: String,
    /// Periodic cadence selected from the checked duration literal.
    pub every_ns: Option<i64>,
    pub callable: CallableId,
    /// Message payload fields. A stream producer's last field is the caller's
    /// `Sink<T>`, owned by the body until its turn ends.
    pub params: Vec<ResolvedTy>,
    pub return_ty: ResolvedTy,
    /// Checker-selected `fails` semantics, independent of error rendering.
    pub declared_failure: bool,
    /// `receive gen fn`: the element type each `yield` sends to the sink.
    pub stream: Option<ResolvedTy>,
    /// How this handler's declared failure renders when a one-way submission
    /// leaves it with no caller. `None` when the handler cannot fail.
    pub failure_display: Option<SemFailureDisplay>,
    pub codec: Option<SemActorCodec>,
}

/// Portable actor values selected by the checker and resolved to SIR shapes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemActorCodec {
    pub params: Vec<std::sync::Arc<crate::SemWirePlans>>,
    pub reply: Option<std::sync::Arc<crate::SemWirePlans>>,
}

impl SemActorHandler {
    /// Whether a submission to this handler owes its sender no value. A unit
    /// handler qualifies, and so does a `fails` handler whose success is unit:
    /// its declared error becomes the actor's own fault, not a reply.
    #[must_use]
    pub fn owes_no_reply(&self) -> bool {
        if self.return_ty == ResolvedTy::Unit {
            return true;
        }
        self.failure_display.is_some()
            && matches!(&self.return_ty, ResolvedTy::Named { head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::Result), args, .. } if matches!(args.as_slice(), [ResolvedTy::Unit, _]))
    }
}

/// The rendering a `fails` handler's declared error uses for its fault text.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SemFailureDisplay {
    /// The error is already its own rendering: `fails string`.
    Identity,
    /// The demanded `Display::fmt` body for the error type.
    Callable(CallableId),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SemActorOverflow {
    Block,
    DropNew,
    DropOld,
    Fail,
    /// A full mailbox replaces the queued message carrying the same key, and
    /// applies [`SemActorCoalesce::fallback`] when no queued message matches.
    /// The projection itself is [`SemActor::coalesce`].
    Coalesce,
}

/// How a coalescing mailbox admits a message whose key is not already queued.
/// `block` is refused at check time: cooperative backpressure is the top-level
/// `overflow: block;` policy.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SemCoalesceFallback {
    DropNew,
    DropOld,
    Fail,
}

/// The key projection for one receive handler that declares the key parameter.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SemCoalesceKey {
    pub message: u32,
    /// Index into [`SemActorHandler::params`].
    pub param: u32,
    pub equality: hew_types::actor_protocol::CoalesceEq,
}

/// The checked coalescing contract for one actor.
///
/// Only the handlers that declare the key parameter carry a projection; a
/// handler without it keys on its own queued payload identity, so it never
/// merges with another message.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemActorCoalesce {
    pub fallback: SemCoalesceFallback,
    pub keys: Vec<SemCoalesceKey>,
}

/// One actor owns its initialized state through every strict receive turn.
/// Body parameters receive the exclusive state seat; mailbox and reply owners
/// cross separate explicit transfer boundaries.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemActor {
    pub id: ActorId,
    pub declaration: DefId,
    pub handle_ty: ResolvedTy,
    /// The enclosing binders' arguments this lambda actor instance was made
    /// at. Its handle type names only the protocol, so these distinguish it.
    pub lambda_args: Vec<ResolvedTy>,
    /// The checked interface implemented by this concrete provider.
    pub service_interface: Option<hew_types::NominalInstance>,
    /// Outer-to-inner supervisor interceptors specialized into this instance.
    pub interceptor_chain: Vec<ResolvedTy>,
    pub state_ty: ResolvedTy,
    pub fields: Vec<SemActorField>,
    pub init: Option<CallableId>,
    /// `#[on(start)]`: runs once after init, before the handle is published.
    pub start: Option<CallableId>,
    /// `#[on(stop)]` bodies in lexical order, run at the terminal transition
    /// with the state still initialized and before its cleanup.
    pub stop: Vec<CallableId>,
    /// `#[on(crash)]`: runs in the supervising context after a child trap is
    /// classified. The hook receives `CrashInfo` and returns `CrashAction`.
    pub crash: Option<CallableId>,
    /// `#[on(exit)]`: receives the typed link-exit notification.
    pub exit: Option<CallableId>,
    /// `#[on(down)]`: receives the typed monitor DOWN notification.
    pub down: Option<CallableId>,
    /// Private direct callees: plain methods, supervisor interceptor layers and
    /// original handlers behind wrappers. Each borrows this actor's state seat.
    pub methods: Vec<CallableId>,
    /// Fields borrowed by a direct private method, in declaration order.
    /// Protocol adapters without a source contract require complete state.
    pub method_fields: std::collections::BTreeMap<CallableId, Vec<u32>>,
    /// Fields a body of this actor may leave empty when it fails, itself or
    /// through a body it calls. Its caller finds them so on the failure edge.
    pub emptied_on_failure: std::collections::BTreeMap<CallableId, Vec<u32>>,
    /// Fields that may be empty when the `#[on(crash)]` hook starts, because
    /// some other body can fail with them moved out.
    pub emptied_before_crash: Vec<u32>,
    pub handlers: Vec<SemActorHandler>,
    /// Canonical graph shared by all acquisitions of this specialization.
    pub service_contract: Option<std::sync::Arc<[u8]>>,
    /// A dynamic spawn supplies two trailing i64 operands instead of constants.
    pub mailbox_dynamic: bool,
    pub mailbox_capacity: Option<u32>,
    pub mailbox_waiters: Option<u32>,
    pub overflow: SemActorOverflow,
    /// `Some` exactly when `overflow` is [`SemActorOverflow::Coalesce`].
    pub coalesce: Option<SemActorCoalesce>,
    pub max_heap_bytes: Option<u64>,
    /// `#[background]`: the actor's turns, waits and timers are not work.
    pub is_background: bool,
}

impl SemModule {
    #[must_use]
    pub fn actor(&self, id: ActorId) -> Option<&SemActor> {
        self.actors
            .get(id.0 as usize)
            .filter(|actor| actor.id == id)
    }
}

/// The actor declaration and type arguments a local reference names.
///
/// Direct, supervised and imported references share the actor type.
pub(crate) fn local_actor_instance(
    ty: &ResolvedTy,
) -> Option<hew_types::resolved_ty::NominalInstance> {
    ty.actor_handle_instance()
}

impl SemActor {
    /// Check the descriptor against exactly the operations with wire codecs.
    #[must_use]
    pub fn has_matching_contract(&self) -> bool {
        let mut handlers = self
            .handlers
            .iter()
            .filter(|handler| handler.codec.is_some());
        let Some(bytes) = &self.service_contract else {
            // Local codecs need no distributed descriptor.
            return true;
        };
        let Ok(contract) = hew_codec::contract::Contract::decode(bytes) else {
            return false;
        };
        let mut operations = contract.operations;
        handlers.all(|handler| {
            operations
                .remove(&handler.wire_declaration)
                .is_some_and(|sig| {
                    sig.fails == handler.declared_failure
                        && sig.request.len() == handler.params.len()
                })
        }) && operations.is_empty()
    }

    /// A provider can have private handlers. An import promises that every
    /// operation on its public handle can be encoded and called.
    #[must_use]
    pub fn admits_service(&self, export: bool) -> bool {
        if self.service_contract.is_none() {
            return false;
        }
        if export {
            self.handlers.iter().any(|handler| handler.codec.is_some())
        } else {
            !self.handlers.is_empty() && self.handlers.iter().all(|handler| handler.codec.is_some())
        }
    }

    /// Whether this actor's handle is an anonymous actor's `actor(M) -> R`.
    ///
    /// A lambda actor is spawned from an expression rather than a declaration.
    #[must_use]
    pub fn is_lambda(&self) -> bool {
        matches!(
            self.handle_ty,
            ResolvedTy::Named {
                head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::ActorFn),
                ..
            }
        )
    }

    /// A message may address this actor through its handle or its role.
    #[must_use]
    pub fn admits_target(&self, ty: &ResolvedTy) -> bool {
        *ty == self.handle_ty
    }

    /// Every private body entered with this actor's exclusive state seat.
    pub fn bodies(&self) -> impl Iterator<Item = CallableId> + '_ {
        self.init
            .into_iter()
            .chain(self.start)
            .chain(self.stop.iter().copied())
            .chain(self.crash)
            .chain(self.exit)
            .chain(self.down)
            .chain(self.methods.iter().copied())
            .chain(self.handlers.iter().map(|handler| handler.callable))
    }

    /// The receive protocol owns request parameter order and the reply value;
    /// the call site's admission policy determines whether its `ActorError`
    /// can return a sealed message. Source and downstream verifiers consume
    /// this same signature.
    ///
    /// # Errors
    /// Rejects an unknown protocol member or an unresolved reply type.
    pub fn ask_signature(
        &self,
        defs: &hew_types::DefTable,
        protocol: &ActorCallProtocol,
    ) -> Result<crate::SemSignature, String> {
        if self.id != protocol.actor {
            return Err("ask names a different actor protocol".into());
        }
        let handler = self
            .handlers
            .iter()
            .find(|handler| handler.message_id == protocol.message)
            .ok_or("ask has no exact receive protocol member")?;
        if !self.admits_target(&protocol.target) {
            return Err("ask target is neither this actor's handle nor its role".into());
        }
        let mut params = vec![crate::SemAbiParam {
            ty: protocol.target.clone(),
            passing: crate::SemParamPassing::Consume,
            caller_visible_projection: false,
        }];
        let request_params = if protocol.sealed {
            vec![hew_types::runtime_call::actor_request_owner_ty()]
        } else {
            handler.params.clone()
        };
        params.extend(request_params.iter().map(|ty| crate::SemAbiParam {
            ty: ty.clone(),
            passing: crate::SemParamPassing::Consume,
            caller_visible_projection: false,
        }));
        if protocol.sealed && protocol.metadata {
            return Err("a sealed request already owns its metadata".into());
        }
        if protocol.metadata {
            params.push(metadata_parameter());
        }
        let [reply, error] = result_parts(&protocol.result)
            .ok_or("a completion call must return its checked Result")?;
        let ResolvedTy::Named { head, args, .. } = error else {
            return Err("ask lacks its completion envelope".into());
        };
        let [failure, request] = args.as_slice() else {
            return Err("ask envelope lacks its failure and request parameters".into());
        };
        if *head != hew_types::KnownDecl::ActorError.head() {
            return Err("ask must return the checked ActorError envelope".into());
        }
        // A Result returned as data is the entire reply. Only a declared
        // `fails E` moves the inner error into ActorError.Failed.
        let matches_protocol = if handler.declared_failure {
            result_parts(&handler.return_ty).is_some_and(|[ok, err]| ok == reply && err == failure)
        } else {
            handler.return_ty == *reply && failure.to_ty() == hew_types::Ty::never_type()
        };
        if !matches_protocol {
            return Err("ask reply differs from its receive protocol".into());
        }
        let request = request.to_ty();
        if protocol.policy == hew_types::actor_delivery::SendPolicy::Declared {
            if protocol.sealed || request != hew_types::Ty::never_type() {
                return Err("a waiting completion call cannot carry a sealed request".into());
            }
        } else {
            let (request_target, payload, policy) =
                hew_types::actor_delivery::message_parts(&request)
                    .ok_or("ask rejection lacks its addressed request type")?;
            let (method, parameters, success, request_failure) =
                hew_types::actor_delivery::request_parts(payload)
                    .ok_or("ask rejection lacks its sealed handler protocol")?;
            if *request_target != protocol.target.to_ty()
                || policy != protocol.policy
                || (method.id.declaration() != handler.declaration
                    && !(self.is_lambda()
                        && defs.kind(method.id.declaration())
                            == hew_types::DeclarationKind::RequestProtocol))
                || *parameters
                    != hew_types::Ty::Tuple(handler.params.iter().map(ResolvedTy::to_ty).collect())
                || *success != reply.to_ty()
                || *request_failure != failure.to_ty()
            {
                return Err("sealed request differs from the admitted handler protocol".into());
            }
        }
        Ok(crate::SemSignature {
            failure_domain: hew_types::CallableFailureDomain::HewFault,
            params,
            return_ty: protocol.result.clone(),
        })
    }

    /// Check the handle spelling this descriptor answers to.
    fn validate_handle(&self) -> Result<(), String> {
        // A named actor is addressed by its own type. An anonymous actor has no
        // source nominal to name, so its handle is `actor(M) -> R` and the
        // protocol it must agree with is its single handler's.
        match &self.handle_ty {
            ResolvedTy::Named {
                head: hew_types::TypeHead::Actor(_),
                ..
            } => {
                if self
                    .handle_ty
                    .actor_handle_instance()
                    .is_none_or(|instance| instance.nominal.declaration() != self.declaration)
                {
                    return Err("actor handle refers to another declaration".into());
                }
            }
            ResolvedTy::Named {
                head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::ActorFn),
                args,
                ..
            } => {
                let [msg, reply] = args.as_slice() else {
                    return Err("an anonymous actor handle carries its message and reply".into());
                };
                let [handler] = self.handlers.as_slice() else {
                    return Err("an anonymous actor declares exactly one handler".into());
                };
                let expected_msg = match handler.params.as_slice() {
                    [] => ResolvedTy::Tuple(Vec::new()),
                    [only] => only.clone(),
                    many => ResolvedTy::Tuple(many.to_vec()),
                };
                if *msg != expected_msg || *reply != handler.return_ty {
                    return Err("anonymous actor handle differs from its handler's protocol".into());
                }
            }
            _ => return Err("actor descriptor requires a typed local handle".into()),
        }
        Ok(())
    }

    fn validate_lifecycle_signature(
        &self,
        defs: &hew_types::DefTable,
        body: crate::CallableId,
        callable: &crate::SemCallable,
    ) -> Result<(), String> {
        let typed = if self.crash == Some(body) {
            Some((
                hew_types::BuiltinType::CrashInfo,
                hew_types::BuiltinType::CrashAction,
            ))
        } else if self.exit == Some(body) {
            Some((
                hew_types::BuiltinType::CrashNotification,
                hew_types::BuiltinType::Unit,
            ))
        } else if self.down == Some(body) {
            Some((
                hew_types::BuiltinType::DownNotification,
                hew_types::BuiltinType::Unit,
            ))
        } else {
            None
        };
        let expected_params = usize::from(typed.is_some()) + 1;
        let expected_return = match typed {
            Some((_, hew_types::BuiltinType::CrashAction)) => {
                ResolvedTy::named_builtin(hew_types::BuiltinType::CrashAction, Vec::new())
            }
            _ => ResolvedTy::Unit,
        };
        let payload_matches = typed.is_none_or(|(expected, _)| {
            callable.signature.params.get(1).is_some_and(|parameter| {
                parameter.ty.is_builtin(expected)
                    && parameter
                        .ty
                        .nominal_instance(defs)
                        .is_some_and(|instance| instance.args.is_empty())
            })
        });
        if callable.signature.params.len() != expected_params
            || callable.signature.return_ty != expected_return
            || !payload_matches
        {
            return Err("lifecycle hook signature differs from its declared kind".into());
        }
        Ok(())
    }

    /// Add a private body that borrows only `fields`, or all of the state.
    pub(crate) fn add_method(&mut self, body: CallableId, fields: Option<&Vec<u32>>) {
        self.methods.push(body);
        if let Some(fields) = fields {
            self.method_fields.insert(body, fields.clone());
        }
    }

    fn validate_method_fields(&self) -> Result<(), String> {
        for (method, fields) in &self.method_fields {
            if !self.methods.contains(method)
                || fields.windows(2).any(|pair| pair[0] >= pair[1])
                || fields
                    .last()
                    .is_some_and(|field| *field as usize >= self.fields.len())
            {
                return Err("private method state inputs differ from the actor descriptor".into());
            }
        }
        Ok(())
    }

    fn validate_mailbox(&self) -> Result<(), String> {
        match (self.mailbox_capacity, self.mailbox_waiters) {
            (None, None) if self.mailbox_dynamic || self.overflow == SemActorOverflow::Block => {
                Ok(())
            }
            (Some(capacity), Some(waiters))
                if !self.mailbox_dynamic
                    && capacity != 0
                    && i32::try_from(capacity).is_ok()
                    && i32::try_from(waiters).is_ok() =>
            {
                Ok(())
            }
            _ => Err("actor mailbox bounds do not match the signed spawn ABI".into()),
        }
    }

    pub(crate) fn validate(&self, module: &SemModule) -> Result<(), String> {
        if module.actor(self.id) != Some(self) {
            return Err("actor descriptor is not at its canonical index".into());
        }
        self.validate_handle()?;
        self.validate_method_fields()?;
        self.validate_mailbox()?;
        for (layer, _) in self.interceptor_chain.iter().enumerate() {
            if !self.methods.iter().filter_map(|id| module.callable(*id)).any(|callable| {
                matches!(callable.instance, crate::CallableInstance::ActorSupervisorIntercept { layer: index }
                    if index as usize == layer)
            }) {
                return Err("actor interceptor chain omits a specialized supervisor layer".into());
            }
        }
        if self.state_ty
            != ResolvedTy::Tuple(self.fields.iter().map(|field| field.ty.clone()).collect())
        {
            return Err("actor state differs from its declaration-order fields".into());
        }
        let mut messages = std::collections::BTreeSet::new();
        let mut bodies = std::collections::BTreeSet::new();
        let hooks = self
            .start
            .iter()
            .chain(&self.stop)
            .chain(self.crash.iter())
            .chain(self.exit.iter())
            .chain(self.down.iter());
        for (body, handler) in self
            .init
            .iter()
            .chain(hooks.clone())
            .chain(&self.methods)
            .map(|id| (*id, None))
            .chain(
                self.handlers
                    .iter()
                    .map(|handler| (handler.callable, Some(handler))),
            )
        {
            let callable = module
                .callables
                .iter()
                .find(|callable| callable.id == body)
                .ok_or("actor body has no callable header")?;
            if !bodies.insert(body) || callable.kind != crate::SemCallableKind::HewActor(self.id) {
                return Err("actor body has an inconsistent owner or repeated identity".into());
            }
            let Some(receiver) = callable.signature.params.first() else {
                return Err("actor body has no state receiver".into());
            };
            if receiver.ty != self.state_ty
                || receiver.passing != crate::SemParamPassing::BorrowMut
                || !receiver.caller_visible_projection
            {
                return Err("actor body requires the exact exclusive state ABI".into());
            }
            if let Some(handler) = handler {
                if !messages.insert(handler.message_id)
                    || callable.declaration != handler.declaration
                    || callable.signature.return_ty != handler.return_ty
                    || callable
                        .signature
                        .params
                        .iter()
                        .skip(1)
                        .map(|param| &param.ty)
                        .ne(handler.params.iter())
                {
                    return Err(
                        "actor receive callable differs from its unique protocol member".into(),
                    );
                }
            } else if self.init == Some(body) {
                if callable.signature.return_ty != ResolvedTy::Unit {
                    return Err("actor init must return unit".into());
                }
            } else if hooks.clone().any(|hook| *hook == body) {
                self.validate_lifecycle_signature(&module.defs, body, callable)?;
            }
            let lends = self.methods.contains(&body);
            for parameter in callable.signature.params.iter().skip(1) {
                let own = crate::OwnKind::of_ty(&parameter.ty, &module.type_facts)?;
                let admitted = match parameter.passing {
                    crate::SemParamPassing::ReadOnly => own == crate::OwnKind::None,
                    crate::SemParamPassing::Consume => own == crate::OwnKind::Owned,
                    crate::SemParamPassing::Borrow => lends && own == crate::OwnKind::Owned,
                    crate::SemParamPassing::BorrowMut => false,
                };
                if !admitted {
                    return Err("actor body parameter passing differs from its ownership".into());
                }
            }
        }
        Ok(())
    }
}

pub(crate) fn verify_places(
    function: &crate::SemFunction,
    actor: Option<&SemActor>,
    instance: Option<&crate::CallableInstance>,
) -> Result<(), String> {
    let places: Vec<_> = function
        .places
        .iter()
        .filter(|place| matches!(place.origin, crate::PlaceOrigin::ActorState { .. }))
        .collect();
    if places.is_empty() && actor.is_none() {
        return Ok(());
    }
    let actor = actor.ok_or("actor state access has no enclosing actor body")?;
    let receiver = function
        .params
        .first()
        .ok_or("actor body has no state receiver")?;
    let field_count = if matches!(
        instance,
        Some(crate::CallableInstance::ActorSupervisorIntercept { .. })
    ) {
        0
    } else {
        actor.fields.len()
    };
    if receiver.ty != actor.state_ty
        || receiver.own != crate::OwnKind::Guaranteed
        || places.len() != field_count
    {
        return Err("actor body must borrow its complete exclusive state".into());
    }
    for (index, (place, field)) in places.iter().zip(&actor.fields).enumerate() {
        let expected_index = u32::try_from(index).map_err(|_| "actor field count exceeds u32")?;
        let crate::PlaceOrigin::ActorState {
            actor: place_actor,
            state,
            field: place_field,
            initialized,
        } = place.origin
        else {
            unreachable!("filtered to actor state places")
        };
        if place.ty != field.ty
            || place_actor != actor.id
            || state != receiver.value
            || place_field != expected_index
        {
            return Err("actor place differs from its declared state field".into());
        }
        if initialized == (field.deferred && actor.init == Some(function.callable)) {
            return Err(
                "actor place initialization differs from its field's init ownership".into(),
            );
        }
    }
    Ok(())
}

pub(crate) fn verify_operation(
    function: &crate::SemFunction,
    op: &crate::SemOp,
    types: &std::collections::HashMap<crate::ValueId, ResolvedTy>,
    facts: &crate::ownership::TypeFactTable,
    actor: Option<&SemActor>,
) -> Option<Result<(), String>> {
    use crate::SemOpKind;
    let mut state_place = None;
    op.kind.visit_places(|id| {
        if let Some(place) = function.places.iter().find(|place| {
            place.id == id && matches!(place.origin, crate::PlaceOrigin::ActorState { .. })
        }) {
            state_place = Some(place);
        }
    });
    let place = state_place?;
    Some((|| {
        let actor = actor.ok_or("state operation is outside its actor body")?;
        let crate::PlaceOrigin::ActorState {
            actor: id, field, ..
        } = place.origin
        else {
            unreachable!()
        };
        if actor.id != id {
            return Err("state operation crosses actor identities".into());
        }
        let field = actor
            .fields
            .get(field as usize)
            .ok_or("unknown actor state field")?;
        match &op.kind {
            // Registration observes availability. The defer plan independently
            // verifies the complete set of free places and their lifetimes.
            SemOpKind::RegisterDefer { .. } => {}
            // Init's fault path releases a deferred seat it initialized (D447).
            SemOpKind::EndLifetime { .. }
                if field.deferred && actor.init == Some(function.callable) =>
            {
                if !op.results.is_empty() {
                    return Err("actor state release has no result".into());
                }
            }
            SemOpKind::LoadCopy { .. } | SemOpKind::LoadBorrow { .. } => {
                let [result] = op.results.as_slice() else {
                    return Err("actor state load needs one result".into());
                };
                let expected = if matches!(op.kind, SemOpKind::LoadBorrow { .. }) {
                    crate::OwnKind::Guaranteed
                } else {
                    crate::OwnKind::of_ty(&field.ty, facts)?
                };
                if result.ty != field.ty || result.own != expected {
                    return Err("actor state load changes field type or ownership".into());
                }
                if matches!(op.kind, SemOpKind::LoadCopy { .. })
                    && facts
                        .get(&hew_types::TypeInstanceKey(field.ty.clone()))
                        .is_none_or(|row| row.clone == hew_types::CloneKind::None)
                {
                    return Err("actor state field has no copy operation".into());
                }
            }
            SemOpKind::StoreAssign { value, .. } => {
                if !field.mutable && actor.init != Some(function.callable) {
                    return Err("actor state assignment requires a mutable field".into());
                }
                if !op.results.is_empty() || types.get(&value.value) != Some(&field.ty) {
                    return Err("actor state replacement requires one exact field value".into());
                }
            }
            // A transform or a `var self` call empties the seat for the length
            // of one call and publishes the receiver back with `StoreInit`.
            // The flow rules own the pairing: a take leaves the seat
            // uninitialized, and the seat must be initialized again at every
            // exit.
            SemOpKind::LoadTake { .. } => {
                let [result] = op.results.as_slice() else {
                    return Err("actor state take needs one result".into());
                };
                if result.ty != field.ty || result.own != crate::OwnKind::of_ty(&field.ty, facts)? {
                    return Err("actor state take changes field type or ownership".into());
                }
            }
            SemOpKind::StoreInit { value, .. } => {
                if !field.mutable && actor.init != Some(function.callable) {
                    return Err("actor state assignment requires a mutable field".into());
                }
                if !op.results.is_empty() || types.get(&value.value) != Some(&field.ty) {
                    return Err("actor state initialization requires one exact field value".into());
                }
            }
            _ => return Err("a handler cannot end or extract an actor state seat".into()),
        }
        Ok(())
    })())
}

/// Checked request and reply contract for a completion call.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ActorCallProtocol {
    pub actor: ActorId,
    pub message: u32,
    pub target: ResolvedTy,
    pub result: ResolvedTy,
    pub policy: hew_types::actor_delivery::SendPolicy,
    pub sealed: bool,
    /// A fresh request borrows a trailing snapshot only inside a lexical scope.
    pub metadata: bool,
}

impl ActorCallProtocol {
    /// The operation is an affine owner, distinct from a scope-owned task.
    #[must_use]
    pub fn operation_ty(&self) -> ResolvedTy {
        ResolvedTy::named_builtin(hew_types::BuiltinType::ActorCall, vec![self.result.clone()])
    }
}

/// Local observation boundary selected by the checked runtime family.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LocalObservationKind {
    Link,
    /// `link(a, on_partition: LinkPartition.Unlink)`: a link that a partition
    /// only removes.
    LinkUnlinkOnPartition,
    Monitor,
    Unlink,
    Demonitor,
}

impl LocalObservationKind {
    fn signature(
        self,
        target: &ResolvedTy,
        result: &ResolvedTy,
    ) -> Result<crate::SemSignature, String> {
        let valid_target = match self {
            LocalObservationKind::Demonitor => *target == ResolvedTy::U64,
            _ => target.to_ty().as_actor_handle().is_some(),
        };
        let valid_result = match self {
            LocalObservationKind::Link
            | LocalObservationKind::LinkUnlinkOnPartition
            | LocalObservationKind::Monitor => result_parts(result).is_some_and(|[ok, error]| {
                error.is_builtin(hew_types::BuiltinType::LinkError)
                    && if self == LocalObservationKind::Monitor {
                        ok.is_builtin(hew_types::BuiltinType::MonitorRef)
                    } else {
                        *ok == ResolvedTy::Unit
                    }
            }),
            _ => *result == ResolvedTy::Unit,
        };
        if !valid_target || !valid_result {
            return Err("local observation changes its checked signature".into());
        }
        Ok(crate::SemSignature {
            failure_domain: hew_types::CallableFailureDomain::HewFault,
            params: vec![crate::SemAbiParam {
                ty: target.clone(),
                passing: crate::SemParamPassing::Borrow,
                caller_visible_projection: false,
            }],
            return_ty: result.clone(),
        })
    }
}

/// Actor boundary selected from an exact demanded protocol.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LifecycleTarget {
    Actor(ActorId),
    Supervisor(crate::SupervisorId),
}

impl LifecycleTarget {
    fn handle_ty(
        self,
        actors: &[SemActor],
        supervisors: &[crate::SemSupervisor],
    ) -> Result<ResolvedTy, String> {
        match self {
            Self::Actor(id) => {
                let actor = actors
                    .get(id.0 as usize)
                    .filter(|actor| actor.id == id)
                    .ok_or("unknown lifecycle actor identity")?;
                Ok(actor.handle_ty.clone())
            }
            Self::Supervisor(id) => {
                let supervisor = supervisors
                    .get(id.0 as usize)
                    .filter(|supervisor| supervisor.id == id)
                    .ok_or("unknown lifecycle supervisor identity")?;
                Ok(supervisor.handle_ty.clone())
            }
        }
    }
}

/// Actor boundary selected from an exact demanded protocol.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ActorOperation {
    /// Compare actor identity without resolving a role or exercising grant rights.
    Identity {
        target: ResolvedTy,
    },
    LocalObservation {
        kind: LocalObservationKind,
        target: ResolvedTy,
        result: ResolvedTy,
    },
    /// Start an owned completion operation without waiting for admission or reply.
    CallStart(ActorCallProtocol),
    /// Consume an operation selected as ready, materializing its checked result.
    CallTake(ActorCallProtocol),
    Stop(LifecycleTarget),
    Terminate(LifecycleTarget),
    /// Wait for the target's end. `true` when the wait returns the end as a
    /// `DownReason`: every compiled program, which loads `std.link_monitor`.
    AwaitStopped(LifecycleTarget, bool),
    AwaitRestarted(LifecycleTarget),
    Spawn(ActorId),
    /// The running actor's own handle — bare `self` in an actor body. Takes no
    /// operands: the handle is the actor the boundary already runs inside.
    SelfHandle(ActorId),
    /// Query or change the limits of the executing turn.
    MailboxLimits,
    /// Register a producer request with the consumer's sink as its last
    /// payload field. The first read submits the request to the mailbox.
    StreamStart {
        metadata: bool,
        actor: ActorId,
        message: u32,
        /// The handle or role the request addresses.
        target: ResolvedTy,
    },
    /// Transfer one checked request to its actor-owned one-shot timer.
    TimerSchedule {
        metadata: bool,
        actor: ActorId,
        message: u32,
        policy: hew_types::actor_delivery::SendPolicy,
    },
    Submit {
        actor: ActorId,
        admission: hew_types::actor_delivery::Admission,
        policy: hew_types::actor_delivery::SendPolicy,
        message_ty: ResolvedTy,
        result_ty: ResolvedTy,
    },
    /// Construct the supervisor from its config, spawn every declared child
    /// through its spawn callable and start supervising. The result is the
    /// supervisor's handle. `nested` says that a supervisor's child body makes
    /// the supervisor its role holds.
    SupervisorSpawn {
        supervisor: crate::SupervisorId,
        nested: bool,
    },
    /// Produce one declared child's stable role, composing the owner role
    /// when the supervisor is itself a nested child.
    SupervisorChild {
        supervisor: crate::SupervisorId,
        child: u32,
    },
    /// Capture the evaluated template keys of a restartable initial member.
    SupervisorReplay {
        supervisor: crate::SupervisorId,
        child: u32,
        spawn: crate::CallableId,
        keys: Vec<ResolvedTy>,
    },
    SupervisorStart {
        supervisor: crate::SupervisorId,
        child: u32,
        spawn: crate::CallableId,
        keys: Vec<ResolvedTy>,
        result: ResolvedTy,
    },
    RetryStart {
        keys: ResolvedTy,
        result: ResolvedTy,
    },
    /// Retain the supervisor and the declaration index.
    SupervisorChildren {
        supervisor: crate::SupervisorId,
        child: u32,
    },
}

impl ActorOperation {
    /// Whether the boundary can park its invocation. Starting a stream only
    /// registers the request. Its first read can wait for mailbox admission.
    /// Linking or monitoring a remote actor waits for acknowledgement.
    /// A local actor handle can name a remote peer.
    #[must_use]
    pub const fn may_suspend(&self) -> bool {
        match self {
            Self::AwaitStopped(..)
            | Self::AwaitRestarted(_)
            | Self::SupervisorSpawn { .. }
            | Self::SupervisorStart { .. }
            | Self::RetryStart { .. }
            | Self::LocalObservation {
                kind:
                    LocalObservationKind::Link
                    | LocalObservationKind::LinkUnlinkOnPartition
                    | LocalObservationKind::Monitor,
                ..
            } => true,
            Self::Submit { admission, .. } => admission.may_suspend(),
            _ => false,
        }
    }

    /// These boundaries publish their typed result before discharging retained
    /// payloads. A cleanup fault therefore belongs to the normal successor,
    /// which first acquires the result and then dispatches cleanup.
    #[must_use]
    pub const fn retains_cleanup_fault(&self) -> bool {
        matches!(self, Self::Submit { .. } | Self::CallTake(_))
    }

    /// The supervisor boundaries: every one consumes handles and produces a
    /// handle, a role or nothing.
    fn supervisor_signature(
        &self,
        actors: &[SemActor],
        supervisors: &[crate::SemSupervisor],
    ) -> Result<crate::SemSignature, String> {
        let (Self::SupervisorSpawn { supervisor: id, .. }
        | Self::SupervisorChild { supervisor: id, .. }
        | Self::SupervisorChildren { supervisor: id, .. }) = self
        else {
            return Err("operation is not a supervisor boundary".into());
        };
        let supervisor = supervisors
            .get(id.0 as usize)
            .filter(|supervisor| supervisor.id == *id)
            .ok_or("unknown supervisor identity")?;
        let consume = |types: Vec<ResolvedTy>, return_ty| crate::SemSignature {
            failure_domain: hew_types::CallableFailureDomain::HewFault,
            params: types
                .into_iter()
                .map(|ty| crate::SemAbiParam {
                    ty,
                    passing: crate::SemParamPassing::Consume,
                    caller_visible_projection: false,
                })
                .collect(),
            return_ty,
        };
        Ok(match self {
            Self::SupervisorSpawn { .. } => {
                let mut arguments = supervisor.config.clone();
                for _ in supervisor.backoff_children() {
                    arguments.extend([ResolvedTy::Duration, ResolvedTy::Duration]);
                }
                for _ in supervisor.stop_bound_children() {
                    arguments.push(ResolvedTy::Duration);
                }
                for _ in supervisor.children.iter().filter(|child| child.is_set) {
                    arguments.extend([ResolvedTy::I64, ResolvedTy::I64]);
                }
                arguments.extend([ResolvedTy::I64, ResolvedTy::Duration]);
                consume(arguments, supervisor.handle_ty.clone())
            }
            Self::SupervisorChild { child, .. }
                if supervisor
                    .children
                    .get(*child as usize)
                    .is_some_and(|decl| decl.is_set) =>
            {
                return Err("set cannot be projected as a singleton".into())
            }
            Self::SupervisorChild { child, .. } => consume(
                vec![supervisor.handle_ty.clone()],
                supervisor.child_handle_ty(*child as usize, actors, supervisors)?,
            ),
            Self::SupervisorChildren { child, .. } => consume(
                vec![supervisor.handle_ty.clone()],
                supervisor.children_ty(*child as usize, actors, supervisors)?,
            ),
            _ => consume(vec![supervisor.handle_ty.clone()], ResolvedTy::Unit),
        })
    }

    fn completion_signature(
        &self,
        defs: &hew_types::DefTable,
        actors: &[SemActor],
    ) -> Result<crate::SemSignature, String> {
        let (Self::CallStart(protocol) | Self::CallTake(protocol)) = self else {
            return Err("operation is not a completion boundary".into());
        };
        let actor = actors
            .get(protocol.actor.0 as usize)
            .filter(|actor| actor.id == protocol.actor)
            .ok_or("unknown completion actor identity")?;
        let mut signature = actor.ask_signature(defs, protocol)?;
        match self {
            Self::CallStart(_) => {
                signature.params[0].passing = crate::SemParamPassing::Borrow;
                signature.return_ty = protocol.operation_ty();
            }
            Self::CallTake(_) => {
                signature.params = vec![
                    crate::SemAbiParam {
                        ty: protocol.operation_ty(),
                        passing: crate::SemParamPassing::Consume,
                        caller_visible_projection: false,
                    },
                    crate::SemAbiParam {
                        ty: protocol.target.clone(),
                        passing: crate::SemParamPassing::Borrow,
                        caller_visible_projection: false,
                    },
                ];
            }
            _ => unreachable!(),
        }
        Ok(signature)
    }

    /// Project the exact boundary ABI from the demanded actor protocol.
    ///
    /// # Errors
    /// Refuses missing actors, handlers, init bodies or incompatible sends.
    #[allow(
        clippy::too_many_lines,
        reason = "the actor boundary match is the single signature authority for all actor operations"
    )]
    pub fn signature<'a>(
        &self,
        defs: &hew_types::DefTable,
        actors: &[SemActor],
        supervisors: &[crate::SemSupervisor],
        callable: impl Fn(
            crate::CallableId,
        ) -> Option<(&'a crate::CallableInstance, crate::SemSignature)>,
    ) -> Result<crate::SemSignature, String> {
        if matches!(
            self,
            Self::SupervisorStart { .. } | Self::SupervisorReplay { .. } | Self::RetryStart { .. }
        ) {
            let (member, return_ty) = match self {
                Self::SupervisorStart { result, .. } | Self::RetryStart { result, .. } => {
                    let [member, error] = result_parts(result).ok_or("start requires a Result")?;
                    if !matches!(error, ResolvedTy::Named {head, args, ..} if *head == hew_types::KnownDecl::StartError.head() && args.as_slice() == std::slice::from_ref(member))
                    {
                        return Err("start requires the member's StartError".into());
                    }
                    (member.clone(), result.clone())
                }
                Self::SupervisorReplay {
                    supervisor, child, ..
                } => {
                    let owner = supervisors
                        .get(supervisor.0 as usize)
                        .ok_or("unknown supervisor")?;
                    let decl = owner.children.get(*child as usize).ok_or("unknown set")?;
                    if decl.count.is_none() || decl.restart == crate::SemRestartPolicy::Temporary {
                        return Err("replay requires a restartable initial member".into());
                    }
                    (
                        owner.child_handle_ty(*child as usize, actors, supervisors)?,
                        ResolvedTy::Unit,
                    )
                }
                _ => unreachable!(),
            };
            let types = match self {
                Self::SupervisorReplay {
                    supervisor,
                    child,
                    spawn,
                    keys,
                }
                | Self::SupervisorStart {
                    supervisor,
                    child,
                    spawn,
                    keys,
                    ..
                } => {
                    let owner = supervisors
                        .get(supervisor.0 as usize)
                        .filter(|s| s.id == *supervisor)
                        .ok_or("unknown supervisor")?;
                    let decl = owner.children.get(*child as usize).ok_or("unknown set")?;
                    let (instance, ctor) = callable(*spawn).ok_or("unknown start constructor")?;
                    if !matches!(instance, crate::CallableInstance::SupervisorMember {supervisor: id, child:index, ..} if id == supervisor && index == child)
                    {
                        return Err("start constructor belongs to another declaration".into());
                    }
                    let types: Vec<_> = std::iter::once(owner.handle_ty.clone())
                        .chain(keys.iter().cloned())
                        .collect();
                    if !decl.is_set
                        || owner.child_handle_ty(*child as usize, actors, supervisors)? != member
                        || ctor.return_ty != member
                        || ctor.params.iter().map(|p| &p.ty).ne(types.iter())
                        || ctor.params[0].passing != crate::SemParamPassing::Consume
                        || ctor.params.iter().skip(1).any(|p| {
                            p.passing != crate::SemParamPassing::ReadOnly
                                && p.passing
                                    != if decl.restart == crate::SemRestartPolicy::Temporary {
                                        crate::SemParamPassing::Consume
                                    } else {
                                        crate::SemParamPassing::Borrow
                                    }
                        })
                    {
                        return Err("start constructor differs from the set or its keys".into());
                    }
                    types
                }
                Self::RetryStart { keys, .. }
                    if *keys
                        == ResolvedTy::named_builtin(
                            hew_types::BuiltinType::StartKeys,
                            vec![member],
                        ) =>
                {
                    vec![keys.clone()]
                }
                _ => return Err("retry requires the member's sealed keys".into()),
            };
            return Ok(crate::SemSignature {
                failure_domain: hew_types::CallableFailureDomain::HewFault,
                params: types
                    .into_iter()
                    .map(|ty| crate::SemAbiParam {
                        ty,
                        passing: crate::SemParamPassing::Consume,
                        caller_visible_projection: false,
                    })
                    .collect(),
                return_ty,
            });
        }
        if matches!(self, Self::CallStart(_) | Self::CallTake(_)) {
            return self.completion_signature(defs, actors);
        }
        if let Self::Stop(target)
        | Self::Terminate(target)
        | Self::AwaitStopped(target, _)
        | Self::AwaitRestarted(target) = self
        {
            let return_ty = if matches!(self, Self::AwaitStopped(_, true)) {
                ResolvedTy::named_builtin(hew_types::BuiltinType::DownReason, Vec::new())
            } else {
                ResolvedTy::Unit
            };
            return Ok(crate::SemSignature {
                failure_domain: hew_types::CallableFailureDomain::HewFault,
                params: vec![crate::SemAbiParam {
                    ty: target.handle_ty(actors, supervisors)?,
                    passing: crate::SemParamPassing::Borrow,
                    caller_visible_projection: false,
                }],
                return_ty,
            });
        }
        if let Self::Identity { target } = self {
            if !matches!(
                target,
                ResolvedTy::Named {
                    head: hew_types::TypeHead::Actor(_),
                    ..
                }
            ) {
                return Err("actor identity requires an actor handle".into());
            }
            return Ok(crate::SemSignature {
                failure_domain: hew_types::CallableFailureDomain::HewFault,
                params: vec![
                    crate::SemAbiParam {
                        ty: target.clone(),
                        passing: crate::SemParamPassing::Borrow,
                        caller_visible_projection: false,
                    };
                    2
                ],
                return_ty: ResolvedTy::Bool,
            });
        }
        if let Self::LocalObservation {
            kind,
            target,
            result,
        } = self
        {
            return kind.signature(target, result);
        }
        let consume = |types: Vec<ResolvedTy>, return_ty| crate::SemSignature {
            failure_domain: hew_types::CallableFailureDomain::HewFault,
            params: types
                .into_iter()
                .map(|ty| crate::SemAbiParam {
                    ty,
                    passing: crate::SemParamPassing::Consume,
                    caller_visible_projection: false,
                })
                .collect(),
            return_ty,
        };
        if matches!(self, Self::MailboxLimits) {
            return Ok(consume(vec![ResolvedTy::I64; 3], ResolvedTy::I64));
        }
        let id = match self {
            Self::MailboxLimits
            | Self::SupervisorStart { .. }
            | Self::SupervisorReplay { .. }
            | Self::RetryStart { .. }
            | Self::Identity { .. }
            | Self::LocalObservation { .. }
            | Self::CallStart(_)
            | Self::CallTake(_)
            | Self::Stop(_)
            | Self::Terminate(_)
            | Self::AwaitStopped(..)
            | Self::AwaitRestarted(_) => {
                unreachable!("special boundary returned above")
            }
            Self::Spawn(id)
            | Self::SelfHandle(id)
            | Self::StreamStart { actor: id, .. }
            | Self::Submit { actor: id, .. }
            | Self::TimerSchedule { actor: id, .. } => *id,
            Self::SupervisorSpawn { .. }
            | Self::SupervisorChild { .. }
            | Self::SupervisorChildren { .. } => {
                return self.supervisor_signature(actors, supervisors)
            }
        };
        let actor = actors
            .get(id.0 as usize)
            .filter(|actor| actor.id == id)
            .ok_or("unknown actor identity")?;
        let (mut types, return_ty) = match self {
            Self::MailboxLimits
            | Self::SupervisorStart { .. }
            | Self::SupervisorReplay { .. }
            | Self::RetryStart { .. }
            | Self::Identity { .. }
            | Self::LocalObservation { .. }
            | Self::CallStart(_)
            | Self::CallTake(_)
            | Self::Stop(_)
            | Self::Terminate(_)
            | Self::AwaitStopped(..)
            | Self::AwaitRestarted(_) => {
                unreachable!("special boundary returned above")
            }
            Self::StreamStart {
                message, target, ..
            } => {
                let handler = actor
                    .handlers
                    .iter()
                    .find(|handler| handler.message_id == *message && handler.stream.is_some())
                    .ok_or("stream start has no exact producer member")?;
                if !actor.admits_target(target) {
                    return Err("stream request addresses neither the handle nor the role".into());
                }
                (
                    vec![target.clone(), ResolvedTy::Tuple(handler.params.clone())],
                    ResolvedTy::Unit,
                )
            }
            Self::SupervisorSpawn { .. }
            | Self::SupervisorChild { .. }
            | Self::SupervisorChildren { .. } => unreachable!("supervisor boundaries return above"),
            Self::SelfHandle(_) => (Vec::new(), actor.handle_ty.clone()),
            // Deferred fields (D447) receive their value inside init.
            Self::Spawn(_) => (
                actor
                    .fields
                    .iter()
                    .filter(|field| !field.deferred)
                    .map(|field| field.ty.clone())
                    .collect::<Vec<_>>(),
                actor.handle_ty.clone(),
            ),
            Self::TimerSchedule { message, .. } => {
                let handler = actor
                    .handlers
                    .iter()
                    .find(|handler| handler.message_id == *message && handler.owes_no_reply())
                    .ok_or("timer requires an exact one-way handler protocol")?;
                (
                    vec![
                        actor.handle_ty.clone(),
                        ResolvedTy::Duration,
                        ResolvedTy::Duration,
                        ResolvedTy::Bool,
                        ResolvedTy::Tuple(handler.params.clone()),
                    ],
                    ResolvedTy::named_opaque(
                        hew_types::NominalHead::new(
                            hew_types::KnownDecl::Timer.nominal(),
                            hew_types::KnownDecl::Timer.path(),
                        ),
                        Vec::new(),
                    ),
                )
            }
            Self::Submit {
                policy,
                message_ty,
                result_ty,
                ..
            } => {
                let source_ty = message_ty.to_ty();
                let (target, _, selected) = hew_types::actor_delivery::message_parts(&source_ty)
                    .ok_or("submission requires an exact message description")?;
                let target = ResolvedTy::from_ty(target).map_err(|error| error.to_string())?;
                if !actor.admits_target(&target)
                    || selected != *policy
                    || result_ty.to_ty()
                        != hew_types::actor_delivery::result_type(source_ty.clone())
                {
                    return Err(
                        "submission changes the checked target, policy or result contract".into(),
                    );
                }
                (vec![message_ty.clone()], result_ty.clone())
            }
        };
        if matches!(self, Self::Spawn(_)) {
            if let Some(init) = actor.init {
                let (_, init) = callable(init).ok_or("actor init lacks its callable")?;
                types.extend(init.params.iter().skip(1).map(|param| param.ty.clone()));
            }
            if actor.mailbox_dynamic {
                types.extend([ResolvedTy::I64, ResolvedTy::I64]);
            }
        }
        let mut signature = consume(types, return_ty);
        if matches!(
            self,
            Self::StreamStart { metadata: true, .. } | Self::TimerSchedule { metadata: true, .. }
        ) {
            signature.params.push(metadata_parameter());
        }
        Ok(signature)
    }
}

fn metadata_parameter() -> crate::SemAbiParam {
    crate::SemAbiParam {
        ty: ResolvedTy::Bytes,
        passing: crate::SemParamPassing::Borrow,
        caller_visible_projection: false,
    }
}

/// The `Ok` and `Err` arms of a checked `Result`.
fn result_parts(ty: &ResolvedTy) -> Option<[&ResolvedTy; 2]> {
    let ResolvedTy::Named {
        head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::Result),
        args,
        ..
    } = ty
    else {
        return None;
    };
    let [ok, err] = args.as_slice() else {
        return None;
    };
    Some([ok, err])
}
