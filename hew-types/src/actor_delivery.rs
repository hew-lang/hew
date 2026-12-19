//! Checked sender policies and source-defined message value contracts.

use crate::{KnownDecl, Ty, TypeHead};

/// The `std/builtins.hew` declarations the delivery protocol is built from.
pub const DECLARATIONS: &[KnownDecl] = &[
    KnownDecl::ActorError,
    KnownDecl::StartError,
    KnownDecl::Never,
    KnownDecl::ActorMailbox,
    KnownDecl::ActorTimerMailbox,
    KnownDecl::Timer,
    KnownDecl::ActorPolicy,
    KnownDecl::Message,
    KnownDecl::SendFailure,
    KnownDecl::Delivery,
    KnownDecl::OnFull,
    KnownDecl::RejectSend,
    KnownDecl::DeclaredSend,
    KnownDecl::ActorRequest,
    KnownDecl::ActorRequestOwner,
    KnownDecl::ActorRequestAdmission,
    KnownDecl::ActorId,
    KnownDecl::Caller,
    KnownDecl::TraceId,
    KnownDecl::SpanId,
    KnownDecl::TraceContext,
    KnownDecl::MetaKey,
    KnownDecl::Call,
    KnownDecl::Outcome,
];

/// Declared admission leaves the destination in control. Reject tightens only a wait.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum SendPolicy {
    Reject,
    Declared,
}

impl SendPolicy {
    /// The witness declaration that carries this policy in a view's type.
    #[must_use]
    pub const fn witness(self) -> KnownDecl {
        match self {
            Self::Reject => KnownDecl::RejectSend,
            Self::Declared => KnownDecl::DeclaredSend,
        }
    }

    #[must_use]
    pub fn from_witness(ty: &Ty) -> Option<Self> {
        let Ty::Named { head, args } = ty else {
            return None;
        };
        if !args.is_empty() {
            return None;
        }
        [Self::Reject, Self::Declared]
            .into_iter()
            .find(|policy| policy.witness().head() == *head)
    }
}

/// How the caller obtains admission, decided at the submission site.
/// A returned message carries its policy, never its previous caller's mode.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Admission {
    /// Interceptor send. Refuse before publication if admission would park.
    Immediate,
    /// A local handler with a non-blocking mailbox policy.
    Local,
    /// Wait for capacity or for a possible remote acknowledgement.
    Acknowledged,
}

impl Admission {
    #[must_use]
    pub const fn may_suspend(self) -> bool {
        matches!(self, Self::Acknowledged)
    }
}

/// Selected operations carried independently of source and linker spellings.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ActorDeliveryCall {
    Intercept(InterceptorOperation),
    /// Change one bound of the current actor's mailbox.
    MailboxSetBound {
        waiters: bool,
    },
    /// Close admission and drain accepted turns without waiting.
    Stop,
    /// Close admission, discard queued turns and cancel at the next suspension.
    Terminate,
    /// Wait for release and transfer an unrecovered fault to the caller.
    AwaitStopped,
    /// Wait for the current supervised role to become live again.
    AwaitRestarted,
    Policy {
        policy: SendPolicy,
    },
    TimerView {
        policy: SendPolicy,
        /// Written option positions retain source evaluation order through HIR.
        after: usize,
        overdue: Option<usize>,
    },
    TimerSchedule {
        method: crate::DefId,
        policy: SendPolicy,
        evaluation_order: Vec<usize>,
    },
    Readdress {
        policy: SendPolicy,
        admission: Admission,
        target_is_view: bool,
    },
    Submit {
        policy: SendPolicy,
        admission: Admission,
    },
    Resume {
        policy: SendPolicy,
        source_method: crate::DefId,
        /// The checked destination handler, or a lambda actor's `call` protocol row.
        method: crate::DefId,
        redirect: bool,
    },
}

impl ActorDeliveryCall {
    /// Select source lifecycle builtins once, in the checker.
    #[must_use]
    pub fn lifecycle_builtin(name: &str) -> Option<Self> {
        Some(match name {
            "stop" => Self::Stop,
            "terminate" => Self::Terminate,
            "stopped" => Self::AwaitStopped,
            "restarted" => Self::AwaitRestarted,
            _ => return None,
        })
    }

    #[must_use]
    pub const fn lifecycle_suspends(&self) -> bool {
        matches!(self, Self::AwaitStopped | Self::AwaitRestarted)
    }
}

/// Wire identity of a metadata constant. The declaration and schema are
/// separate so peers can detect conflicting declarations.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct MetaKey {
    pub identity: u64,
    pub schema: u64,
}

/// Operations on the compiler-owned, linear interceptor protocol.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InterceptorOperation {
    Caller,
    HandlerName,
    Trace,
    Meta(MetaKey),
    Proceed,
    Refuse,
    Failed,
    Refused,
}

impl InterceptorOperation {
    #[must_use]
    pub const fn consumes(self) -> bool {
        matches!(self, Self::Proceed | Self::Refuse)
    }
}

/// The method declaration identifies a sealed protocol; its arguments retain
/// the concrete request tuple, success and declared failure after binding.
#[must_use]
pub fn request_type(method: crate::NominalHead, params: Ty, success: Ty, failure: Ty) -> Ty {
    nominal(
        KnownDecl::ActorRequest,
        vec![Ty::Named {
            head: TypeHead::Nominal(method),
            args: vec![params, success, failure],
        }],
    )
}

#[must_use]
pub fn request_parts(ty: &Ty) -> Option<(crate::NominalHead, &Ty, &Ty, &Ty)> {
    let Ty::Named { head, args } = ty else {
        return None;
    };
    let [Ty::Named {
        head: TypeHead::Nominal(method),
        args: protocol,
    }] = args.as_slice()
    else {
        return None;
    };
    let [params, success, failure] = protocol.as_slice() else {
        return None;
    };
    (*head == KnownDecl::ActorRequest.head()).then_some((*method, params, success, failure))
}

#[must_use]
pub fn nominal(known: KnownDecl, args: Vec<Ty>) -> Ty {
    Ty::Named {
        head: known.head(),
        args,
    }
}

#[must_use]
pub fn message_type(target: Ty, payload: Ty, policy: SendPolicy) -> Ty {
    nominal(
        KnownDecl::Message,
        vec![target, payload, nominal(policy.witness(), Vec::new())],
    )
}

#[must_use]
pub fn sender_type(target: Ty, policy: SendPolicy) -> Ty {
    nominal(
        KnownDecl::ActorMailbox,
        vec![target, nominal(policy.witness(), Vec::new())],
    )
}

#[must_use]
pub fn timer_view_type(target: Ty, policy: SendPolicy) -> Ty {
    nominal(
        KnownDecl::ActorTimerMailbox,
        vec![target, nominal(policy.witness(), Vec::new())],
    )
}

#[must_use]
pub fn timer_view_parts(ty: &Ty) -> Option<(&Ty, SendPolicy)> {
    view_parts(ty, KnownDecl::ActorTimerMailbox)
}

/// The completion view `policy(target, on_full: ..)` builds: calls through it
/// complete like a bare-handle call, under the admission policy it carries.
#[must_use]
pub fn policy_view_type(target: Ty, policy: SendPolicy) -> Ty {
    nominal(
        KnownDecl::ActorPolicy,
        vec![target, nominal(policy.witness(), Vec::new())],
    )
}

#[must_use]
pub fn policy_view_parts(ty: &Ty) -> Option<(&Ty, SendPolicy)> {
    view_parts(ty, KnownDecl::ActorPolicy)
}

#[must_use]
pub fn message_parts(ty: &Ty) -> Option<(&Ty, &Ty, SendPolicy)> {
    let parts = message_shape(ty)?;
    parts.0.addresses_local_actor().then_some(parts)
}

/// A redirect offered by completion has no destination yet. Its handler
/// protocol is still private even while the target is an inference variable.
pub(crate) fn is_completion_request(ty: &Ty) -> bool {
    message_shape(ty).is_some_and(|(_, payload, _)| request_parts(payload).is_some())
}

fn message_shape(ty: &Ty) -> Option<(&Ty, &Ty, SendPolicy)> {
    let Ty::Named { head, args } = ty else {
        return None;
    };
    let [target, payload, witness] = args.as_slice() else {
        return None;
    };
    if *head != KnownDecl::Message.head() {
        return None;
    }
    Some((target, payload, SendPolicy::from_witness(witness)?))
}

#[must_use]
pub fn sender_parts(ty: &Ty) -> Option<(&Ty, SendPolicy)> {
    view_parts(ty, KnownDecl::ActorMailbox)
}

fn view_parts(ty: &Ty, view: KnownDecl) -> Option<(&Ty, SendPolicy)> {
    let Ty::Named { head, args } = ty else {
        return None;
    };
    let [target, witness] = args.as_slice() else {
        return None;
    };
    if *head != view.head() || !target.addresses_local_actor() {
        return None;
    }
    Some((target, SendPolicy::from_witness(witness)?))
}

#[must_use]
pub fn result_type(message: Ty) -> Ty {
    Ty::result(
        nominal(KnownDecl::Delivery, Vec::new()),
        Ty::actor_error_with_request(Ty::never_type(), message),
    )
}

/// The completion of a returned request: its success value, or the declared
/// failure carrying the request so it can be recovered again.
#[must_use]
pub fn request_result(success: &Ty, failure: &Ty, request: Ty) -> Ty {
    Ty::result(
        success.clone(),
        Ty::actor_error_with_request(failure.clone(), request),
    )
}

/// The message a returned message becomes when `.to(destination)` readdresses
/// it. The destination is an actor of the message's own target type, or a
/// mailbox view of one whose policy replaces the original.
#[derive(Debug, Clone, PartialEq)]
pub struct Readdressed<'a> {
    /// The actor type the destination must agree with the message's target.
    pub actor: &'a Ty,
    pub policy: SendPolicy,
    /// Whether the destination is a mailbox view rather than a bare handle.
    pub through_view: bool,
    /// What the readdressed submission returns.
    pub result: Ty,
}

#[must_use]
pub fn readdressed_message<'a>(
    target: &Ty,
    payload: &Ty,
    policy: SendPolicy,
    destination: &'a Ty,
) -> Readdressed<'a> {
    let view = sender_parts(destination);
    let (actor, policy) = view.unwrap_or((destination, policy));
    Readdressed {
        actor,
        policy,
        through_view: view.is_some(),
        result: result_type(message_type(target.clone(), payload.clone(), policy)),
    }
}

/// What `.to(destination)` returns for a request resumed on `destination`'s
/// handler, registered as `protocol`.
#[must_use]
pub fn redirected_request(
    destination: Ty,
    protocol: crate::NominalHead,
    params: &Ty,
    success: &Ty,
    failure: &Ty,
    policy: SendPolicy,
) -> Ty {
    request_result(
        success,
        failure,
        message_type(
            destination,
            request_type(protocol, params.clone(), success.clone(), failure.clone()),
            policy,
        ),
    )
}

/// The message inside a value `.retry()` and `.to(actor)` apply to: a returned
/// message, or the request a `SendFailure` carries.
#[must_use]
pub fn recoverable_message(ty: &Ty) -> Option<&Ty> {
    let message = match ty {
        Ty::Named { head, args } if args.len() == 1 && *head == KnownDecl::SendFailure.head() => {
            &args[0]
        }
        _ => ty,
    };
    let (_, payload, _) = message_parts(message)?;
    (message == ty || request_parts(payload).is_some()).then_some(message)
}

/// Why source may not read a value's fields, if it may not.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SealedFields {
    /// An interceptor's call or outcome token.
    InterceptorToken,
    /// An actor identity, constructed only by the builtins module.
    ActorIdentity,
    /// A trace or span identifier with no source-visible representation.
    TraceIdentity,
    /// A key whose constant declaration determines its identity.
    MetadataKey,
    /// A message, request or actor view.
    Delivery,
}

#[must_use]
pub fn sealed_fields(ty: &Ty) -> Option<SealedFields> {
    let Ty::Named { head, .. } = ty else {
        return None;
    };
    let is = |known: KnownDecl| known.head() == *head;
    if is(KnownDecl::Call) || is(KnownDecl::Outcome) {
        Some(SealedFields::InterceptorToken)
    } else if is(KnownDecl::ActorId) {
        Some(SealedFields::ActorIdentity)
    } else if is(KnownDecl::TraceId) || is(KnownDecl::SpanId) {
        Some(SealedFields::TraceIdentity)
    } else if is(KnownDecl::MetaKey) {
        Some(SealedFields::MetadataKey)
    } else if [
        KnownDecl::Message,
        KnownDecl::ActorMailbox,
        KnownDecl::ActorTimerMailbox,
        KnownDecl::ActorPolicy,
        KnownDecl::ActorRequest,
    ]
    .into_iter()
    .any(is)
    {
        Some(SealedFields::Delivery)
    } else {
        None
    }
}

/// A recovery method a returned message or request offers, published as an
/// ordinary signature.
#[derive(Debug, Clone, PartialEq)]
pub struct RecoveryMethod {
    pub name: &'static str,
    /// The destination parameter, `to(actor)`; `None` for `retry()`.
    pub parameter: Option<(&'static str, Ty)>,
    pub result: Ty,
    pub documentation: &'static str,
}

/// The methods a value of type `ty` offers once the actor refused its message:
/// `.retry()` and `.to(actor)`, on the message itself or on the
/// `SendFailure` that carries a request. A message readdresses to an actor of
/// its target's type, so `to` is described for that destination. A request
/// redirects to any actor with a compatible handler, so its destination is
/// left open, written `_`. The checker gives a written call the result for its
/// own destination through the same functions.
#[must_use]
pub fn recovery_methods(ty: &Ty) -> Vec<RecoveryMethod> {
    let Some(message_ty) = recoverable_message(ty) else {
        return Vec::new();
    };
    let Some((target, payload, policy)) = message_parts(message_ty) else {
        return Vec::new();
    };
    let (retry, to, destination, retry_documentation, to_documentation) =
        if let Some((method, params, success, failure)) = request_parts(payload) {
            let destination = Ty::Var(crate::ty::TypeVar::fresh());
            (
                request_result(success, failure, message_ty.clone()),
                redirected_request(
                    destination.clone(),
                    method,
                    params,
                    success,
                    failure,
                    policy,
                ),
                destination,
                "Consume the unaccepted request and wait for completion on its original actor.",
                "Consume the unaccepted request and wait for completion on any actor whose \
                 handler of the same name takes the same parameters and reply.",
            )
        } else {
            (
                result_type(ty.clone()),
                readdressed_message(target, payload, policy, target).result,
                target.clone(),
                "Resubmit the returned message to its original actor.",
                "Readdress the returned message to another actor of the same type, or a mailbox \
                 view of one whose policy the resubmission then uses.",
            )
        };
    vec![
        RecoveryMethod {
            name: "retry",
            parameter: None,
            result: retry,
            documentation: retry_documentation,
        },
        RecoveryMethod {
            name: "to",
            parameter: Some(("actor", destination)),
            result: to,
            documentation: to_documentation,
        },
    ]
}
