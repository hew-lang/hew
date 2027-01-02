//! Checked resource release identity; live ownership stays in the ordinary SSA/place analysis.

use hew_types::ffi_contracts::{
    extern_owned_resource_result, extern_ownership_contract, ExternParamOwnership,
};
use hew_types::{CloneKind, ResolvedTy, RuntimeCallFamily, TypeFacts, ValueClass};
use std::collections::{BTreeMap, BTreeSet};

/// One exact release authority transported from the checked source boundary.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ResourceRelease {
    /// Affine reference to scope-owned task execution and its eventual result.
    Task,
    /// An ephemeral actor invocation owns its request and eventual reply.
    ActorCall,
    /// An unaccepted sealed request owns its message payload independently.
    ActorRequest,
    /// Generator storage released only after checked cooperative close.
    Generator,
    /// HIR has validated the consuming close body's forwarding to this release.
    Nominal {
        lifecycle: Box<hew_hir::OpaqueResourceLifecycle>,
        release: ResourceExtern,
        producers: Vec<ResourceExtern>,
    },
    /// `Stream<T>`: closing the read half discards unread elements and wakes
    /// a parked producer.
    Stream,
    /// `Sink<T>`: closing the last write half is the consumer's end of stream.
    Sink,
    /// A `#[resource]` record whose release is the user's consuming `close`.
    ///
    /// The lifecycle is the checker/HIR fact; `close` is the semantic callable
    /// that realizes it, resolved once when the module is published so no
    /// later stage joins a release to a body by symbol name.
    RecordClose {
        lifecycle: Box<hew_hir::ResourceRecordLifecycle>,
        close: crate::CallableId,
    },
    /// An authored `#[resource] #[opaque]` handle released by its own `close`.
    ///
    /// This form declares no separate release ABI, so HIR records the close
    /// method as both close and release. The semantic callable is resolved
    /// once when the module is published, the same way a record's is; the
    /// handle itself keeps the ordinary opaque pointer carrier.
    OpaqueClose {
        lifecycle: Box<hew_hir::OpaqueResourceLifecycle>,
        close: crate::CallableId,
    },
}

/// One exact `extern` declaration: the C endpoint plus the ownership the
/// source declaration pins on each parameter and on the result.
///
/// This is the single argument-mode authority for an extern call. Downstream
/// stages read it; none of them re-derive a mode from the symbol spelling.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExternSignature {
    pub failure_domain: hew_types::CallableFailureDomain,
    pub declaration: hew_types::DefId,
    pub symbol: String,
    pub params: Vec<hew_types::CallableParameter<ResolvedTy>>,
    pub result: ResolvedTy,
    /// Runtime authority declared by the trusted source extern.
    pub runtime_capability: Option<hew_types::ExternRuntimeCapability>,
    /// A call parks its task while the C function runs on the blocking pool.
    pub offload: Option<hew_types::extern_table::OffloadKind>,
    /// `Some(n)` for a C variadic callee: `params[..n]` are the declared
    /// parameters. A call's signature appends one borrowed parameter per
    /// argument it passes through `...`, typed as that (already promoted)
    /// argument, so every argument still has a parameter.
    pub c_variadic: Option<usize>,
}

/// Offload submission has its own outcome independent of the C return ABI.
#[must_use]
pub fn offload_result(inner: &ResolvedTy) -> ResolvedTy {
    ResolvedTy::named_builtin(
        hew_types::BuiltinType::Result,
        vec![
            inner.clone(),
            ResolvedTy::Named {
                head: hew_types::KnownDecl::OffloadError.head(),
                is_opaque: false,
                args: vec![],
            },
        ],
    )
}

impl ExternSignature {
    /// Infallible filesystem observations have no timeout outcome (§4.5.1).
    /// A user extern of the same name still has the ordinary deadline contract.
    #[must_use]
    pub fn observes_deadline(&self, defs: &hew_types::DefTable) -> bool {
        !(defs
            .module(self.declaration)
            .is_some_and(|m| defs.is_standard_library(m) && defs.module_path(m) == "std.fs")
            && matches!(
                defs.name(self.declaration).as_str(),
                "hew_file_exists" | "hew_fs_is_dir"
            ))
    }

    /// The boundary decision for argument `index`, whose value kind is `own`.
    ///
    /// A type that owns nothing is copied into the call. Otherwise the
    /// declaration decides: `consume` transfers the owner to the callee, and
    /// its absence is a borrow the caller keeps and releases. Consumption is
    /// declared, never inferred from the symbol or from what the host does
    /// with the handle, so lowering and both verifiers read this one rule.
    #[must_use]
    pub fn param_decision(&self, index: usize, own: crate::OwnKind) -> crate::BoundaryDecision {
        if own == crate::OwnKind::None {
            crate::BoundaryDecision::Copy
        } else if self.params[index].ownership == hew_types::ParameterOwnership::Consume {
            crate::BoundaryDecision::Move
        } else {
            crate::BoundaryDecision::Borrow
        }
    }
}

/// An exact HIR extern declaration retained as part of the release proof.
pub type ResourceExtern = ExternSignature;

/// Scalar ABI carrier selected by the checked release protocol.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ResourceCarrier {
    Pointer,
    I32,
    /// A field-bearing record released by calling its own `close`.
    Record,
}

impl ResourceRelease {
    /// Exact authored body responsible for completing this release.
    #[must_use]
    pub fn close_callable(&self) -> Option<crate::CallableId> {
        match self {
            Self::RecordClose { close, .. } | Self::OpaqueClose { close, .. } => Some(*close),
            _ => None,
        }
    }

    /// Return the scalar carrier of the admitted release protocol.
    ///
    /// # Errors
    /// Refuses a nominal release without one exact owner parameter.
    pub fn carrier(&self) -> Result<ResourceCarrier, String> {
        match self {
            Self::RecordClose { .. } => Ok(ResourceCarrier::Record),
            Self::Nominal { release, .. } => {
                let [owner] = release.params.as_slice() else {
                    return Err("nominal release must take one exact owner".into());
                };
                // Opaque extern values use the pointer ABI. Native I/O's
                // existing table-token contract is the exact i32 exception.
                Ok(
                    if matches!(
                        hew_types::runtime_call::IoHandleKind::of_ty(&owner.ty),
                        Some(
                            hew_types::runtime_call::IoHandleKind::Connection
                                | hew_types::runtime_call::IoHandleKind::Listener
                        )
                    ) {
                        ResourceCarrier::I32
                    } else {
                        ResourceCarrier::Pointer
                    },
                )
            }
            _ => Ok(ResourceCarrier::Pointer),
        }
    }

    /// Return the release ABI result, discarded by ordinary destruction.
    #[must_use]
    pub fn release_result(&self) -> ResolvedTy {
        match self {
            Self::Nominal { release, .. } => release.result.clone(),
            _ => ResolvedTy::Unit,
        }
    }

    /// The exact C endpoint selected by the checked release authority.
    ///
    /// # Errors
    /// Record close executes a semantic callable rather than a C endpoint.
    pub fn release_symbol(&self) -> Result<&str, String> {
        let family =
            match self {
                Self::Nominal { release, .. } => return Ok(&release.symbol),
                Self::Task => RuntimeCallFamily::TaskFree,
                Self::ActorCall => RuntimeCallFamily::ActorCallFree,
                Self::ActorRequest => RuntimeCallFamily::ActorRequestRelease,
                Self::Generator => RuntimeCallFamily::GeneratorFree,
                Self::Stream => RuntimeCallFamily::StreamClose,
                Self::Sink => RuntimeCallFamily::SinkClose,
                Self::RecordClose { .. } | Self::OpaqueClose { .. } => return Err(
                    "a resource with an authored close is released by its own close body, not an \
                     extern call"
                        .into(),
                ),
            };
        Ok(family.c_symbol())
    }
}

/// Select the explicit release recipe required by a compiler-owned resource.
/// Other managed values derive their effects from their shape or type.
pub(crate) fn builtin_resource_release(ty: &ResolvedTy) -> Option<ResourceRelease> {
    use hew_types::{BuiltinType, TypeHead};

    if *ty == hew_types::runtime_call::actor_request_owner_ty() {
        return Some(ResourceRelease::ActorRequest);
    }
    let builtin = match ty {
        ResolvedTy::Task(_) => BuiltinType::Task,
        ResolvedTy::Generator { .. } => BuiltinType::Generator,
        ResolvedTy::Named {
            head: TypeHead::Builtin(builtin),
            ..
        } => *builtin,
        _ => return None,
    };
    match builtin {
        BuiltinType::Task => Some(ResourceRelease::Task),
        BuiltinType::ActorCall => Some(ResourceRelease::ActorCall),
        BuiltinType::Generator => Some(ResourceRelease::Generator),
        BuiltinType::Stream => Some(ResourceRelease::Stream),
        BuiltinType::Sink => Some(ResourceRelease::Sink),
        _ => None,
    }
}

/// Preserve a HIR-admitted nominal lifecycle or the selected builtin descriptor.
pub(crate) fn resource_release_from_hir(
    module: &hew_hir::HirModule,
    ty: &ResolvedTy,
) -> Option<ResourceRelease> {
    if let Some(release) = builtin_resource_release(ty) {
        return Some(release);
    }
    if record_resource_lifecycle(module, ty).is_some()
        || authored_opaque_lifecycle(module, ty).is_some()
    {
        // Authored `close` runs a semantic callable whose release authority
        // is published once the callable table is resolved.
        return None;
    }
    let lifecycle = module
        .type_classes
        .lifecycle_registry()
        .opaque_resource_for_ty(ty)?
        .clone();
    let find = |declaration: &hew_types::DefId| {
        module.items.iter().find_map(|item| {
            let hew_hir::HirItem::ExternFn(function) = item else {
                return None;
            };
            (&function.declaration == declaration).then(|| ResourceExtern {
                failure_domain: function.failure_domain,
                declaration: function.declaration,
                symbol: function.name.clone(),
                params: function.params.clone(),
                result: function.return_ty.clone(),
                runtime_capability: function.runtime_capability,
                offload: function.offload.clone(),
                c_variadic: function.is_variadic.then_some(function.params.len()),
            })
        })
    };
    let release = find(&lifecycle.release_declaration)?;
    let producers = lifecycle
        .producer_declarations
        .iter()
        .map(find)
        .collect::<Option<Vec<_>>>()?;
    Some(ResourceRelease::Nominal {
        lifecycle: Box::new(lifecycle),
        release,
        producers,
    })
}

/// The checked `#[resource]` record lifecycle for one exact nominal type.
///
/// Keyed by the nominal declaration carried by the concrete instance.
pub(crate) fn record_resource_lifecycle<'a>(
    module: &'a hew_hir::HirModule,
    ty: &ResolvedTy,
) -> Option<&'a hew_hir::ResourceRecordLifecycle> {
    let ResolvedTy::Named {
        head,
        is_opaque: false,
        ..
    } = ty
    else {
        return None;
    };
    module
        .type_classes
        .lifecycle_registry()
        .resource_record(&head.declaration(&module.defs)?.declaration())
}

/// The authored `#[resource] #[opaque]` lifecycle for one exact nominal type.
///
/// An authored handle declares no separate release ABI, so HIR records its
/// `close` method as both close and release. That equality is the exact
/// discriminator: a checker-discovered lifecycle always names a distinct
/// `extern` release and at least one producer.
pub(crate) fn authored_opaque_lifecycle<'a>(
    module: &'a hew_hir::HirModule,
    ty: &ResolvedTy,
) -> Option<&'a hew_hir::OpaqueResourceLifecycle> {
    module
        .type_classes
        .lifecycle_registry()
        .opaque_resource_for_ty(ty)
        .filter(|lifecycle| lifecycle.release_declaration == lifecycle.close_declaration)
}

/// Semantic effects of releasing an initialized value.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct ReleaseProperties {
    /// The release must run in order with respect to the enclosing cleanup.
    pub runs_user_code: bool,
    /// The release can leave a fault for the enclosing cleanup to dispatch.
    pub may_fault: bool,
}

impl ReleaseProperties {
    /// Erased releases use the descriptor stored with the value.
    pub const ERASED: Self = Self {
        runs_user_code: true,
        may_fault: true,
    };

    pub(crate) fn union(self, other: Self) -> Self {
        Self {
            runs_user_code: self.runs_user_code || other.runs_user_code,
            may_fault: self.may_fault || other.may_fault,
        }
    }
}

/// Effects of the two release recipes a type can expose. An authored
/// record close uses the member recipe to discharge its own receiver.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct TypeReleaseEffects {
    pub whole: ReleaseProperties,
    pub members: ReleaseProperties,
    /// Releasing a value runs user code and can reach another value of this
    /// type, so a chain of them has no bound. It is released through
    /// continuations, which take the same native stack at any length.
    pub chains: bool,
}

impl ResourceRelease {
    /// Whether the runtime protocol can fault or suspend during release.
    #[must_use]
    pub fn releases_continuation(&self) -> bool {
        matches!(
            self,
            Self::Generator | Self::ActorCall | Self::ActorRequest | Self::Stream | Self::Sink
        )
    }
}

/// Walk the admitted release graph, cutting cycles by exact type. A nominal's
/// stored fields decide its structural release; phantom type arguments own
/// nothing. Only the built-in owning collection and shared carriers recurse
/// through arguments directly.
pub(crate) fn release_properties(
    ty: &ResolvedTy,
    known: &std::collections::BTreeMap<ResolvedTy, ReleaseProperties>,
    leaf: impl Fn(&ResolvedTy) -> Option<ReleaseProperties>,
    fields: impl Fn(&ResolvedTy, &mut Vec<ResolvedTy>),
) -> ReleaseProperties {
    let mut properties = ReleaseProperties::default();
    let mut pending = vec![ty.clone()];
    let mut seen = std::collections::BTreeSet::new();
    while let Some(ty) = pending.pop() {
        if !seen.insert(ty.clone()) {
            continue;
        }
        if let Some(row) = known.get(&ty).copied().or_else(|| leaf(&ty)) {
            properties = properties.union(row);
            if properties == ReleaseProperties::ERASED {
                break;
            }
        } else {
            extend_release_children(&ty, &mut pending, &fields);
        }
    }
    properties
}

/// A leaf runs its selected resource protocol or an erased descriptor.
pub(crate) fn release_leaf(
    module: &hew_hir::HirModule,
    ty: &ResolvedTy,
) -> Option<ReleaseProperties> {
    if record_resource_lifecycle(module, ty).is_some()
        || authored_opaque_lifecycle(module, ty).is_some()
    {
        return Some(ReleaseProperties::ERASED);
    }
    leaf_properties(ty, resource_release_from_hir(module, ty).as_ref())
}

fn leaf_properties(
    ty: &ResolvedTy,
    release: Option<&ResourceRelease>,
) -> Option<ReleaseProperties> {
    // Authored close bodies are ordinary Hew calls and may propagate faults.
    // Erased values select the concrete release from their stored descriptor.
    if matches!(
        ty,
        ResolvedTy::GenericCallable { .. }
            | ResolvedTy::Function { .. }
            | ResolvedTy::Closure { .. }
            | ResolvedTy::TraitObject { .. }
    ) || matches!(
        release,
        Some(ResourceRelease::RecordClose { .. } | ResourceRelease::OpaqueClose { .. })
    ) {
        return Some(ReleaseProperties::ERASED);
    }
    release.map(|release| ReleaseProperties {
        runs_user_code: true,
        may_fault: release.releases_continuation(),
    })
}

impl crate::SemModule {
    /// Derive release effects from the concrete shapes and release recipes.
    /// The module verifier checks these inputs, including the authored close
    /// callable and body, independently of the published effects.
    #[must_use]
    pub fn derive_release_effects(&self) -> BTreeMap<ResolvedTy, TypeReleaseEffects> {
        let fields: BTreeMap<_, Vec<_>> = self
            .aggregate_shapes
            .iter()
            .map(|shape| {
                (
                    &shape.aggregate_ty,
                    shape.fields.iter().map(|field| &field.ty).collect(),
                )
            })
            .chain(self.variant_shapes.iter().map(|shape| {
                (
                    &shape.enum_ty,
                    shape
                        .variants
                        .iter()
                        .flat_map(|variant| &variant.fields)
                        .map(|field| &field.ty)
                        .collect(),
                )
            }))
            .collect();
        let mut whole = BTreeMap::new();
        let mut compute = |ty: &ResolvedTy| {
            if let Some(&properties) = whole.get(ty) {
                return properties;
            }
            let properties = release_properties(
                ty,
                &whole,
                |ty| leaf_properties(ty, self.resources.get(ty)),
                |ty, pending| {
                    pending.extend(fields.get(ty).into_iter().flatten().map(|&ty| ty.clone()));
                },
            );
            whole.insert(ty.clone(), properties);
            properties
        };
        let cyclic = release_cycles(self.type_facts.keys().map(|key| &key.0), |ty| {
            let mut children = Vec::new();
            extend_release_children(ty, &mut children, |ty, children| {
                children.extend(fields.get(ty).into_iter().flatten().map(|&ty| ty.clone()));
            });
            children
        });
        self.type_facts
            .keys()
            .map(|key| {
                let ty = &key.0;
                let whole = compute(ty);
                let members = if matches!(
                    self.resources.get(ty),
                    Some(ResourceRelease::RecordClose { .. })
                ) {
                    fields
                        .get(ty)
                        .into_iter()
                        .flatten()
                        .map(|ty| compute(ty))
                        .fold(ReleaseProperties::default(), ReleaseProperties::union)
                } else {
                    whole
                };
                let chains = whole.runs_user_code && cyclic.contains(ty);
                (
                    ty.clone(),
                    TypeReleaseEffects {
                        whole,
                        members,
                        chains,
                    },
                )
            })
            .collect()
    }
}

/// The types whose release can reach another value of the same type: the
/// members of every cycle among `roots` and what they own.
fn release_cycles<'a>(
    roots: impl Iterator<Item = &'a ResolvedTy>,
    children: impl Fn(&ResolvedTy) -> Vec<ResolvedTy>,
) -> BTreeSet<ResolvedTy> {
    /// A type on the path of the walk.
    struct Entered {
        ty: ResolvedTy,
        children: Vec<ResolvedTy>,
        /// The earliest entry of `open` a walk from this type reaches.
        reaches: usize,
        at: usize,
    }
    let mut cyclic = BTreeSet::new();
    // Each type's position in `open`, or none once its component is complete.
    let mut seen = BTreeMap::<ResolvedTy, Option<usize>>::new();
    let mut open = Vec::new();
    let mut path = Vec::<Entered>::new();
    for root in roots {
        let mut next = (!seen.contains_key(root)).then(|| root.clone());
        loop {
            if let Some(ty) = next.take() {
                let at = open.len();
                seen.insert(ty.clone(), Some(at));
                open.push(ty.clone());
                path.push(Entered {
                    children: children(&ty),
                    ty,
                    reaches: at,
                    at,
                });
            }
            let Some(entered) = path.last_mut() else {
                break;
            };
            if let Some(child) = entered.children.pop() {
                match seen.get(&child) {
                    None => next = Some(child),
                    Some(Some(at)) => {
                        entered.reaches = entered.reaches.min(*at);
                        if child == entered.ty {
                            cyclic.insert(child);
                        }
                    }
                    Some(None) => {}
                }
                continue;
            }
            let (at, reaches) = (entered.at, entered.reaches);
            path.pop();
            if reaches == at {
                let component = open.split_off(at);
                let several = component.len() > 1;
                for ty in component {
                    if several {
                        cyclic.insert(ty.clone());
                    }
                    seen.insert(ty, None);
                }
            }
            if let Some(parent) = path.last_mut() {
                parent.reaches = parent.reaches.min(reaches);
            }
        }
    }
    cyclic
}

fn extend_release_children(
    ty: &ResolvedTy,
    pending: &mut Vec<ResolvedTy>,
    fields: impl FnOnce(&ResolvedTy, &mut Vec<ResolvedTy>),
) {
    use hew_types::BuiltinType;
    match ty {
        ResolvedTy::Tuple(members) => pending.extend(members.iter().cloned()),
        ResolvedTy::Array(element, length) if *length != 0 => pending.push((**element).clone()),
        ResolvedTy::Named {
            head:
                hew_types::TypeHead::Builtin(
                    BuiltinType::Vec
                    | BuiltinType::HashMap
                    | BuiltinType::HashSet
                    | BuiltinType::Rc,
                ),
            args,
            ..
        } => pending.extend(args.iter().cloned()),
        _ => fields(ty, pending),
    }
}

/// Check the release contract independently before any target layout is selected.
///
/// # Errors
/// Refuses inconsistent declaration, ownership, signature or discharge facts.
pub(crate) fn verify_resource_release(
    defs: &hew_types::DefTable,
    ty: &ResolvedTy,
    release: &ResourceRelease,
    facts: TypeFacts,
) -> Result<(), String> {
    // A `#[linear]` record's abandonment action releases it like a close,
    // and a stream, task or generator holding linear values abandons what it
    // holds.
    let linear_record = facts.class == ValueClass::Linear
        && matches!(
            release,
            ResourceRelease::RecordClose { .. }
                | ResourceRelease::Stream
                | ResourceRelease::Task
                | ResourceRelease::Generator
        );
    if (facts.class != ValueClass::AffineResource && !linear_record)
        || facts.clone != CloneKind::None
    {
        return Err(
            "resource release requires affine or linear ownership without a copy recipe".into(),
        );
    }
    if builtin_resource_release(ty).is_some_and(|expected| *release != expected) {
        return Err("resource release disagrees with the required builtin recipe".into());
    }
    if *release == ResourceRelease::ActorCall {
        return if matches!(ty, ResolvedTy::Named { head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::ActorCall), args, .. }
            if matches!(args.as_slice(), [result] if result.is_builtin(hew_types::BuiltinType::Result)))
        {
            Ok(())
        } else {
            Err("actor completion release requires its exact Result protocol".into())
        };
    }
    if *release == ResourceRelease::ActorRequest {
        return if *ty == hew_types::runtime_call::actor_request_owner_ty() {
            Ok(())
        } else {
            Err("sealed request release requires its exact runtime owner type".into())
        };
    }
    if *release == ResourceRelease::Generator {
        return if ty.is_builtin(hew_types::BuiltinType::Generator) {
            Ok(())
        } else {
            Err("generator release requires an exact Generator type".into())
        };
    }
    if *release == ResourceRelease::Task {
        return if matches!(ty, ResolvedTy::Task(_))
            || matches!(ty, ResolvedTy::Named { head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::Task), args, .. } if args.len() == 1)
        {
            Ok(())
        } else {
            Err("task release requires an exact Task result type".into())
        };
    }
    // Both pipe halves carry exactly one checked element type.
    if let Some((builtin, elements)) = match release {
        ResourceRelease::Stream => Some((hew_types::BuiltinType::Stream, 1..=1)),
        ResourceRelease::Sink => Some((hew_types::BuiltinType::Sink, 1..=1)),
        _ => None,
    } {
        return if matches!(ty, ResolvedTy::Named { head: hew_types::TypeHead::Builtin(kind), args, .. } if *kind == builtin && elements.contains(&args.len()))
        {
            Ok(())
        } else {
            Err("a pipe or channel half release requires its exact handle type".into())
        };
    }
    if let ResourceRelease::OpaqueClose { lifecycle, .. } = release {
        return verify_authored_opaque_release(ty, lifecycle);
    }
    if let ResourceRelease::RecordClose { lifecycle, .. } = release {
        let ResolvedTy::Named {
            head,
            is_opaque: false,
            ..
        } = ty
        else {
            return Err("a record release requires an exact non-opaque nominal type".into());
        };
        return if head
            .declaration(defs)
            .is_some_and(|id| id.declaration() == lifecycle.resource_declaration)
        {
            Ok(())
        } else {
            Err("record release declaration does not match its nominal owner".into())
        };
    }
    match release {
        ResourceRelease::Generator
        | ResourceRelease::ActorCall
        | ResourceRelease::ActorRequest
        | ResourceRelease::Task
        | ResourceRelease::Stream
        | ResourceRelease::Sink
        | ResourceRelease::RecordClose { .. }
        | ResourceRelease::OpaqueClose { .. } => {
            unreachable!("handled exact builtin and authored-close releases above")
        }
        ResourceRelease::Nominal {
            lifecycle,
            release,
            producers,
        } => verify_nominal_release(defs, ty, lifecycle, release, producers),
    }
}

fn verify_authored_opaque_release(
    ty: &ResolvedTy,
    lifecycle: &hew_hir::OpaqueResourceLifecycle,
) -> Result<(), String> {
    let ResolvedTy::Named {
        head,
        args,
        is_opaque: true,
    } = ty
    else {
        return Err("an authored opaque release requires an exact opaque nominal type".into());
    };
    if (args.is_empty() || hew_types::runtime_call::ServiceHandleKind::of_ty(ty).is_some())
        && head
            .nominal()
            .is_some_and(|owner| owner.declaration() == lifecycle.resource_declaration)
        && lifecycle.release_declaration == lifecycle.close_declaration
        && lifecycle.producer_declarations.is_empty()
    {
        Ok(())
    } else {
        Err("authored opaque release declaration does not match its nominal owner".into())
    }
}

fn verify_nominal_release(
    defs: &hew_types::DefTable,
    ty: &ResolvedTy,
    lifecycle: &hew_hir::OpaqueResourceLifecycle,
    release: &ResourceExtern,
    producers: &[ResourceExtern],
) -> Result<(), String> {
    if release.declaration != lifecycle.release_declaration
        || release.symbol != lifecycle.release_symbol
        || release.params
            != [hew_types::CallableParameter {
                ty: ty.clone(),
                ownership: hew_types::ParameterOwnership::Consume,
            }]
        || !(release.result.is_integer()
            || matches!(
                release.result,
                ResolvedTy::Unit
                    | ResolvedTy::Bool
                    | ResolvedTy::F32
                    | ResolvedTy::F64
                    | ResolvedTy::Char
                    | ResolvedTy::Duration
                    | ResolvedTy::Instant
            ))
    {
        return Err("release declaration or signature disagrees with checked lifecycle".into());
    }
    let declarations = producers
        .iter()
        .map(|producer| producer.declaration)
        .collect::<std::collections::BTreeSet<_>>();
    let symbols = producers
        .iter()
        .map(|producer| producer.symbol.clone())
        .collect::<std::collections::BTreeSet<_>>();
    if declarations != lifecycle.producer_declarations
        || symbols != lifecycle.producer_symbols
        || producers.iter().any(|producer| {
            producer.result != *ty
                || !extern_ownership_contract(&producer.symbol)
                    .contract()
                    .is_some_and(|contract| {
                        contract.params.len() == producer.params.len()
                            && producer.params.iter().zip(contract.params).all(
                                |(parameter, ownership)| {
                                    parameter.ownership
                                        == hew_types::ParameterOwnership::from_consume(
                                            *ownership == ExternParamOwnership::Consume,
                                        )
                                },
                            )
                    })
        })
    {
        return Err("producer declarations or signatures disagree with checked lifecycle".into());
    }
    let ResolvedTy::Named {
        head: head @ (hew_types::TypeHead::Nominal(_) | hew_types::TypeHead::Param(_)),
        args,
        is_opaque: true,
        ..
    } = ty
    else {
        return Err("nominal release requires an exact opaque source type".into());
    };
    let name = head.registry_key();
    if !args.is_empty() || defs.path(lifecycle.resource_declaration) != name {
        return Err("resource release declaration does not match its nominal owner".into());
    }
    if lifecycle.producer_declarations.is_empty() || lifecycle.producer_symbols.is_empty() {
        return Err("nominal resource release has no checked producer authority".into());
    }
    let release_row = extern_ownership_contract(&release.symbol)
        .contract()
        .ok_or("nominal resource release has no generated ownership row")?;
    if release_row.params != [ExternParamOwnership::Consume]
        || release_row.resource_param_types != [name]
        || release_row.result != hew_types::ffi_contracts::ExternResultOwnership::None
    {
        return Err("nominal release row does not consume its exact declared resource".into());
    }
    for symbol in &lifecycle.producer_symbols {
        let producer = extern_owned_resource_result(symbol)
            .ok_or("nominal producer lacks an audited independent resource result")?;
        if producer.resource_type != name
            || producer.release_symbol != lifecycle.release_symbol
            || producer.discharge_depth != lifecycle.discharge_depth
        {
            return Err("nominal producer and release disagree on exact type or discharge".into());
        }
    }
    Ok(())
}

/// Resource and aggregate release descriptors available at an IR boundary.
pub trait ReleaseGraph {
    /// The release selected for a resource of this type.
    fn resource_release(&self, ty: &ResolvedTy) -> Option<&ResourceRelease>;
    /// Enqueue every field an aggregate or variant may own.
    fn extend_release_fields(&self, ty: &ResolvedTy, pending: &mut Vec<ResolvedTy>);
}

impl ReleaseGraph for crate::SemModule {
    fn resource_release(&self, ty: &ResolvedTy) -> Option<&ResourceRelease> {
        self.resources.get(ty)
    }

    fn extend_release_fields(&self, ty: &ResolvedTy, pending: &mut Vec<ResolvedTy>) {
        if let Some(shape) = self.aggregate_shape_for_type(ty) {
            pending.extend(shape.fields.iter().map(|field| field.ty.clone()));
        }
        if let Some(shape) = self.variant_shape_for_type(ty) {
            pending.extend(
                shape
                    .variants
                    .iter()
                    .flat_map(|variant| variant.fields.iter().map(|field| field.ty.clone())),
            );
        }
    }
}

/// Release reaches the selected consuming close, or the concrete fields of a
/// structural value. Erased callables and dynamic objects retain their runtime
/// release descriptor, so their callers must allow a continuation.
#[must_use]
pub fn semantic_release_dependencies(
    module: &impl ReleaseGraph,
    ty: &ResolvedTy,
    disposition: crate::ReleaseDisposition,
) -> (bool, BTreeSet<crate::CallableId>) {
    walk_release(module, ty, disposition, |_| {})
}

/// Whether releasing this value takes a continuation by itself, and the closes
/// it calls. Beyond what [`semantic_release_dependencies`] says may wait, this
/// covers chains of unbounded length, which never wait by themselves.
#[must_use]
pub fn release_continuation(
    module: &crate::SemModule,
    ty: &ResolvedTy,
    disposition: crate::ReleaseDisposition,
) -> (bool, BTreeSet<crate::CallableId>) {
    let mut chains = false;
    let (intrinsic, callees) = walk_release(module, ty, disposition, |ty| {
        chains |= module
            .release_effects
            .get(ty)
            .is_some_and(|effects| effects.chains);
    });
    (intrinsic || chains, callees)
}

/// `visit` sees every type the release takes apart itself. A resource is left
/// to its close.
fn walk_release(
    module: &impl ReleaseGraph,
    ty: &ResolvedTy,
    disposition: crate::ReleaseDisposition,
    mut visit: impl FnMut(&ResolvedTy),
) -> (bool, BTreeSet<crate::CallableId>) {
    let mut pending = Vec::new();
    match disposition {
        crate::ReleaseDisposition::Whole => pending.push(ty.clone()),
        crate::ReleaseDisposition::Members => module.extend_release_fields(ty, &mut pending),
        crate::ReleaseDisposition::MustConsume => {}
    }
    let mut seen = BTreeSet::new();
    let mut callees = BTreeSet::new();
    let mut intrinsic = false;
    while let Some(ty) = pending.pop() {
        if !seen.insert(ty.clone()) {
            continue;
        }
        if let Some(release) = module.resource_release(&ty) {
            match release {
                ResourceRelease::RecordClose { close, .. }
                | ResourceRelease::OpaqueClose { close, .. } => {
                    callees.insert(*close);
                }
                release if release.releases_continuation() => intrinsic = true,
                _ => {}
            }
            continue;
        }
        visit(&ty);
        match &ty {
            ResolvedTy::GenericCallable { .. }
            | ResolvedTy::Function { .. }
            | ResolvedTy::Closure { .. }
            | ResolvedTy::TraitObject { .. } => intrinsic = true,
            _ => extend_release_children(&ty, &mut pending, |ty, pending| {
                module.extend_release_fields(ty, pending);
            }),
        }
    }
    (intrinsic, callees)
}
