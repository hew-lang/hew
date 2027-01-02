use std::collections::{BTreeMap, BTreeSet};

use crate::{ClosureId, SemClosure};

use hew_hir::{ItemId, SiteId};
use hew_parser::ast::Span;
use hew_types::{
    BuiltinType, DefId, NominalInstance, ResolvedTy, RuntimeVariantResultKind, TypeFacts,
    TypeInstanceKey,
};

use crate::ownership::{
    Binding, BindingTarget, BoundaryDecision, BytesLiteralId, OwnKind, PlaceBase, PlaceDecl,
    PlaceId, StringLiteralId, SuspendKind, TrapKind,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct BlockId(pub u32);
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ValueId(pub u32);
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct OpId(pub u32);
/// Static identity of a deferred action within a function.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct DeferId(pub u32);
/// Lexical cleanup boundary; nested active boundaries use distinct parks.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct DeferScopeId(pub u32);
/// Linear optional fault carrier, separate from source values and places.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct FaultParkId(pub u32);
/// Stable, module-local identity for a SIR direct-call target.
///
/// IDs are assigned from the deterministic [`SemModule::callables`] order;
/// unlike an emitted symbol, they are not reconstructed from spelling.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct CallableId(pub u32);

/// One selected process entry in a compiled test file. Vector position is the
/// runtime selection ordinal; a Result action is realized by a SIR adapter.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemTestEntry {
    pub callable: CallableId,
    pub declaration: DefId,
    pub action: hew_types::EntryExitAction,
    pub properties: Vec<hew_codec::property::Shape>,
}

/// Stable semantic identity for one generic HIR template.
///
/// This deliberately contains the resolver-minted declaration identity only.
/// A linker symbol is an emitted-name projection, not part of semantic
/// instance identity: two concrete SIR bodies are deduplicated by this
/// template plus their closed semantic substitutions.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct GenericTemplateId {
    pub declaration: DefId,
}

/// Closed semantic specialization of a generic HIR template.
///
/// SIR creates these at the normalized-HIR boundary.  `type_args` are
/// `ResolvedTy` facts only; no layout, ABI, storage, or target information is
/// permitted to enter this key.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct SirInstanceKey {
    pub template: GenericTemplateId,
    pub type_args: Vec<ResolvedTy>,
}

/// Public tags of the fieldless variants in `std.failure.DeliveryStage`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u32)]
pub enum DeliveryStage {
    BeforeHandler = 0,
    InHandler = 1,
    AfterHandler = 2,
}

impl CallableInstance {
    /// Only receive dispatch establishes a delivery, never lifecycle hooks.
    #[must_use]
    pub fn initial_delivery_stage(&self) -> DeliveryStage {
        match self {
            Self::ActorInterceptEntry { .. } => DeliveryStage::BeforeHandler,
            _ => DeliveryStage::InHandler,
        }
    }
}

/// Semantic instance kind of a resolved SIR callable.
///
/// `CallableId` is the identity of an emitted SIR body.  The source `ItemId`
/// and `DefId` retained by [`SemCallable`] are provenance for that body; they
/// are not sufficient to identify a generic instance on their own.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum CallableInstance {
    /// Private body behind an entry that must keep its declared signature.
    DirectBody {
        entry: CallableId,
    },
    Monomorphic,
    /// A private member of the concrete actor named by `SemCallableKind::HewActor`.
    /// Source declaration, that actor owner and the arguments of the member's
    /// own type parameters distinguish its body, including when multiple actor
    /// instances share the same generic source declaration.
    ActorMember {
        type_args: Vec<ResolvedTy>,
    },
    /// The delivery wrapper for one receive protocol member.
    ActorInterceptEntry {
        handler: u32,
    },
    /// A supervisor layer specialized into its child's actor turn.
    ActorSupervisorIntercept {
        layer: u32,
    },
    /// One checked spawn boundary. Written arguments are evaluated by its
    /// caller; defaults and lifecycle initialization share its allocation owner.
    ActorConstruction {
        enclosing: CallableId,
        site: hew_hir::HirNodeId,
    },
    Generic(SirInstanceKey),
    /// A concrete closure body, resolved by its environment descriptor.
    Closure(ClosureId),
    /// The synthesized process-entry body that realizes a `Result` exit plan
    /// under the entry declaration's identity.
    EntryAdapter,
    /// One declared child's spawn body, synthesized under its supervisor's
    /// bootstrap declaration. Every child of one supervisor shares that
    /// declaration, so the child index is what distinguishes them.
    SupervisorChild {
        supervisor: crate::SupervisorId,
        child: u32,
    },
    /// A start site specializes the actor constructor for its supplied keys.
    SupervisorMember {
        supervisor: crate::SupervisorId,
        child: u32,
        enclosing: CallableId,
        site: hew_hir::HirNodeId,
    },
    /// One dynamic restart budget operand over borrowed config.
    SupervisorIntensity {
        supervisor: crate::SupervisorId,
        window: bool,
    },
    /// Construction-time set size evaluated against borrowed config.
    SupervisorSize {
        maximum: bool,
        supervisor: crate::SupervisorId,
        child: u32,
    },
    /// Ordinary restart policy evaluated once against borrowed config: the
    /// supervisor's own when `child` is `None`, otherwise that child's override.
    SupervisorBackoff {
        supervisor: crate::SupervisorId,
        child: Option<u32>,
    },
    /// One child's `stop:` bound evaluated once against borrowed config.
    SupervisorStopBound {
        supervisor: crate::SupervisorId,
        child: u32,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Provenance {
    Site(SiteId),
    /// A pattern's read of one part it binds, from the value the site names.
    /// The part moves out of a variable that nothing reads it from again.
    Pattern(SiteId),
    Synthesized,
    Derived(Vec<SiteId>),
}

/// Proven source attribution for a semantic function body. As in HIR,
/// absence is `Unknown`, never an inferred root. The order puts the root unit
/// first, so reports read root file first.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Default)]
pub enum FunctionSourceOrigin {
    RootUnit,
    Foreign(String),
    #[default]
    Unknown,
}

/// One semantic use of an SSA value.
///
/// An operand carries no mode: what a use does to its value **is the op it
/// feeds** (§1.3). `begin_borrow`, `copy_value`, `move`, `fork`, `load.*` and
/// `store.*` are operations, not annotations on a read.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Operand {
    pub value: ValueId,
}

/// One value crossing a semantic call or suspension boundary.
///
/// The boundary owns its physical ownership decision. Keeping this wrapper
/// distinct from [`Operand`] prevents ordinary reads from acquiring a second
/// ownership authority.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BoundaryOperand {
    pub operand: Operand,
    pub decision: BoundaryDecision,
}

/// Stable position of an operand within one operation or terminator.
///
/// Operation slots follow the source order of their operands. Terminator
/// slots are deliberately flattened in a deterministic order: return value;
/// goto edge arguments; or branch condition, then-edge arguments, and
/// else-edge arguments. Rewrites use this together with [`UseSite`] rather
/// than relying on an incidental pointer into a mutable IR vector.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct OperandSlot(pub u32);

/// Stable position of an outgoing semantic CFG edge within one terminator.
///
/// A successor slot names the edge's role, not its target, because a branch
/// may carry two distinct edges to the same block: `goto` is slot `0`, a
/// branch's then and else edges are `0` and `1`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SuccessorSlot(pub u32);

/// Concrete, deterministic identity of one semantic SSA use.
///
/// A value's use site is either an operation operand, identified by its stable
/// [`OpId`], or a terminator operand, identified by its containing [`BlockId`].
/// The expected value closes the stale-index hole: a rewrite must not replace a
/// different value that later occupies the same slot. What the use *does* is
/// the operation's own kind, so no mode is part of this identity.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum UseSite {
    Operation {
        op: OpId,
        operand: OperandSlot,
        value: ValueId,
    },
    Terminator {
        block: BlockId,
        operand: OperandSlot,
        value: ValueId,
    },
}

#[derive(Debug, Clone, PartialEq)]
pub struct ValueDef {
    pub id: ValueId,
    pub ty: ResolvedTy,
    /// The §1.2 ownership obligation this value carries.
    pub own: OwnKind,
}

#[derive(Debug, Clone, PartialEq)]
pub struct BlockArg {
    pub value: ValueId,
    pub ty: ResolvedTy,
    /// The §1.2 ownership obligation this argument carries. §1.4 requires edge
    /// argument kinds to match block argument kinds exactly.
    pub own: OwnKind,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Edge {
    pub target: BlockId,
    /// Semantic uses forwarded to the target block arguments. §1.4 requires
    /// their ownership kinds to match the target's exactly.
    pub args: Vec<Operand>,
}

impl Edge {
    /// Visit edge arguments in their deterministic target-argument order.
    ///
    /// # Panics
    ///
    /// Panics only when an edge carries more operands than the module-local
    /// `u32` operand-slot range can represent.
    pub fn visit_operands(&self, mut visit: impl FnMut(OperandSlot, &Operand)) {
        for (index, operand) in self.args.iter().enumerate() {
            visit(
                OperandSlot(u32::try_from(index).expect("SIR edge operand count exceeds u32")),
                operand,
            );
        }
    }

    /// Mutable counterpart to [`Self::visit_operands`].
    ///
    /// # Panics
    ///
    /// Panics only when an edge carries more operands than the module-local
    /// `u32` operand-slot range can represent.
    pub fn visit_operands_mut(&mut self, mut visit: impl FnMut(OperandSlot, &mut Operand)) {
        for (index, operand) in self.args.iter_mut().enumerate() {
            visit(
                OperandSlot(u32::try_from(index).expect("SIR edge operand count exceeds u32")),
                operand,
            );
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct SemBlock {
    pub id: BlockId,
    pub args: Vec<BlockArg>,
    pub ops: Vec<SemOp>,
    pub terminator: SemTerminator,
    /// Source attribution for the terminator. A call is a terminator in SIR,
    /// so without this a statement whose only effect is a call has no source
    /// point of its own.
    pub terminator_provenance: Provenance,
}

impl SemBlock {
    /// Static operation inventory, including an operation executed only on
    /// checked acquisition success. Execution and availability analyzes must
    /// continue to honour the terminator's separate success and failure paths.
    #[must_use]
    pub fn operations(&self) -> impl DoubleEndedIterator<Item = &SemOp> {
        self.ops.iter().chain(self.terminator.materialization())
    }

    /// Mutable static inventory; control-flow rewrites remain explicit.
    pub fn operations_mut(&mut self) -> impl DoubleEndedIterator<Item = &mut SemOp> {
        let checked = match &mut self.terminator {
            SemTerminator::Materialize { operation, .. } => Some(operation.as_mut()),
            _ => None,
        };
        self.ops.iter_mut().chain(checked)
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct SemFunction {
    /// Source HIR item provenance for this body.
    ///
    /// A generic template can produce several SIR functions with this same
    /// value.  Consumers must use [`Self::callable`] as the body identity.
    pub id: ItemId,
    /// Module-local ABI-neutral identity of this body's resolved callable.
    /// The verifier proves this agrees with the callable table's checker
    /// declaration and exact emitted symbol; consumers must use it rather
    /// than rejoining functions by a symbol spelling.
    pub callable: CallableId,
    /// Resolver-minted source declaration identity.  `name` is an emitted
    /// symbol spelling, whereas calls and future monomorphization carry this
    /// stable semantic identity.
    pub declaration: DefId,
    pub name: String,
    /// Function declaration/body extent in the attribution named by
    /// [`Self::source_origin`].
    pub span: Span,
    pub source_origin: FunctionSourceOrigin,
    /// Exact owned inherent receiver eligible for explicit normal-exit completion.
    pub terminal_receiver: Option<ValueId>,
    pub params: Vec<BlockArg>,
    pub return_ty: ResolvedTy,
    pub entry: BlockId,
    pub blocks: Vec<SemBlock>,
    /// Semantic storage locations this body addresses, with typed origins and
    /// explicit lifetime operations independent of their physical allocation.
    pub places: Vec<PlaceDecl>,
    /// Every source binding in this body, parameters first and then statement
    /// bindings in source order (§1.6).
    ///
    /// Several bindings may name one value; a value no binding names is a
    /// lowering temp.
    pub bindings: Vec<Binding>,
}

impl SemFunction {
    /// Types of the SSA definitions in this function, including edge results.
    #[must_use]
    pub fn value_types(&self) -> BTreeMap<ValueId, &ResolvedTy> {
        let mut types: BTreeMap<_, _> = self.params.iter().map(|p| (p.value, &p.ty)).collect();
        for block in &self.blocks {
            types.extend(block.args.iter().map(|arg| (arg.value, &arg.ty)));
            types.extend(
                block
                    .ops
                    .iter()
                    .flat_map(|op| op.results.iter().map(|result| (result.id, &result.ty))),
            );
            block.terminator.visit_results(|result| {
                types.insert(result.id, &result.ty);
            });
        }
        types
    }

    /// The ownership obligation that `value` carries where it is defined.
    #[must_use]
    pub fn value_own(&self, value: ValueId) -> Option<OwnKind> {
        let mut own = self
            .params
            .iter()
            .find_map(|param| (param.value == value).then_some(param.own));
        for block in &self.blocks {
            let args = block.args.iter().map(|arg| (arg.value, arg.own));
            let results = block.ops.iter().flat_map(|op| &op.results);
            own = own.or_else(|| {
                args.chain(results.map(|result| (result.id, result.own)))
                    .find_map(|(defined, own)| (defined == value).then_some(own))
            });
            block.terminator.visit_results(|result| {
                if result.id == value {
                    own = Some(result.own);
                }
            });
        }
        own
    }

    /// The binding a §1.6 diagnostic should name for `value`: the most recent
    /// one, because a later `let` shadows an earlier name for the same value.
    #[must_use]
    pub fn binding_naming(&self, value: ValueId) -> Option<&Binding> {
        self.bindings
            .iter()
            .rev()
            .find(|binding| binding.target == BindingTarget::Value(value))
    }

    /// The provenance of the operation or terminator that defines `value`. A
    /// block argument takes that of the one value every edge passes for it.
    #[must_use]
    pub fn definition_provenance(&self, mut value: ValueId) -> Option<&Provenance> {
        let mut seen = std::collections::BTreeSet::new();
        while seen.insert(value) {
            let argument = self.blocks.iter().find_map(|block| {
                let index = block.args.iter().position(|arg| arg.value == value)?;
                Some((block.id, index))
            });
            let Some((target, index)) = argument else {
                break;
            };
            let mut passed = std::collections::BTreeSet::new();
            for block in &self.blocks {
                block.terminator.visit_successors(|edge| {
                    if edge.target == target {
                        passed.extend(edge.args.get(index).map(|operand| operand.value));
                    }
                });
            }
            let [source] = Vec::from_iter(passed)[..] else {
                return None;
            };
            value = source;
        }
        self.blocks.iter().find_map(|block| {
            let operation = block
                .ops
                .iter()
                .find(|op| op.results.iter().any(|result| result.id == value));
            operation.map(|op| &op.provenance).or_else(|| {
                let mut defines = false;
                block
                    .terminator
                    .visit_results(|result| defines |= result.id == value);
                defines.then_some(&block.terminator_provenance)
            })
        })
    }

    /// The source binding whose storage root is `place`.
    ///
    /// Rule 6a reads the binding's name, span, and mutability through this
    /// relation. The provenance remains in the ordered binding table; neither
    /// [`PlaceDecl`] nor `store.assign` duplicates it.
    #[must_use]
    pub fn binding_rooting(&self, place: PlaceId) -> Option<&Binding> {
        self.bindings
            .iter()
            .find(|binding| binding.target == BindingTarget::Place(place))
    }
}

/// The checked entry used by a prepared invocation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum InvocationCallee {
    Direct(CallableId),
    Mutable {
        target: CallableId,
        receiver: BoundaryOperand,
        update: hew_types::ReceiverUpdate,
    },
    Dyn {
        receiver: BoundaryOperand,
        slot: u32,
        method: hew_types::DefId,
    },
    Indirect {
        receiver: BoundaryOperand,
        specialization: Option<crate::CallableSpecializationId>,
    },
}

impl InvocationCallee {
    #[must_use]
    pub fn receiver(&self) -> Option<&BoundaryOperand> {
        match self {
            Self::Direct(_) => None,
            Self::Indirect { receiver, .. }
            | Self::Mutable { receiver, .. }
            | Self::Dyn { receiver, .. } => Some(receiver),
        }
    }
    pub fn receiver_mut(&mut self) -> Option<&mut BoundaryOperand> {
        match self {
            Self::Direct(_) => None,
            Self::Indirect { receiver, .. }
            | Self::Mutable { receiver, .. }
            | Self::Dyn { receiver, .. } => Some(receiver),
        }
    }
}

/// The Hew call convention before physical MIR selects concrete carriers.
/// Failure transport is the signature's explicit failure-domain contract;
/// runtime and foreign boundaries retain their own typed signatures.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SemCallConv {
    Default,
}

/// Semantic class of a callable in the initial SIR direct-call domain.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SemCallableKind {
    /// An ordinary Hew user function or flattened impl-method body.
    HewDirect,
    /// A closure body with an explicit environment receiver.
    HewClosure,
    /// A private actor body entered with its exclusive initialized state seat.
    HewActor(crate::ActorId),
}

/// ABI disposition for one semantic callable parameter.
///
/// This is intentionally separate from an operand: a call operand expresses the
/// semantic use at one call site, while this records the callee-side ABI
/// obligation that ownership/layout MIR must eventually realize.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SemParamPassing {
    /// The initial scalar direct-call domain accepts only non-owning reads.
    ReadOnly,
    /// The caller retains the value and grants shared access for the call.
    Borrow,
    /// The caller retains the value and grants exclusive access for the call.
    BorrowMut,
    /// The callee receives the ownership obligation on both return and fault.
    Consume,
}

/// ABI-neutral parameter facts owned by a resolved SIR callable.
#[derive(Debug, Clone, PartialEq)]
pub struct SemAbiParam {
    pub ty: ResolvedTy,
    pub passing: SemParamPassing,
    /// The parameter's storage projection is visible to its caller. Scalar
    /// direct calls set it `false`; a `true` must be stated here, never
    /// inferred downstream.
    pub caller_visible_projection: bool,
}

/// ABI-neutral signature of a resolved SIR callable.
#[derive(Debug, Clone, PartialEq)]
pub struct SemSignature {
    pub failure_domain: hew_types::CallableFailureDomain,
    pub params: Vec<SemAbiParam>,
    pub return_ty: ResolvedTy,
}

impl SemSignature {
    /// The body can wait for a callback even when a specific application
    /// has been proved non-waiting by the checker.
    #[must_use]
    pub fn has_transparent_callback(&self) -> bool {
        self.params.iter().any(|param| {
            matches!(param.ty.callable_body(), ResolvedTy::Function { capabilities, .. }
                if capabilities.wait == hew_types::CallableWait::Parameter)
        })
    }

    /// A `var self` method: its first parameter is a receiver its caller sees
    /// again, in the dual return and handed back when it fails. An owning
    /// receiver is consumed and a plain one copied, so both come back whole.
    #[must_use]
    pub fn hands_back_receiver(&self) -> bool {
        self.params.first().is_some_and(|param| {
            param.caller_visible_projection
                && matches!(
                    param.passing,
                    SemParamPassing::Consume | SemParamPassing::ReadOnly
                )
        })
    }

    pub(crate) fn erased_return_ty(
        &self,
        boundary: SemParamPassing,
        facts: &crate::ownership::TypeFactTable,
    ) -> Result<&ResolvedTy, String> {
        let receiver = self
            .params
            .first()
            .ok_or_else(|| "erased implementation takes no receiver".to_string())?;
        if self.hands_back_receiver() {
            if boundary != SemParamPassing::BorrowMut {
                return Err("receiver handback requires a mutable erased boundary".into());
            }
            let ResolvedTy::Tuple(fields) = &self.return_ty else {
                return Err("receiver handback requires a dual result".into());
            };
            if let [result, returned_receiver] = fields.as_slice() {
                if *returned_receiver == receiver.ty {
                    return Ok(result);
                }
            }
            return Err("dual result does not return the erased receiver".into());
        }
        // The consuming slot takes the box. A bit-copy payload has no
        // obligation of its own, so the concrete method receives its bits.
        let takes_bits = boundary == SemParamPassing::Consume
            && receiver.passing == SemParamPassing::ReadOnly
            && OwnKind::of_ty(&receiver.ty, facts)? == OwnKind::None;
        if takes_bits || dyn_passing_admits(boundary, receiver.passing) {
            Ok(&self.return_ty)
        } else {
            Err("implementation changes the erased receiver transfer".into())
        }
    }
}

pub(crate) fn dyn_passing_admits(
    boundary: SemParamPassing,
    implementation: SemParamPassing,
) -> bool {
    match boundary {
        SemParamPassing::Consume => implementation == SemParamPassing::Consume,
        SemParamPassing::BorrowMut => implementation == SemParamPassing::BorrowMut,
        SemParamPassing::Borrow | SemParamPassing::ReadOnly => matches!(
            implementation,
            SemParamPassing::Borrow | SemParamPassing::ReadOnly
        ),
    }
}

/// Body-free semantic header for one generic HIR definition.
///
/// SIR never retains an abstract generic function body: every
/// [`CallableInstance::Generic`] is a concrete, closed semantic instance.
/// The header preserves just enough pre-substitution semantic information for
/// the verifier to prove that a concrete callable's provenance, signature,
/// and derived emitted symbol actually match its [`SirInstanceKey`].  It is
/// deliberately free of layout, ABI carrier, storage, and target facts.
#[derive(Debug, Clone, PartialEq)]
pub struct SemGenericTemplate {
    /// Semantic template identity used by every concrete instance key.
    pub id: GenericTemplateId,
    /// Source HIR provenance only; this is not the identity of a concrete SIR
    /// callable body.
    pub function: ItemId,
    /// Base emitted symbol. Concrete symbols are derived from this *after*
    /// semantic-key selection and are never part of the key itself.
    pub symbol: String,
    pub source_origin: FunctionSourceOrigin,
    /// Canonical source-semantic parameters in substitution order.
    pub type_params: Vec<hew_types::ParamHead>,
    /// The checked declaration has no trait or receiver bounds on its parameters.
    pub unconstrained_parameters: bool,
    /// Pre-substitution semantic callable signature.
    pub signature: SemSignature,
}

impl SemGenericTemplate {
    pub(crate) fn instantiate_signature<E>(
        &self,
        key: &SirInstanceKey,
        mut ownership: impl FnMut(&ResolvedTy) -> Result<OwnKind, E>,
    ) -> Result<SemSignature, E> {
        Ok(SemSignature {
            failure_domain: self.signature.failure_domain,
            params: self
                .signature
                .params
                .iter()
                .map(|parameter| {
                    let ty = hew_types::substitute_type_params(
                        &parameter.ty,
                        &self.type_params,
                        &key.type_args,
                    );
                    let own = ownership(&ty)?;
                    Ok(crate::SemAbiParam {
                        ty,
                        passing: if own == crate::OwnKind::Owned {
                            if parameter.passing == SemParamPassing::Consume {
                                SemParamPassing::Consume
                            } else {
                                SemParamPassing::Borrow
                            }
                        } else {
                            SemParamPassing::ReadOnly
                        },
                        caller_visible_projection: parameter.caller_visible_projection,
                    })
                })
                .collect::<Result<Vec<_>, E>>()?,
            return_ty: hew_types::substitute_type_params(
                &self.signature.return_ty,
                &self.type_params,
                &key.type_args,
            ),
        })
    }

    /// `id` is the module-local identity interned for the full instance key.
    /// The template name is retained for debugging. The reserved suffix
    /// distinguishes all specializations independently of their type spelling.
    pub(crate) fn instance_symbol(&self, id: CallableId) -> String {
        format!("{}$instance${}", self.symbol, id.0)
    }
}

/// One checker-resolved, ABI-neutral SIR callable.
///
/// This table is the sole SIR authority for a direct call's stable semantic
/// declaration, exact emitted symbol, source provenance, and signature.  A
/// callable may deliberately have no [`SemFunction`] body: HIR-to-SIR records
/// every eligible scalar declaration before body lowering so a strict driver
/// can diagnose a *reachable* missing body without treating unrelated
/// unsupported functions as a module-wide failure.
#[derive(Debug, Clone, PartialEq)]
pub struct SemCallable {
    pub id: CallableId,
    /// Source HIR item provenance for the body.  This is not an SIR-body
    /// identity: one generic HIR item may have multiple concrete callables.
    pub function: ItemId,
    /// Resolver-minted semantic declaration identity.
    pub declaration: DefId,
    /// Whether this callable is a monomorphic source body or one concrete
    /// generic specialization.  This is the authoritative semantic instance
    /// identity; `symbol` is only its derived emitted-name projection.
    pub instance: CallableInstance,
    /// Exact private-ABI body symbol, assigned in the reserved `__hew_`
    /// namespace from the resolver's direct-call symbol. Generic instances and
    /// closures derive their names from that same private symbol authority.
    pub symbol: String,
    pub source_origin: FunctionSourceOrigin,
    pub signature: SemSignature,
    pub call_conv: SemCallConv,
    pub kind: SemCallableKind,
}

/// Module-local identity of one demanded concrete record shape.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct AggregateShapeId(pub u32);

/// Semantic aggregate shape selected by an operation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum AggregateShapeRef {
    /// Tuple field order and types come from the operation's exact tuple type.
    Tuple,
    /// Named record shape carried in [`SemModule::aggregate_shapes`].
    Record(AggregateShapeId),
}

/// One ordered, fully substituted record field.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemAggregateField {
    pub name: String,
    pub ty: ResolvedTy,
}

/// Exact semantic shape of one concrete named record used by demanded bodies.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemAggregateShape {
    pub id: AggregateShapeId,
    pub aggregate_ty: ResolvedTy,
    pub instance: Option<NominalInstance>,
    /// Exact declaration discipline, independent of the classes of members.
    /// A plain record containing a resource is still structurally projectable;
    /// a resource or linear declaration cannot be partially dismantled.
    pub marker: hew_types::DeclarationMarker,
    pub fields: Vec<SemAggregateField>,
}

/// Module-local identity of one `#[offload]` extern a body calls.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct OffloadId(pub u32);

/// Module-local identity of one demanded `(dyn Trait, concrete type)` table.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SemVtableId(pub u32);

/// Require exact trait declarations before a dispatch table or dynamic call
/// crosses into a stage that keys by `ResolvedTy`.
pub(crate) fn require_dyn_trait_ids(dyn_ty: &ResolvedTy) -> Result<(), String> {
    let ResolvedTy::TraitObject { traits } = dyn_ty else {
        return Err("dispatch erasure does not name a trait object".to_string());
    };
    for bound in traits {
        if bound.trait_id.is_none() {
            return Err(format!(
                "dispatch erasure of `{}` has no checker-owned trait declaration",
                bound.trait_name
            ));
        }
    }
    Ok(())
}

/// One dispatchable slot of a demanded trait-object table.
///
/// `slot` is the checker's 0-based layout index; SIR never recomputes it.
#[derive(Debug, Clone, PartialEq)]
pub struct SemVtableSlot {
    pub slot: u32,
    /// The trait method declaration this slot dispatches.
    pub method: hew_types::DefId,
    /// Suspension capability declared by the trait, independent of the filler.
    pub effect: hew_types::check::SlotEffect,
    /// The exact implementation this concrete type contributes.
    pub callee: CallableId,
    /// How the erased receiver crosses the dispatch boundary.
    pub receiver: SemParamPassing,
    /// The dispatch signature, excluding the receiver.
    pub signature: SemSignature,
}

/// Exact semantic dispatch table for one erasure of a concrete type.
///
/// One table per `(dyn Trait, concrete type)`: the coercion site names the
/// concrete type, and every dispatch on the resulting value reads a slot by
/// index. Physical MIR realizes the table; SIR decides which implementations
/// fill it.
#[derive(Debug, Clone, PartialEq)]
pub struct SemVtable {
    pub id: SemVtableId,
    /// A retained carrier whose concrete value separates on first write.
    pub shared: bool,
    pub dyn_ty: ResolvedTy,
    pub concrete_ty: ResolvedTy,
    /// The filled slots in layout order. A method whose `where` clause the
    /// trait object itself does not meet cannot be called on it, so its slot
    /// is left out of every table of that trait object.
    pub slots: Vec<SemVtableSlot>,
}

/// Module-local identity of one demanded concrete enum shape.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct VariantShapeId(pub u32);

/// One ordered, fully substituted enum-variant payload field.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemVariantField {
    pub name: String,
    pub ty: ResolvedTy,
}

/// How the source declares one variant's payload.
///
/// The declared form is a source fact, not something a consumer infers from
/// field spelling: a tuple variant's field names are synthesized positions, so
/// a reader that guessed from them would read `Square(1)` and `Circle(3)` the
/// same way.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SemVariantKind {
    /// Opaque tag and payload of an open wire enum. Only decoding creates it.
    UnknownWire,
    /// `Nil` - no payload.
    Unit,
    /// `Square(i64)` - positional payload.
    Tuple,
    /// `Circle { radius: i64 }` - the source names each payload field.
    Struct,
}

/// One enum variant in declaration order.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemVariant {
    pub name: String,
    pub kind: SemVariantKind,
    pub fields: Vec<SemVariantField>,
}

impl SemVariant {
    /// Structural display must not expose a decode-only case's opaque bytes.
    #[must_use]
    pub fn visible_fields(&self) -> &[SemVariantField] {
        if self.kind == SemVariantKind::UnknownWire {
            &[]
        } else {
            &self.fields
        }
    }
}

/// Exact semantic shape of one concrete enum used by demanded bodies.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemVariantShape {
    pub id: VariantShapeId,
    pub enum_ty: ResolvedTy,
    pub is_indirect: bool,
    pub variants: Vec<SemVariant>,
    /// Closed runtime roles paired with their declaration-order tags.
    /// Source names are joined once when SIR admits the exact enum shape.
    pub runtime_tags: Vec<(RuntimeVariantRole, u32)>,
}

/// Roles for variants the runtime can construct without executing a Hew body.
/// The role is qualified by its owning enum, so a user's same-named variant
/// cannot become a runtime result through a spelling collision.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum RuntimeVariantRole {
    CrashKindFault,
    CrashKindHeapExceeded,
    CrashKindPartitionDetected,
    CrashKindHandlerFailed,
    CrashKindTimerOverdue,
    CrashKindStackOverflow,
    CrashKindWaitCycle,
    CrashActionRestart,
    CrashActionEscalate,
    CrashActionGiveUp,
    OptionSome,
    OptionNone,
    ResultOk,
    ResultErr,
    OffloadTimedOut,
    OffloadFailed,
    StartErrorFull,
    StartErrorStopping,
    StartErrorFaulted,
    IoErrorNotFound,
    IoErrorPermissionDenied,
    IoErrorAlreadyExists,
    IoErrorTimedOut,
    IoErrorCancelled,
    IoErrorUnsupported,
    IoErrorMessage,
    ActorErrorRejected,
    ActorErrorFailed,
    ActorErrorTrapped,
    ActorErrorRefused,
    CallerActor,
    CallerTask,
    CallerTimer,
    CallerNode,
    ActorErrorDead,
    ActorErrorRestarting,
    ActorErrorFull,
    ActorErrorTimedOut,
    ActorErrorNodeNotRunning,
    ActorErrorRoutingFailed,
    ActorErrorEncodeFailed,
    ActorErrorMessageTooLarge,
    ActorErrorConnectionDropped,
    ActorErrorPartition,
    SendErrorFull,
    SendErrorClosed,
    SendErrorPartition,
    SendErrorStaleRef,
    SendErrorLocalShutdown,
    SendErrorCancelled,
    SendErrorVersionMismatch,
    SendErrorBackpressure,
    SendErrorDead,
    SendErrorRestarting,
    SendErrorUnauthorized,
    SendErrorInvalidMessage,
    SendErrorMessageTooLarge,
    SendErrorTimedOut,
    SendErrorWriteTimedOut,
    DeliveryAccepted,
    DeliveryDiscarded,
    LinkErrorNoContext,
    DownTargetLocal,
    DownTargetRemote,
    DownTargetRole,
    DownReasonStopped,
    DownReasonTerminated,
    DownReasonCrashed,
    DownReasonMonitorLost,
    DownReasonLocalShutdown,
}

impl SemVariantShape {
    /// Numeric tag selected from this exact shape for a closed runtime role.
    #[must_use]
    pub fn runtime_tag(&self, role: RuntimeVariantRole) -> Option<u32> {
        self.runtime_tags
            .iter()
            .find_map(|(candidate, tag)| (*candidate == role).then_some(*tag))
    }
}

/// Module-local descriptor references proven to implement one closed runtime
/// variant-result contract. These are references into the existing aggregate
/// and variant tables, not a second layout or tag description.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RuntimeVariantShapeRefs {
    pub result: VariantShapeId,
    pub result_ok: u32,
    pub result_err: u32,
    pub error: AggregateShapeId,
    pub error_len: VariantShapeId,
    pub error_len_some: u32,
    pub error_len_none: u32,
}

fn runtime_error_len_shape<'a>(
    error_len: &SemAggregateField,
    error_ty: &ResolvedTy,
    variant_shapes: &'a [SemVariantShape],
) -> Result<&'a SemVariantShape, String> {
    let ResolvedTy::Named {
        args,
        head: hew_types::TypeHead::Builtin(BuiltinType::Option),
        ..
    } = &error_len.ty
    else {
        return Err(format!(
            "runtime variant error `{}` error_len field must be Option<i64>",
            error_ty.user_facing()
        ));
    };
    if error_len.name != "error_len" || args.as_slice() != [ResolvedTy::I64] {
        return Err(format!(
            "runtime variant error `{}` error_len field must be Option<i64>",
            error_ty.user_facing()
        ));
    }
    let shape = variant_shapes
        .iter()
        .find(|shape| shape.enum_ty == error_len.ty)
        .ok_or_else(|| "runtime variant error_len has no demanded Option descriptor".to_string())?;
    let [some, none] = shape.variants.as_slice() else {
        return Err(
            "runtime variant error_len Option must have Some and None variants".to_string(),
        );
    };
    if some.name != "Some"
        || some.fields.len() != 1
        || some.fields[0].ty != ResolvedTy::I64
        || none.name != "None"
        || !none.fields.is_empty()
    {
        return Err("runtime variant error_len has a malformed Option descriptor".to_string());
    }
    Ok(shape)
}

/// Validate the demanded descriptors used by a runtime-produced enum value.
///
/// The runtime family constrains the exact language types. Descriptor tables
/// remain authoritative for declaration-order tags and ordered record fields.
/// This join prevents a hand-written SIR module from pairing a valid runtime
/// family with a same-named or malformed payload shape.
///
/// # Errors
///
/// Refuses a result type outside the closed runtime contract, a missing exact
/// descriptor, or any disagreement in canonical variant, field, or payload
/// shape.
pub fn runtime_variant_shape_refs(
    defs: &hew_types::DefTable,
    kind: RuntimeVariantResultKind,
    result_ty: &ResolvedTy,
    aggregate_shapes: &[SemAggregateShape],
    variant_shapes: &[SemVariantShape],
) -> Result<RuntimeVariantShapeRefs, String> {
    let (ok_ty, error_ty) = kind.payload_types(defs, result_ty).ok_or_else(|| {
        format!(
            "runtime variant result contract does not admit `{}`",
            result_ty.user_facing()
        )
    })?;
    let result = variant_shapes
        .iter()
        .find(|shape| &shape.enum_ty == result_ty)
        .ok_or_else(|| {
            format!(
                "runtime variant result `{}` has no demanded variant descriptor",
                result_ty.user_facing()
            )
        })?;
    let [ok, err] = result.variants.as_slice() else {
        return Err(format!(
            "runtime variant result `{}` must have exactly Ok and Err variants",
            result_ty.user_facing()
        ));
    };
    if ok.name != "Ok" || ok.fields.len() != 1 || ok.fields[0].ty != *ok_ty {
        return Err(format!(
            "runtime variant result `{}` has a malformed Ok payload descriptor",
            result_ty.user_facing()
        ));
    }
    if err.name != "Err" || err.fields.len() != 1 || err.fields[0].ty != *error_ty {
        return Err(format!(
            "runtime variant result `{}` has a malformed Err payload descriptor",
            result_ty.user_facing()
        ));
    }

    let error = aggregate_shapes
        .iter()
        .find(|shape| &shape.aggregate_ty == error_ty)
        .ok_or_else(|| {
            format!(
                "runtime variant error `{}` has no demanded aggregate descriptor",
                error_ty.user_facing()
            )
        })?;
    if error.instance.is_none() || error_ty.nominal_instance(defs) != error.instance {
        return Err(format!(
            "runtime variant error `{}` descriptor has the wrong nominal identity",
            error_ty.user_facing()
        ));
    }
    let [valid_up_to, error_len] = error.fields.as_slice() else {
        return Err(format!(
            "runtime variant error `{}` must have valid_up_to and error_len fields",
            error_ty.user_facing()
        ));
    };
    if valid_up_to.name != "valid_up_to" || valid_up_to.ty != ResolvedTy::I64 {
        return Err(format!(
            "runtime variant error `{}` has a malformed valid_up_to field",
            error_ty.user_facing()
        ));
    }
    let error_len_shape = runtime_error_len_shape(error_len, error_ty, variant_shapes)?;

    Ok(RuntimeVariantShapeRefs {
        result: result.id,
        result_ok: result
            .runtime_tag(RuntimeVariantRole::ResultOk)
            .ok_or_else(|| "runtime Result descriptor has no checked Ok role".to_string())?,
        result_err: result
            .runtime_tag(RuntimeVariantRole::ResultErr)
            .ok_or_else(|| "runtime Result descriptor has no checked Err role".to_string())?,
        error: error.id,
        error_len: error_len_shape.id,
        error_len_some: error_len_shape
            .runtime_tag(RuntimeVariantRole::OptionSome)
            .ok_or_else(|| "runtime error_len descriptor has no checked Some role".to_string())?,
        error_len_none: error_len_shape
            .runtime_tag(RuntimeVariantRole::OptionNone)
            .ok_or_else(|| "runtime error_len descriptor has no checked None role".to_string())?,
    })
}

/// A rendering keeps source aliases distinct from their normalized storage type.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct StructuralType {
    pub value: ResolvedTy,
    pub source: ResolvedTy,
}

impl StructuralType {
    #[must_use]
    pub fn canonical(ty: &ResolvedTy) -> Self {
        Self {
            value: ty.clone(),
            source: ty.clone(),
        }
    }
}

/// Checked Display selection and source identities of structural children.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct SemStructuralRender {
    pub display: Option<CallableId>,
    pub members: Vec<StructuralType>,
}

#[derive(Debug, Clone, PartialEq, Default)]
pub struct SemModule {
    /// Direct applications whose callback dependencies the checker proved
    /// synchronous. The same callee can have other, waiting applications.
    pub nonwaiting_applications: std::collections::BTreeSet<(CallableId, OpId, CallableId)>,
    /// Generator values with a checker proof that releasing the producer cannot wait.
    pub nonwaiting_generators: std::collections::BTreeSet<(CallableId, crate::ValueId)>,
    pub c_abi: hew_types::c_abi::SourceCAbi,
    pub coverage: crate::CoveragePlan,
    /// Checked rendering selections and alias-preserving child identities.
    /// Only each key's value type participates in ownership and target layout.
    pub structural_display: BTreeMap<StructuralType, SemStructuralRender>,
    /// Demanded actors with exact state, body and receive protocol identities.
    pub actors: Vec<crate::SemActor>,
    /// Demanded supervisors with their config, restart policy and child roles.
    pub supervisors: Vec<crate::SemSupervisor>,
    /// Exact resource release recipes; ownership remains in SSA and places.
    pub resources: BTreeMap<ResolvedTy, crate::ResourceRelease>,
    /// Release effects keyed by exact semantic value type.
    pub release_effects: BTreeMap<ResolvedTy, crate::TypeReleaseEffects>,
    /// Concrete environments in canonical module-local identity order.
    pub closures: Vec<SemClosure>,
    pub callable_specializations: Vec<Vec<ResolvedTy>>,
    /// Non-suspending concrete clone bodies used by copies and erased detachment.
    pub clone_impls: BTreeMap<ResolvedTy, CallableId>,
    /// Checker-selected operations demanded by concrete collection keys.
    /// User methods retain their resolved declaration and specialization;
    /// derived operations compose the separately selected component plans.
    pub value_capabilities:
        BTreeMap<(ResolvedTy, hew_types::ValueCapability), crate::SemValueMethodPlan>,
    /// Deterministic resolved direct-call authority.  IDs must equal their
    /// indexes in this vector; [`crate::verify_module`] checks that invariant.
    pub callables: Vec<SemCallable>,
    /// Body-free generic semantic headers. These are the substitution
    /// authority for concrete generic callables and must not be confused with
    /// abstract SIR function bodies.
    pub generic_templates: Vec<SemGenericTemplate>,
    /// Every root-unit callable in `callables` order. This supports source
    /// provenance and diagnostics; executable strict reachability starts only
    /// from [`Self::entry_callable`], so unrelated root bodies do not block a
    /// selected program.
    pub root_unit_callables: Vec<CallableId>,
    /// Checker-selected process entry and the exit action physical lowering
    /// realizes. A `Result` action never reaches here: SIR consumes it in
    /// the entry adapter and publishes the integer status that body returns.
    pub entry_exit_plan: Option<hew_types::EntryExitPlan>,
    /// Resolved entry callable, projected by joining the entry plan's `DefId`.
    /// Neither lowering nor the verifier rediscovers an entry from a
    /// declaration path or emitted symbol.
    pub entry_callable: Option<CallableId>,
    /// Ordered entry points of a compile-once test dispatcher.
    pub test_entries: Vec<SemTestEntry>,
    pub functions: Vec<SemFunction>,
    /// Demanded trait-object dispatch tables in module-local ID order.
    pub vtables: Vec<SemVtable>,
    /// Concrete named aggregate shapes mentioned by demanded SIR bodies, in
    /// module-local ID order. Tuple shapes remain structural in `ResolvedTy`.
    pub aggregate_shapes: crate::ShapeTable<SemAggregateShape>,
    /// Concrete enum shapes mentioned by demanded SIR bodies, in module-local
    /// ID order. Variant order is the declaration-order tag contract.
    pub variant_shapes: crate::ShapeTable<SemVariantShape>,
    /// The §6.3 fact table for every type this module's bodies mention,
    /// projected from `TypeCheckOutput::type_facts`.
    ///
    /// Carried on the module rather than passed to `verify_module` so a
    /// hand-written SIR fixture can be verified at all, and so every existing
    /// caller keeps its signature.
    pub type_facts: BTreeMap<TypeInstanceKey, TypeFacts>,
    /// Interned `string` literal pool. `BTreeMap` per §6.1's determinism rule.
    pub string_literals: BTreeMap<StringLiteralId, String>,
    /// Interned `bytes` literal pool. `BTreeMap` per §6.1's determinism rule.
    pub bytes_literals: BTreeMap<BytesLiteralId, Vec<u8>>,
    /// Regex-literal patterns in `literal_id` order, carried straight from
    /// HIR's deduplicated table. Each is compiled once into the module's
    /// handle array; a `RegexMatch` call selects its slot by index. Native
    /// module initialization and cleanup own the handles.
    pub regex_patterns: Vec<String>,
    /// Root-unit lexical scopes and site offsets, for native debug metadata.
    pub debug: crate::SemDebugFacts,
    /// The compilation's declaration table: every `DefId` in the module
    /// indexes it, and it renders declarations for diagnostics and symbols.
    pub defs: std::sync::Arc<hew_types::DefTable>,
    /// `#[offload]` externs called by this module's bodies, by [`OffloadId`].
    pub offloads: Vec<crate::ExternSignature>,
}

impl SemModule {
    /// Exact Display bodies selected for a structural formatting operand.
    ///
    /// # Errors
    /// The structural plan is missing for the operand or one of its members.
    pub fn structural_format_callees(
        &self,
        ty: &ResolvedTy,
    ) -> Result<BTreeSet<CallableId>, &'static str> {
        let mut pending = vec![StructuralType::canonical(ty)];
        let mut seen = BTreeSet::new();
        let mut callees = BTreeSet::new();
        while let Some(key) = pending.pop() {
            if seen.insert(key.clone()) {
                let selected = self
                    .structural_display
                    .get(&key)
                    .ok_or("structural formatting has no checked display")?;
                callees.extend(selected.display);
                pending.extend(selected.members.iter().cloned());
            }
        }
        Ok(callees)
    }

    /// Look up a callable only when its identity agrees with the canonical
    /// table index.  This intentionally fails closed for malformed tables.
    #[must_use]
    pub fn callable(&self, id: CallableId) -> Option<&SemCallable> {
        self.callables
            .get(usize::try_from(id.0).ok()?)
            .filter(|callable| callable.id == id)
    }

    /// Resolve a dispatch table only when its ID agrees with the canonical
    /// table position.
    #[must_use]
    pub fn vtable(&self, id: SemVtableId) -> Option<&SemVtable> {
        self.vtables
            .get(usize::try_from(id.0).ok()?)
            .filter(|vtable| vtable.id == id)
    }

    /// Resolve a record shape only when its ID agrees with the canonical table
    /// position.
    #[must_use]
    pub fn aggregate_shape(&self, id: AggregateShapeId) -> Option<&SemAggregateShape> {
        self.aggregate_shapes
            .get(usize::try_from(id.0).ok()?)
            .filter(|shape| shape.id == id)
    }

    /// Resolve the one exact concrete record descriptor for a semantic type.
    #[must_use]
    pub fn aggregate_shape_for_type(&self, ty: &ResolvedTy) -> Option<&SemAggregateShape> {
        self.aggregate_shapes.for_type(ty)
    }

    /// Resolve an enum shape only when its ID agrees with the canonical table
    /// position.
    #[must_use]
    pub fn variant_shape(&self, id: VariantShapeId) -> Option<&SemVariantShape> {
        self.variant_shapes
            .get(usize::try_from(id.0).ok()?)
            .filter(|shape| shape.id == id)
    }

    /// Resolve the one exact concrete enum descriptor for a semantic type.
    #[must_use]
    pub fn variant_shape_for_type(&self, ty: &ResolvedTy) -> Option<&SemVariantShape> {
        self.variant_shapes.for_type(ty)
    }

    /// Find a monomorphic resolved callable from checker-owned declaration
    /// identity.
    ///
    /// A generic declaration can own many concrete SIR bodies, so callers
    /// must use [`Self::callable_for_instance`] for that case rather than
    /// accidentally selecting an arbitrary specialization.
    #[must_use]
    pub fn callable_for_declaration(&self, declaration: &DefId) -> Option<&SemCallable> {
        self.callables.iter().find(|callable| {
            &callable.declaration == declaration
                && matches!(callable.instance, CallableInstance::Monomorphic)
        })
    }

    /// Find one concrete generic callable from its closed semantic key.
    #[must_use]
    pub fn callable_for_instance(&self, key: &SirInstanceKey) -> Option<&SemCallable> {
        self.callables.iter().find(|callable| {
            matches!(&callable.instance, CallableInstance::Generic(candidate) if candidate == key)
        })
    }

    /// Look up the body-free semantic template header for an instance key.
    #[must_use]
    pub fn generic_template(&self, id: &GenericTemplateId) -> Option<&SemGenericTemplate> {
        self.generic_templates
            .iter()
            .find(|template| &template.id == id)
    }

    /// Build the callable-to-body association once.
    ///
    /// Every consumer that needs a body for a resolved callable goes through
    /// this. Walking `functions` per lookup made whole-module work quadratic
    /// and invited each caller to reinvent the "exactly one body" rule.
    #[must_use]
    pub fn function_index(&self) -> SemFunctionIndex<'_> {
        let mut by_callable = vec![BodySlot::Absent; self.callables.len()];
        for (position, function) in self.functions.iter().enumerate() {
            let Ok(slot) = usize::try_from(function.callable.0) else {
                continue;
            };
            let Some(entry) = by_callable.get_mut(slot) else {
                continue;
            };
            *entry = match entry {
                BodySlot::Absent => BodySlot::One(position),
                BodySlot::One(_) | BodySlot::Ambiguous => BodySlot::Ambiguous,
            };
        }
        SemFunctionIndex {
            module: self,
            by_callable,
        }
    }
}

/// Which body in `SemModule::functions` realizes a callable.
#[derive(Debug, Clone, Copy)]
enum BodySlot {
    Absent,
    One(usize),
    /// More than one body claims the callable. The module is malformed
    /// (`crate::verify_module` reports it); the index refuses the id rather
    /// than picking a winner by position.
    Ambiguous,
}

/// A module's callable-to-body association, built once by
/// [`SemModule::function_index`].
#[derive(Debug)]
pub struct SemFunctionIndex<'m> {
    module: &'m SemModule,
    by_callable: Vec<BodySlot>,
}

impl<'m> SemFunctionIndex<'m> {
    /// Return the lowered SIR body for `callable`.
    ///
    /// Absence is meaningful to strict call-graph selection — a callable may
    /// legitimately have no body — and is not by itself a malformed table.
    #[must_use]
    pub fn function(&self, callable: CallableId) -> Option<&'m SemFunction> {
        self.module.callable(callable)?;
        let slot = self
            .by_callable
            .get(usize::try_from(callable.0).ok()?)
            .copied()?;
        let BodySlot::One(position) = slot else {
            return None;
        };
        self.module.functions.get(position)
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct SemOp {
    pub id: OpId,
    /// SSA values defined by this operation, in operation-defined order.
    pub results: Vec<ValueDef>,
    pub kind: SemOpKind,
    pub provenance: Provenance,
}

impl SemOp {
    /// Visit this operation's semantic operands in deterministic operand-slot
    /// order. Analyzes and rewrites must use this rather than matching every
    /// [`SemOpKind`] variant themselves.
    pub fn visit_operands(&self, visit: impl FnMut(OperandSlot, &Operand)) {
        self.kind.visit_operands(visit);
    }

    /// Mutable counterpart to [`Self::visit_operands`].
    pub fn visit_operands_mut(&mut self, visit: impl FnMut(OperandSlot, &mut Operand)) {
        self.kind.visit_operands_mut(visit);
    }

    /// Replace the value at one concrete operand slot when the slot still
    /// holds the value an analysis saw. Returning `false` makes stale rewrite
    /// sites explicit instead of mutating an unrelated operand after an IR
    /// change.
    #[must_use]
    pub fn replace_operand_at(
        &mut self,
        slot: OperandSlot,
        expected: ValueId,
        replacement: ValueId,
    ) -> bool {
        let mut replaced = false;
        self.visit_operands_mut(|candidate, operand| {
            if candidate == slot && operand.value == expected {
                operand.value = replacement;
                replaced = true;
            }
        });
        replaced
    }
}

/// Derived semantic effects for a value-producing SIR operation.
///
/// Effects live on operation kinds, not on [`SemOp`], so rewrites can clone or
/// synthesize operations without a second source of truth. The small bit set
/// is a sound motion/CSE barrier without committing SIR to memory SSA.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub struct EffectSet(u8);

impl EffectSet {
    /// No observable effect or trap edge.
    pub const PURE: Self = Self(0);
    /// The operation can transfer control to a language-visible trap.
    pub const MAY_TRAP: Self = Self(1 << 0);
    /// An observable operation that is also a full optimization barrier.
    pub const IMPURE: Self = Self(Self::MAY_TRAP.0 | (1 << 1));

    #[must_use]
    pub const fn contains(self, effect: Self) -> bool {
        self.0 & effect.0 == effect.0
    }

    #[must_use]
    pub const fn is_pure(self) -> bool {
        self.0 == Self::PURE.0
    }

    #[must_use]
    pub const fn may_trap(self) -> bool {
        self.contains(Self::MAY_TRAP)
    }
}

/// Check the recursive semantic dependencies used by a collection's value recipes.
/// This carries no target layout and adds no parallel value descriptor table.
///
/// # Errors
/// Refuses missing facts and missing nominal ownership recipes.
pub fn collection_value_dependencies(
    collection: &ResolvedTy,
    facts: &crate::ownership::TypeFactTable,
    aggregates: &[SemAggregateShape],
    variants: &[SemVariantShape],
    resources: &BTreeMap<ResolvedTy, crate::ResourceRelease>,
) -> Result<(), String> {
    let (_, arguments) = hew_types::runtime_call::collection_type_arguments(collection)
        .ok_or_else(|| "collection value requires a canonical collection identity".to_string())?;
    let mut pending = arguments.to_vec();
    let mut seen = std::collections::BTreeSet::new();
    while let Some(ty) = pending.pop() {
        if !seen.insert(ty.clone()) {
            continue;
        }
        let fact = facts
            .get(&hew_types::TypeInstanceKey(ty.clone()))
            .ok_or_else(|| {
                format!(
                    "collection component `{}` has no concrete type facts",
                    ty.user_facing()
                )
            })?;
        // A bit-copyable component or raw handle owns no fields, so there
        // is nothing to describe. This covers the fixed-width compiler
        // carriers (`NodeId`, `Location`) whose source fields are not
        // constructible and so have no aggregate shape.
        if matches!(
            fact.class,
            hew_types::ValueClass::BitCopy | hew_types::ValueClass::AffineHandle
        ) {
            continue;
        }
        // Collections can own affine components. The selected operation's
        // copy/borrow/move contract determines whether a copy is required;
        // merely storing a component does not require one.
        if resources.contains_key(&ty) {
            // An opaque owner's exact release recipe replaces structural fields.
            continue;
        }
        if matches!(
            &ty,
            ResolvedTy::Named {
                head: hew_types::TypeHead::Actor(_),
                ..
            }
        ) || matches!(&ty, ResolvedTy::Named { head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::ActorFn), args, .. } if args.len() == 2)
            || ty.is_builtin(hew_types::BuiltinType::Children)
            || ty.is_builtin(hew_types::BuiltinType::StartKeys)
        {
            // An actor handle's type arguments are the actor declaration's own,
            // an anonymous actor's are its protocol, and a set's is its
            // member declaration. None is an embedded value.
            // The handle's checked copy recipe is complete on its own.
            continue;
        }
        if crate::is_identity_carrier(&ty) {
            // A node identity or location is fixed-width words
            // with no owned fields: a bit copy is its complete recipe.
            continue;
        }
        if matches!(&ty, ResolvedTy::Named { head: hew_types::TypeHead::Builtin(kind), .. }
            if kind.is_encoding_value())
        {
            // A managed encoding value carries its own copy and release
            // recipes from the runtime; §1.1 classes it `CowValue`/`DeepCopy`
            // whatever it holds. It has no structural field partition to
            // describe, and asking for one refused every collection of them.
            continue;
        }
        if let Some((_, arguments)) = hew_types::runtime_call::collection_type_arguments(&ty) {
            pending.extend_from_slice(arguments);
            continue;
        } else if let Some(payload) = hew_types::runtime_call::shared_handle_payload(&ty) {
            // A shared handle carries its retain and release from the runtime,
            // the way an encoding value does. The allocation's payload is the
            // nested value that still needs describing.
            pending.push(payload.clone());
            continue;
        } else if let ResolvedTy::Named { .. } = &ty {
            if let Some(shape) = aggregates.iter().find(|shape| shape.aggregate_ty == ty) {
                pending.extend(shape.fields.iter().map(|field| field.ty.clone()));
            } else if let Some(shape) = variants.iter().find(|shape| shape.enum_ty == ty) {
                pending.extend(
                    shape
                        .variants
                        .iter()
                        .flat_map(|variant| &variant.fields)
                        .map(|field| field.ty.clone()),
                );
            } else {
                return Err(format!(
                    "collection component `{}` has no exact semantic shape",
                    ty.user_facing()
                ));
            }
            continue;
        }
        hew_types::push_type_components(&ty, &mut pending);
    }
    Ok(())
}

/// A value result is defined at the call and must be forwarded on its normal
/// edge to a continuation block argument. It is never available for another
/// operation in the terminated block.
#[derive(Debug, Clone, PartialEq)]
pub enum CallResult {
    Unit,
    /// The checked result is uninhabited; there is no normal continuation.
    Never,
    Value(ValueDef),
}

/// Whether a call has an explicit fault-cleanup CFG successor.
///
/// The verifier checks applicability against the callable's failure domain.
/// This edge carries a Hew status/fault result, never a host unwind.
#[derive(Debug, Clone, PartialEq)]
pub enum CallUnwind {
    NotApplicable,
    Cleanup(Edge),
}

/// One exact checked-arithmetic failure successor.
#[derive(Debug, Clone, PartialEq)]
pub struct CheckedFailure {
    pub kind: TrapKind,
    pub edge: Edge,
}

/// Value-producing, non-suspending operations. Suspension and control flow
/// belong in terminators.
#[derive(Debug, Clone, PartialEq)]
pub enum SemOpKind {
    /// Transfer a nullary owning callable into a lazy generator.
    GeneratorMake {
        closure: ClosureId,
        callable: Operand,
    },
    /// Create one bounded element pipe: results are its owned `Stream<T>` and
    /// `Sink<T>` halves. Each half releases independently; unconsumed
    /// elements are destroyed by whichever half closes last.
    StreamPipe {
        capacity: u32,
    },
    /// Begin a lexical task lifetime with explicit cancellation ancestry.
    TaskScopeEnter {
        scope: crate::TaskScopeId,
        parent: Option<crate::TaskScopeId>,
        duration: Option<Operand>,
    },
    /// Release a scope after its checked drain has completed.
    TaskScopeClose {
        scope: crate::TaskScopeId,
    },
    /// Transfer a nullary once callable into a scope-owned child.
    TaskSpawn {
        scope: crate::TaskScopeId,
        callable: Operand,
    },
    /// Start a call whose argument storage is retained by its select scope.
    TaskInvoke {
        scope: crate::TaskScopeId,
        callee: InvocationCallee,
        args: Vec<BoundaryOperand>,
        signature: SemSignature,
    },
    /// Reserve the exact free places for an action, without borrowing them.
    RegisterDefer {
        defer: DeferId,
        scope: DeferScopeId,
        dependencies: Vec<PlaceId>,
    },
    /// Create a callable value for an exact demanded function, with no captures.
    FunctionMake {
        callable: CallableId,
    },
    /// Consume the ordered capture operands into one owned environment.
    ClosureMake {
        closure: ClosureId,
        fields: Vec<Operand>,
    },
    /// Erase one owned concrete value into a trait object.
    ///
    /// The operand transfers into the object; the result owns the erased
    /// value and releases it through the table's drop slot.
    DynMake {
        vtable: SemVtableId,
        value: Operand,
    },
    /// Transfer a generator while weakening only its output callable capabilities.
    GeneratorCoerce {
        source: Operand,
    },
    /// Transfer a callable while weakening only its proved capabilities.
    CallableCoerce {
        source: Operand,
        specialization: Option<crate::CallableSpecializationId>,
    },
    /// Borrow a projected field, retaining its explicit owner dependency.
    /// Its sole dependency is the declared place; the place origin supplies
    /// the owner instead of a redundant value operand.
    LoadBorrow {
        place: PlaceId,
    },
    /// An integer constant carrying its exact mathematical value (D421).
    /// The concrete width is the result type; physical lowering derives the
    /// destination-width bit pattern.
    ConstInteger(i128),
    ConstBool(bool),
    /// Address of a checked one-way runtime ingress adapter.
    ActorIngressAdapter(crate::ActorIngressAdapter),
    /// Construct a semantic tuple value from its ordered elements.
    ///
    /// This is deliberately an aggregate-value operation: it says nothing
    /// about field offsets, padding, allocation, or storage. Raw MIR decides
    /// whether the resulting value can remain virtual or must be materialized.
    TupleMake {
        elements: Vec<Operand>,
    },
    /// Observe one semantic element of a tuple value.
    ///
    /// `index` is a target-independent semantic position, not a byte offset
    /// or representation tag. The verifier proves that it is in bounds for
    /// the tuple type and that the result has the selected element type.
    TupleGet {
        tuple: Operand,
        index: u32,
    },
    /// Construct one owned semantic aggregate by consuming every ordered
    /// field operand. The shape carries no layout or storage decision.
    AggregateMake {
        shape: AggregateShapeRef,
        fields: Vec<Operand>,
    },
    /// Construct a fixed array by consuming exactly N element operands.
    /// No allocation or per-element layout is attached at this stage.
    ArrayMake {
        fields: Vec<Operand>,
    },
    /// Construct a nonempty fixed array from one evaluated seed. Consumes the
    /// seed; lengths greater than one require its semantic copy capability.
    ArrayRepeat {
        value: Operand,
    },
    /// Read one aggregate field and produce an independent logical copy.
    AggregateProjectCopy {
        shape: AggregateShapeRef,
        aggregate: Operand,
        field: u32,
    },
    /// Borrow one owning aggregate field. The guaranteed result depends on
    /// the aggregate until `end_borrow`; it cannot escape as an owned value.
    AggregateProjectBorrow {
        shape: AggregateShapeRef,
        aggregate: Operand,
        field: u32,
    },
    /// Construct one enum value by consuming every ordered field of the exact
    /// declaration-order variant. The descriptor carries no physical tag or
    /// payload layout.
    VariantMake {
        shape: VariantShapeId,
        variant: u32,
        fields: Vec<Operand>,
    },
    /// Test whether one enum value holds the exact declaration-order variant.
    /// The operand is only read, so a failed match candidate leaves it live.
    VariantIs {
        shape: VariantShapeId,
        variant: u32,
        source: Operand,
    },
    /// Read one payload field of the tested variant and produce an
    /// independent logical copy. A runtime tag other than `variant` is corrupt
    /// representation and terminates the process.
    VariantProjectCopy {
        shape: VariantShapeId,
        variant: u32,
        source: Operand,
        field: u32,
    },
    /// Borrow one owning payload field of the tested variant. The guaranteed
    /// result depends on the enum until `end_borrow`; it cannot escape as an
    /// owned value.
    VariantProjectBorrow {
        shape: VariantShapeId,
        variant: u32,
        source: Operand,
        field: u32,
    },
    /// Consume one enum whose tag was tested and transfer every payload field
    /// of that variant, one result per field, each of which must be consumed
    /// on every path.
    VariantDestructure {
        shape: VariantShapeId,
        variant: u32,
        source: Operand,
    },
    Unary {
        op: hew_parser::ast::UnaryOp,
        value: Operand,
    },
    Binary {
        op: hew_parser::ast::BinaryOp,
        lhs: Operand,
        rhs: Operand,
    },
    Cast {
        value: Operand,
        to: ResolvedTy,
    },
    // --- P1 literal producers (matrix Legend `const.{f,char,unit,duration,str,bytes}`)
    /// Literal value represented at host f64 precision; the exact result type
    /// selects f32 or f64 rounding at physical materialization.
    ConstFloat(f64),
    ConstChar(char),
    ConstUnit,
    /// Nanoseconds, the representation `duration` already carries.
    ConstDuration(i64),
    /// A `string` literal, interned in [`SemModule::string_literals`]. The
    /// result is `Owned`: the constant pool hands out a retained value.
    ConstStr(StringLiteralId),
    /// A `bytes` literal, interned in [`SemModule::bytes_literals`].
    ConstBytes(BytesLiteralId),

    // --- §1.3 ownership operations
    /// `copy_value %v` - a new obligation over the same value. Legal only when
    /// the type's clone kind is not `None` (rule 6b).
    CopyValue {
        source: Operand,
    },
    /// `dyn.clone %v` - the source's `.clone()` of a shared trait object. The
    /// result owns a new box holding the payload's Clone, run here; it never
    /// shares the source's payload the way `copy_value` does.
    DynClone {
        source: Operand,
    },
    /// `destroy_value %v` - consumes the obligation. Illegal on a `Linear`
    /// value except within verified trap-only cleanup (rule 6d). Cancellation
    /// does not forgive the consuming obligation.
    DestroyValue {
        value: Operand,
    },
    /// `abandon %v` - the explicit `abandon(value)` builtin. Consumes the
    /// obligation by the value's implicit release, which runs a linear
    /// value's abandonment action; legal on a `Linear` value on every path.
    Abandon {
        value: Operand,
    },
    /// `begin_borrow %v` - produces a `Guaranteed` value; the owner is not
    /// consumed inside the region.
    BeginBorrow {
        owner: Operand,
    },
    /// `end_borrow %b` - ends the region on this path.
    EndBorrow {
        borrow: Operand,
    },
    /// `move %v` - one obligation in, one out.
    Move {
        source: Operand,
    },
    /// `fork %v` - one obligation in, one unique obligation out. A fork of a
    /// `BitCopy`, `View` or `PersistentShare` value is `E_SIR_ICE`.
    Fork {
        source: Operand,
    },
    /// `destructure %agg` - consumes the aggregate and produces one result per
    /// field, each of which must be consumed on every path.
    Destructure {
        shape: AggregateShapeRef,
        aggregate: Operand,
    },

    /// Begin the normal return cleanup of the checked consuming receiver.
    /// Representation cleanup still releases only live contents; transfers
    /// and other linear owners retain their obligations.
    FinishLinearReceiver,
    // --- §1.3 place operations
    /// `alloc_place T` - definite initialization is tracked from here (rule 4).
    AllocPlace {
        place: PlaceId,
    },
    /// `load.copy %p` - retain out; the place stays initialized.
    LoadCopy {
        place: PlaceId,
    },
    /// `load.take %p` - the place becomes uninitialized.
    LoadTake {
        place: PlaceId,
    },
    /// `store.init %p, %v` - the place becomes initialized.
    StoreInit {
        place: PlaceId,
        value: Operand,
    },
    /// `store.assign %p, %v` - replace the old value, then initialize the place.
    /// Aggregate projections destroy only their still-initialized contents,
    /// so assignment also restores a field taken on some or all incoming paths.
    StoreAssign {
        place: PlaceId,
        value: Operand,
    },
    /// `end_lifetime %p` - destroys the contents; the place is uninitialized.
    EndLifetime {
        place: PlaceId,
    },
}

impl SemOpKind {
    /// Operations whose owned result can allocate or acquire managed backing
    /// storage. They require a checked control boundary before publication.
    ///
    /// A direct variant, like an aggregate, stores its fields inline: moving an
    /// owned field into it keeps the same backing identities, so it allocates
    /// and acquires nothing. Only an indirect variant boxes its payload.
    #[must_use]
    pub fn is_managed_materialization(&self, variant_shapes: &[SemVariantShape]) -> bool {
        match self {
            Self::VariantMake { shape, .. } => variant_shapes
                .get(shape.0 as usize)
                .is_none_or(|shape| shape.is_indirect),
            _ => self.acquires_managed_storage(),
        }
    }

    const fn acquires_managed_storage(&self) -> bool {
        matches!(
            self,
            Self::ConstStr(_)
                | Self::ConstBytes(_)
                | Self::CopyValue { .. }
                | Self::DynClone { .. }
                | Self::LoadCopy { .. }
                | Self::TupleGet { .. }
                | Self::AggregateProjectCopy { .. }
                | Self::VariantProjectCopy { .. }
                | Self::ClosureMake { .. }
                | Self::DynMake { .. }
                | Self::ArrayRepeat { .. }
                | Self::ArrayMake { .. }
                | Self::GeneratorMake { .. }
                | Self::TaskSpawn { .. }
                | Self::TaskInvoke { .. }
        )
    }
    /// Visit operands in their deterministic source order.
    ///
    /// The one structural operand traversal, so a new `SemOpKind` chooses its
    /// operand order once rather than in every analysis and rewrite.
    ///
    /// # Panics
    ///
    /// Panics only when an operation carries more operands than the
    /// module-local `u32` operand-slot range can represent.
    pub fn visit_operands(&self, mut visit: impl FnMut(OperandSlot, &Operand)) {
        match self {
            Self::TaskInvoke { callee, args, .. } => {
                if let Some(receiver) = callee.receiver() {
                    visit(OperandSlot(0), &receiver.operand);
                }
                for (index, argument) in args.iter().enumerate() {
                    visit(
                        OperandSlot(
                            u32::try_from(index + 1).expect("call operand count exceeds u32"),
                        ),
                        &argument.operand,
                    );
                }
            }
            Self::TaskScopeEnter { duration, .. } => {
                if let Some(duration) = duration {
                    visit(OperandSlot(0), duration);
                }
            }
            Self::FinishLinearReceiver
            | Self::TaskScopeClose { .. }
            | Self::RegisterDefer { .. }
            | Self::FunctionMake { .. }
            | Self::StreamPipe { .. }
            | Self::ConstInteger(_)
            | Self::ActorIngressAdapter(_)
            | Self::ConstBool(_)
            | Self::ConstFloat(_)
            | Self::ConstChar(_)
            | Self::ConstUnit
            | Self::ConstDuration(_)
            | Self::ConstStr(_)
            | Self::ConstBytes(_)
            | Self::AllocPlace { .. }
            | Self::LoadCopy { .. }
            | Self::LoadBorrow { .. }
            | Self::LoadTake { .. }
            | Self::EndLifetime { .. } => {}
            Self::TupleMake { elements } => {
                for (index, element) in elements.iter().enumerate() {
                    visit(
                        OperandSlot(
                            u32::try_from(index).expect("SIR operation operand count exceeds u32"),
                        ),
                        element,
                    );
                }
            }
            Self::TupleGet { tuple, .. } => visit(OperandSlot(0), tuple),
            Self::AggregateMake { fields, .. }
            | Self::ArrayMake { fields }
            | Self::VariantMake { fields, .. }
            | Self::ClosureMake { fields, .. } => {
                for (index, field) in fields.iter().enumerate() {
                    visit(
                        OperandSlot(
                            u32::try_from(index).expect("SIR operation operand count exceeds u32"),
                        ),
                        field,
                    );
                }
            }
            Self::AggregateProjectCopy { aggregate, .. }
            | Self::AggregateProjectBorrow { aggregate, .. } => visit(OperandSlot(0), aggregate),
            Self::VariantIs { source, .. }
            | Self::VariantProjectCopy { source, .. }
            | Self::VariantProjectBorrow { source, .. }
            | Self::VariantDestructure { source, .. } => visit(OperandSlot(0), source),
            Self::Unary { value, .. } | Self::Cast { value, .. } => {
                visit(OperandSlot(0), value);
            }
            Self::Binary { lhs, rhs, .. } => {
                visit(OperandSlot(0), lhs);
                visit(OperandSlot(1), rhs);
            }
            Self::GeneratorMake {
                callable: value, ..
            }
            | Self::TaskSpawn {
                callable: value, ..
            }
            | Self::GeneratorCoerce { source: value }
            | Self::CallableCoerce { source: value, .. }
            | Self::DynMake { value, .. }
            | Self::CopyValue { source: value }
            | Self::DynClone { source: value }
            | Self::Move { source: value }
            | Self::Fork { source: value }
            | Self::DestroyValue { value }
            | Self::Abandon { value }
            | Self::ArrayRepeat { value }
            | Self::BeginBorrow { owner: value }
            | Self::EndBorrow { borrow: value }
            | Self::Destructure {
                aggregate: value, ..
            }
            | Self::StoreInit { value, .. }
            | Self::StoreAssign { value, .. } => visit(OperandSlot(0), value),
        }
    }

    /// Mutable counterpart to [`Self::visit_operands`].
    ///
    /// # Panics
    ///
    /// Panics only when an operation carries more operands than the
    /// module-local `u32` operand-slot range can represent.
    pub fn visit_operands_mut(&mut self, mut visit: impl FnMut(OperandSlot, &mut Operand)) {
        match self {
            Self::TaskInvoke { callee, args, .. } => {
                if let Some(receiver) = callee.receiver_mut() {
                    visit(OperandSlot(0), &mut receiver.operand);
                }
                for (index, argument) in args.iter_mut().enumerate() {
                    visit(
                        OperandSlot(
                            u32::try_from(index + 1).expect("call operand count exceeds u32"),
                        ),
                        &mut argument.operand,
                    );
                }
            }
            Self::TaskScopeEnter { duration, .. } => {
                if let Some(duration) = duration {
                    visit(OperandSlot(0), duration);
                }
            }
            Self::FinishLinearReceiver
            | Self::TaskScopeClose { .. }
            | Self::RegisterDefer { .. }
            | Self::FunctionMake { .. }
            | Self::StreamPipe { .. }
            | Self::ConstInteger(_)
            | Self::ActorIngressAdapter(_)
            | Self::ConstBool(_)
            | Self::ConstFloat(_)
            | Self::ConstChar(_)
            | Self::ConstUnit
            | Self::ConstDuration(_)
            | Self::ConstStr(_)
            | Self::ConstBytes(_)
            | Self::AllocPlace { .. }
            | Self::LoadCopy { .. }
            | Self::LoadBorrow { .. }
            | Self::LoadTake { .. }
            | Self::EndLifetime { .. } => {}
            Self::TupleMake { elements } => {
                for (index, element) in elements.iter_mut().enumerate() {
                    visit(
                        OperandSlot(
                            u32::try_from(index).expect("SIR operation operand count exceeds u32"),
                        ),
                        element,
                    );
                }
            }
            Self::TupleGet { tuple, .. } => visit(OperandSlot(0), tuple),
            Self::AggregateMake { fields, .. }
            | Self::ArrayMake { fields }
            | Self::VariantMake { fields, .. }
            | Self::ClosureMake { fields, .. } => {
                for (index, field) in fields.iter_mut().enumerate() {
                    visit(
                        OperandSlot(
                            u32::try_from(index).expect("SIR operation operand count exceeds u32"),
                        ),
                        field,
                    );
                }
            }
            Self::AggregateProjectCopy { aggregate, .. }
            | Self::AggregateProjectBorrow { aggregate, .. } => visit(OperandSlot(0), aggregate),
            Self::VariantIs { source, .. }
            | Self::VariantProjectCopy { source, .. }
            | Self::VariantProjectBorrow { source, .. }
            | Self::VariantDestructure { source, .. } => visit(OperandSlot(0), source),
            Self::Unary { value, .. } | Self::Cast { value, .. } => {
                visit(OperandSlot(0), value);
            }
            Self::Binary { lhs, rhs, .. } => {
                visit(OperandSlot(0), lhs);
                visit(OperandSlot(1), rhs);
            }
            Self::GeneratorMake {
                callable: value, ..
            }
            | Self::TaskSpawn {
                callable: value, ..
            }
            | Self::GeneratorCoerce { source: value }
            | Self::CallableCoerce { source: value, .. }
            | Self::DynMake { value, .. }
            | Self::CopyValue { source: value }
            | Self::DynClone { source: value }
            | Self::Move { source: value }
            | Self::Fork { source: value }
            | Self::DestroyValue { value }
            | Self::Abandon { value }
            | Self::ArrayRepeat { value }
            | Self::BeginBorrow { owner: value }
            | Self::EndBorrow { borrow: value }
            | Self::Destructure {
                aggregate: value, ..
            }
            | Self::StoreInit { value, .. }
            | Self::StoreAssign { value, .. } => visit(OperandSlot(0), value),
        }
    }

    /// Visit the declared storage locations directly addressed by this operation.
    pub fn visit_places(&self, mut visit: impl FnMut(PlaceId)) {
        match self {
            Self::RegisterDefer { dependencies, .. } => {
                dependencies.iter().copied().for_each(visit);
            }
            Self::AllocPlace { place }
            | Self::LoadCopy { place }
            | Self::LoadTake { place }
            | Self::LoadBorrow { place }
            | Self::StoreInit { place, .. }
            | Self::StoreAssign { place, .. }
            | Self::EndLifetime { place } => visit(*place),
            Self::FinishLinearReceiver
            | Self::TaskScopeEnter { .. }
            | Self::TaskScopeClose { .. }
            | Self::TaskSpawn { .. }
            | Self::TaskInvoke { .. }
            | Self::GeneratorMake { .. }
            | Self::StreamPipe { .. }
            | Self::FunctionMake { .. }
            | Self::ClosureMake { .. }
            | Self::GeneratorCoerce { .. }
            | Self::CallableCoerce { .. }
            | Self::DynMake { .. }
            | Self::ConstInteger(..)
            | Self::ActorIngressAdapter(_)
            | Self::ConstBool(..)
            | Self::TupleMake { .. }
            | Self::TupleGet { .. }
            | Self::AggregateMake { .. }
            | Self::ArrayMake { .. }
            | Self::ArrayRepeat { .. }
            | Self::AggregateProjectCopy { .. }
            | Self::AggregateProjectBorrow { .. }
            | Self::VariantMake { .. }
            | Self::VariantIs { .. }
            | Self::VariantProjectCopy { .. }
            | Self::VariantProjectBorrow { .. }
            | Self::VariantDestructure { .. }
            | Self::Unary { .. }
            | Self::Binary { .. }
            | Self::Cast { .. }
            | Self::ConstFloat(..)
            | Self::ConstChar(..)
            | Self::ConstUnit
            | Self::ConstDuration(..)
            | Self::ConstStr(..)
            | Self::ConstBytes(..)
            | Self::CopyValue { .. }
            | Self::DynClone { .. }
            | Self::DestroyValue { .. }
            | Self::Abandon { .. }
            | Self::BeginBorrow { .. }
            | Self::EndBorrow { .. }
            | Self::Move { .. }
            | Self::Fork { .. }
            | Self::Destructure { .. } => {}
        }
    }

    /// Immediate lifetime dependency of the operation's guaranteed result.
    /// Projection chains preserve each parent rather than guessing an owner
    /// from the result's type or its eventual runtime consumer.
    #[must_use]
    pub const fn borrow_parent(&self) -> Option<PlaceBase> {
        match self {
            Self::BeginBorrow { owner } => Some(PlaceBase::Value(owner.value)),
            Self::LoadBorrow { place } => Some(PlaceBase::Place(*place)),
            Self::AggregateProjectBorrow { aggregate, .. }
            | Self::VariantProjectBorrow {
                source: aggregate, ..
            } => Some(PlaceBase::Value(aggregate.value)),
            _ => None,
        }
    }

    /// Return the operation's conservative semantic effect classification.
    #[must_use]
    pub const fn effects(&self) -> EffectSet {
        match self {
            Self::Unary {
                op: hew_parser::ast::UnaryOp::RawDeref,
                ..
            } => EffectSet::MAY_TRAP,
            // Ownership operations are optimization barriers, not pure
            // values: two `copy_value`s of one value are two retains and must
            // never be common-subexpression-eliminated into one, and a
            // `destroy_value` or a place write is observable.
            Self::FinishLinearReceiver
            | Self::TaskScopeEnter { .. }
            | Self::TaskScopeClose { .. }
            | Self::RegisterDefer { .. }
            | Self::TaskSpawn { .. }
            | Self::TaskInvoke { .. }
            | Self::GeneratorMake { .. }
            | Self::StreamPipe { .. }
            | Self::ClosureMake { .. }
            | Self::GeneratorCoerce { .. }
            | Self::CallableCoerce { .. }
            | Self::DynMake { .. }
            | Self::CopyValue { .. }
            | Self::DynClone { .. }
            | Self::DestroyValue { .. }
            | Self::Abandon { .. }
            | Self::BeginBorrow { .. }
            | Self::EndBorrow { .. }
            | Self::Move { .. }
            | Self::Fork { .. }
            | Self::AggregateMake { .. }
            | Self::ArrayMake { .. }
            | Self::ArrayRepeat { .. }
            | Self::VariantMake { .. }
            | Self::AggregateProjectCopy { .. }
            | Self::AggregateProjectBorrow { .. }
            | Self::VariantProjectCopy { .. }
            | Self::VariantProjectBorrow { .. }
            | Self::VariantDestructure { .. }
            | Self::Destructure { .. }
            | Self::AllocPlace { .. }
            | Self::LoadCopy { .. }
            | Self::LoadBorrow { .. }
            | Self::LoadTake { .. }
            | Self::StoreInit { .. }
            | Self::StoreAssign { .. }
            | Self::EndLifetime { .. } => EffectSet::IMPURE,
            Self::FunctionMake { .. }
            | Self::ConstInteger(_)
            | Self::ActorIngressAdapter(_)
            | Self::ConstBool(_)
            | Self::ConstFloat(_)
            | Self::ConstChar(_)
            | Self::ConstUnit
            | Self::ConstDuration(_)
            | Self::ConstStr(_)
            | Self::ConstBytes(_)
            | Self::TupleMake { .. }
            | Self::TupleGet { .. }
            | Self::VariantIs { .. }
            | Self::Unary { .. }
            | Self::Binary { .. }
            | Self::Cast { .. } => EffectSet::PURE,
        }
    }

    /// Whether this operation moves or discharges an ownership obligation.
    ///
    /// A CFG rewrite that discards a block containing one would drop or
    /// duplicate an obligation, which is what the discard-safety check refuses.
    #[must_use]
    pub const fn transfers_obligation(&self) -> bool {
        matches!(
            self,
            Self::FinishLinearReceiver
                | Self::TaskScopeEnter { .. }
                | Self::TaskScopeClose { .. }
                | Self::RegisterDefer { .. }
                | Self::TaskSpawn { .. }
                | Self::TaskInvoke { .. }
                | Self::GeneratorMake { .. }
                | Self::StreamPipe { .. }
                | Self::ClosureMake { .. }
                | Self::GeneratorCoerce { .. }
                | Self::CallableCoerce { .. }
                | Self::DynMake { .. }
                | Self::DestroyValue { .. }
                | Self::Abandon { .. }
                | Self::Move { .. }
                | Self::Fork { .. }
                | Self::AggregateMake { .. }
                | Self::ArrayMake { .. }
                | Self::ArrayRepeat { .. }
                | Self::VariantMake { .. }
                | Self::VariantDestructure { .. }
                | Self::Destructure { .. }
                | Self::LoadTake { .. }
                | Self::StoreInit { .. }
                | Self::StoreAssign { .. }
                | Self::EndLifetime { .. }
        )
    }
}

/// Semantic control-flow terminator.
///
/// It carries no `SiteId`: one terminator can have several source causes (a
/// synthesized short-circuit edge plus a branch), and a single site would
/// misattribute it. Attribution for it should use the multi-origin
/// [`Provenance`] model.
#[derive(Debug, Clone, PartialEq)]
pub enum SemTerminator {
    /// Acquire managed storage before publishing results or consuming inputs.
    /// The operation takes effect only on `normal`; refused acquisition leaves
    /// every input and place unchanged for the explicit failure cleanup.
    Materialize {
        operation: Box<SemOp>,
        normal: Edge,
        failure: Edge,
    },
    /// Park the optional active fault for a bounded cleanup body. `defer`
    /// names the source action it runs, which entry pops from the pending
    /// actions, or none for a compiler-made body such as a receiver handback.
    EnterDefer {
        defer: Option<DeferId>,
        park: FaultParkId,
        body: Edge,
    },
    /// Combine owned faults after body-local cleanup, then continue the drain.
    FinishDefer {
        defer: Option<DeferId>,
        park: FaultParkId,
        next: Edge,
    },
    /// Refine optional fault presence; only the normal edge may resume success.
    CleanupDispatch {
        normal: Edge,
        fault: Edge,
    },
    /// Admit recovery after lexical cleanup, consuming the fault into its
    /// checked source enum only when enclosing cancellation permits it.
    RecoverFault {
        result: ValueDef,
        deadline_variant: u32,
        fault_variant: u32,
        normal: Edge,
        unwind: Edge,
    },
    /// Materialize the original checked failure before any effectful cleanup.
    CheckedRaiseFault {
        kind: TrapKind,
        cleanup: Edge,
    },
    Return {
        value: Option<BoundaryOperand>,
    },
    Goto(Edge),
    Branch {
        condition: Operand,
        then_target: Edge,
        else_target: Edge,
    },
    /// Consume one enum and transfer all active payload fields through the
    /// edge for its exact declaration-order variant.
    ///
    /// The arms must cover the descriptor exactly once. A runtime tag outside
    /// that closed set is corrupt representation and terminates the process;
    /// it is not a language-visible trap or unwind edge.
    SwitchVariant {
        id: OpId,
        shape: VariantShapeId,
        scrutinee: Operand,
        arms: Vec<SemVariantArm>,
    },
    /// Checked integer arithmetic with explicit normal and failure control.
    ///
    /// `result` exists only on the normal edge. Each failure edge must clean
    /// up live owners before reaching a matching [`SemTerminator::Trap`].
    CheckedBinary {
        id: OpId,
        op: hew_parser::ast::BinaryOp,
        lhs: Operand,
        rhs: Operand,
        result: ValueDef,
        normal: Edge,
        failures: Vec<CheckedFailure>,
    },
    /// A resolved ordinary Hew direct call with explicit normal and unwind
    /// control flow. The normal edge is absent exactly for a Never result.
    Call {
        id: OpId,
        callee: CallableId,
        args: Vec<BoundaryOperand>,
        result: CallResult,
        normal: Option<Edge>,
        unwind: CallUnwind,
        /// The `var self` receiver a failing callee hands back, defined only
        /// on the unwind edge. Present exactly when the callee's fault exits
        /// return their receiver instead of releasing it.
        handback: Option<ValueDef>,
    },
    /// Invoke an evaluated callable value through its exact semantic signature.
    /// The callee is the first boundary operand, followed by source arguments.
    /// Its boundary distinguishes read, exclusive and consuming invocation.
    /// The normal edge is absent exactly for a Never result.
    IndirectCall {
        id: OpId,
        targets: crate::CallableTargets,
        specialization: Option<crate::CallableSpecializationId>,
        callee: BoundaryOperand,
        signature: SemSignature,
        args: Vec<BoundaryOperand>,
        result: CallResult,
        normal: Option<Edge>,
        unwind: CallUnwind,
    },
    /// Dispatch one trait method through an erased receiver's vtable slot.
    ///
    /// The receiver occupies boundary operand slot zero, followed by the
    /// source arguments. `slot` is the checker's index; no stage recomputes
    /// it. `method` is the trait method declaration the checker resolved the
    /// call to; every table's `slot` must publish that same declaration. The
    /// normal edge is absent exactly for a Never result.
    DynCall {
        id: OpId,
        receiver: BoundaryOperand,
        slot: u32,
        method: hew_types::DefId,
        effect: hew_types::check::SlotEffect,
        signature: SemSignature,
        args: Vec<BoundaryOperand>,
        result: CallResult,
        normal: Option<Edge>,
        unwind: CallUnwind,
    },
    /// Execute the exact checker-selected value method from the module's
    /// capability table. Arguments borrow values; the scalar result exists
    /// only on the normal edge. The cleanup edge owns a propagated fault.
    ValueCall {
        id: OpId,
        ty: ResolvedTy,
        capability: hew_types::ValueCapability,
        args: Vec<BoundaryOperand>,
        result: CallResult,
        normal: Edge,
        unwind: CallUnwind,
    },
    /// A call to a runtime symbol family. Per-operand ownership comes from the
    /// family's FFI ownership row, never from the symbol spelling.
    ActorCall {
        id: OpId,
        operation: crate::ActorOperation,
        args: Vec<BoundaryOperand>,
        result: CallResult,
        normal: Edge,
        unwind: CallUnwind,
    },
    /// Execute the checked wire schema using borrowed input. The complete
    /// owned result exists only on success; logical failure enters cleanup.
    WireCodec {
        id: OpId,
        codec: hew_types::Codec,
        plan: std::sync::Arc<crate::SemWirePlans>,
        decode_result: Option<crate::SemWireDecodeResult>,
        args: Vec<BoundaryOperand>,
        result: CallResult,
        normal: Edge,
        unwind: CallUnwind,
    },
    RtCall {
        id: OpId,
        family: hew_types::RuntimeCallFamily,
        args: Vec<BoundaryOperand>,
        result: CallResult,
        normal: Edge,
        unwind: CallUnwind,
    },
    /// A call to a declared C-ABI symbol. Per-operand ownership comes from the
    /// `extern` declaration carried in `signature`, never from the spelling of
    /// the symbol. A C call cannot raise a Hew fault. `unwind` is the
    /// `HeapExceeded` cleanup taken when a bounded actor cannot charge the
    /// string, bytes or collection storage the result owns, and
    /// [`CallUnwind::NotApplicable`] for a result that owns none.
    ExternCall {
        id: OpId,
        signature: Box<crate::ExternSignature>,
        args: Vec<BoundaryOperand>,
        result: CallResult,
        normal: Edge,
        unwind: CallUnwind,
    },
    /// Copy a borrowed string into an owned logical panic fault, then enter
    /// the explicit cleanup region. There is no result or successful edge.
    /// The message occupies operand slot zero; cleanup arguments follow it.
    Panic {
        message: BoundaryOperand,
        /// Operator, rendered left value and rendered right value, when this
        /// fault came from a compared assertion.
        assertion: Option<[BoundaryOperand; 3]>,
        cleanup: Edge,
    },
    /// A language-visible trap (§1.6). Unlike [`Self::Unreachable`] this is a
    /// reachable endpoint the program can take.
    Trap {
        kind: TrapKind,
    },
    /// A compiler-authored scheduling boundary. Cancellation follows the
    /// current lexical cleanup; polling has no operation-failure edge.
    /// An authored close has private cleanup ancestry and no cancellation exit.
    ///
    /// A function's entry safepoint is also where a call finds its thread's
    /// stack exhausted: the frame leaves through `cancel` with a
    /// `StackOverflow` fault, so the callee's parameters follow the same
    /// cleanup as a cancellation (HEW-SPEC-2026 §2.2).
    Safepoint {
        resume: Edge,
        cancel: Option<Edge>,
    },
    /// A suspension (§1.5).
    ///
    /// Operand slots are flattened deterministically: the inputs in order, then
    /// each resume edge's arguments in resume order, then the cancel edge's
    /// arguments. Successor slots are the resume edges at `0..resumes.len()`
    /// followed by the cancel edge.
    Suspend {
        kind: SuspendKind,
        inputs: Vec<BoundaryOperand>,
        /// Defined only on the first successful resume edge, like a call result.
        result: CallResult,
        /// One edge per outcome: `await` has one, `select` has one per arm,
        /// a deadline form has two, `join` has one.
        resumes: Vec<Edge>,
        /// Always present; its first op is the kind's abandon op.
        cancel: Edge,
        /// Logical operation failure, after abandoning its pending registration.
        unwind: Edge,
    },
    /// Continue unwinding after an invoke cleanup block has discharged its
    /// obligations. A `var self` method hands its receiver, as last written,
    /// back to the caller instead of releasing it.
    ResumeUnwind {
        handback: Option<BoundaryOperand>,
    },
    /// A semantically unreachable CFG endpoint.
    ///
    /// Raw MIR preserves this as its own semantic endpoint, and LLVM lowers it
    /// directly to `unreachable`. It is not a language-visible trap and owns no
    /// cleanup path.
    Unreachable,
}

/// One exact successor of a consuming [`SemTerminator::SwitchVariant`].
#[derive(Debug, Clone, PartialEq)]
pub struct SemVariantArm {
    pub variant: u32,
    pub fields: Vec<ValueDef>,
    pub target: Edge,
}

impl SemTerminator {
    /// The checked operation, for static shape analysis. Execution must still
    /// distinguish its successful ownership transition from refused acquisition.
    #[must_use]
    pub fn materialization(&self) -> Option<&SemOp> {
        match self {
            Self::Materialize { operation, .. } => Some(operation),
            _ => None,
        }
    }
    /// Visit call, return and suspension values together with their total
    /// boundary decisions.
    ///
    /// # Panics
    ///
    /// Panics only when a suspension carries more inputs than the module-local
    /// `u32` operand-slot range can represent.
    pub fn visit_boundary_operands(&self, mut visit: impl FnMut(OperandSlot, &BoundaryOperand)) {
        match self {
            Self::Panic {
                message, assertion, ..
            } => {
                visit(OperandSlot(0), message);
                if let Some(assertion) = assertion {
                    for (index, operand) in assertion.iter().enumerate() {
                        visit(
                            OperandSlot(u32::try_from(index + 1).expect("assertion operand slot")),
                            operand,
                        );
                    }
                }
            }
            Self::Return { value: Some(value) }
            | Self::ResumeUnwind {
                handback: Some(value),
            } => visit(OperandSlot(0), value),
            Self::Call { args, .. }
            | Self::WireCodec { args, .. }
            | Self::RtCall { args, .. }
            | Self::ExternCall { args, .. }
            | Self::ActorCall { args, .. }
            | Self::ValueCall { args, .. } => {
                for (index, argument) in args.iter().enumerate() {
                    visit(
                        OperandSlot(
                            u32::try_from(index).expect("SIR boundary operand count exceeds u32"),
                        ),
                        argument,
                    );
                }
            }
            Self::IndirectCall { callee, args, .. }
            | Self::DynCall {
                receiver: callee,
                args,
                ..
            } => {
                for (index, argument) in std::iter::once(callee).chain(args).enumerate() {
                    visit(
                        OperandSlot(
                            u32::try_from(index).expect("SIR boundary operand count exceeds u32"),
                        ),
                        argument,
                    );
                }
            }
            Self::Suspend { inputs, .. } => {
                for (index, input) in inputs.iter().enumerate() {
                    visit(
                        OperandSlot(
                            u32::try_from(index).expect("SIR boundary operand count exceeds u32"),
                        ),
                        input,
                    );
                }
            }
            Self::Safepoint { .. }
            | Self::EnterDefer { .. }
            | Self::FinishDefer { .. }
            | Self::CheckedRaiseFault { .. }
            | Self::CleanupDispatch { .. }
            | Self::RecoverFault { .. }
            | Self::Return { value: None }
            | Self::Goto(_)
            | Self::Branch { .. }
            | Self::SwitchVariant { .. }
            | Self::CheckedBinary { .. }
            | Self::Materialize { .. }
            | Self::Trap { .. }
            | Self::ResumeUnwind { handback: None }
            | Self::Unreachable => {}
        }
    }

    /// The receiver a failing `var self` callee hands back, defined on this
    /// call's unwind edge.
    #[must_use]
    pub fn call_handback(&self) -> Option<&ValueDef> {
        match self {
            Self::Call { handback, .. } => handback.as_ref(),
            _ => None,
        }
    }

    /// Visit SSA values defined by this terminator.
    #[expect(
        clippy::too_many_lines,
        reason = "Keep the exhaustive terminator vocabulary together"
    )]
    pub fn visit_results<'a>(&'a self, mut visit: impl FnMut(&'a ValueDef)) {
        if let Some(handback) = self.call_handback() {
            visit(handback);
        }
        match self {
            Self::Materialize { operation, .. } => {
                for result in &operation.results {
                    visit(result);
                }
            }
            Self::Call {
                result: CallResult::Value(result),
                ..
            }
            | Self::WireCodec {
                result: CallResult::Value(result),
                ..
            }
            | Self::RtCall {
                result: CallResult::Value(result),
                ..
            }
            | Self::ExternCall {
                result: CallResult::Value(result),
                ..
            }
            | Self::ActorCall {
                result: CallResult::Value(result),
                ..
            }
            | Self::IndirectCall {
                result: CallResult::Value(result),
                ..
            }
            | Self::DynCall {
                result: CallResult::Value(result),
                ..
            }
            | Self::ValueCall {
                result: CallResult::Value(result),
                ..
            }
            | Self::Suspend {
                result: CallResult::Value(result),
                ..
            }
            | Self::CheckedBinary { result, .. }
            | Self::RecoverFault { result, .. } => visit(result),
            Self::SwitchVariant { arms, .. } => {
                for arm in arms {
                    for field in &arm.fields {
                        visit(field);
                    }
                }
            }
            Self::EnterDefer { .. }
            | Self::FinishDefer { .. }
            | Self::CheckedRaiseFault { .. }
            | Self::CleanupDispatch { .. }
            | Self::Return { .. }
            | Self::Goto(_)
            | Self::Branch { .. }
            | Self::Call {
                result: CallResult::Unit | CallResult::Never,
                ..
            }
            | Self::WireCodec {
                result: CallResult::Unit | CallResult::Never,
                ..
            }
            | Self::RtCall {
                result: CallResult::Unit | CallResult::Never,
                ..
            }
            | Self::ExternCall {
                result: CallResult::Unit | CallResult::Never,
                ..
            }
            | Self::ActorCall {
                result: CallResult::Unit | CallResult::Never,
                ..
            }
            | Self::IndirectCall {
                result: CallResult::Unit | CallResult::Never,
                ..
            }
            | Self::DynCall {
                result: CallResult::Unit | CallResult::Never,
                ..
            }
            | Self::ValueCall {
                result: CallResult::Unit | CallResult::Never,
                ..
            }
            | Self::Panic { .. }
            | Self::Safepoint { .. }
            | Self::Trap { .. }
            | Self::Suspend {
                result: CallResult::Unit | CallResult::Never,
                ..
            }
            | Self::ResumeUnwind { .. }
            | Self::Unreachable => {}
        }
    }

    /// Visit every semantic use carried by this terminator.
    ///
    /// Slots are stable within the terminator shape: a return has slot `0`; a
    /// goto uses its edge-argument indexes; and a branch uses condition `0`,
    /// then-edge arguments beginning at `1`, followed by else-edge arguments.
    ///
    /// # Panics
    ///
    /// Panics only when a branch carries more operands than the module-local
    /// `u32` operand-slot range can represent.
    #[expect(
        clippy::too_many_lines,
        reason = "exhaustive terminator operand visitor"
    )]
    pub fn visit_operands(&self, mut visit: impl FnMut(OperandSlot, &Operand)) {
        let argument_start = match self {
            Self::IndirectCall { callee, .. }
            | Self::DynCall {
                receiver: callee, ..
            } => {
                visit(OperandSlot(0), &callee.operand);
                1
            }
            _ => 0,
        };
        match self {
            Self::Materialize {
                operation,
                normal,
                failure,
            } => {
                let mut index = 0_u32;
                operation.visit_operands(|_, operand| {
                    visit(OperandSlot(index), operand);
                    index = index
                        .checked_add(1)
                        .expect("materialization operand count exceeds u32");
                });
                for operand in normal.args.iter().chain(&failure.args) {
                    visit(OperandSlot(index), operand);
                    index = index
                        .checked_add(1)
                        .expect("materialization operand count exceeds u32");
                }
            }
            Self::EnterDefer { body: edge, .. }
            | Self::FinishDefer { next: edge, .. }
            | Self::CheckedRaiseFault { cleanup: edge, .. }
            | Self::Safepoint {
                resume: edge,
                cancel: None,
            }
            | Self::Goto(edge) => edge.visit_operands(visit),
            Self::CleanupDispatch { normal, fault }
            | Self::Safepoint {
                resume: normal,
                cancel: Some(fault),
            }
            | Self::RecoverFault {
                normal,
                unwind: fault,
                ..
            } => {
                let mut index = 0;
                for operand in normal.args.iter().chain(fault.args.iter()) {
                    visit(OperandSlot(index), operand);
                    index = index
                        .checked_add(1)
                        .expect("terminator operand count exceeds u32");
                }
            }
            Self::Panic {
                message,
                assertion,
                cleanup,
            } => {
                visit(OperandSlot(0), &message.operand);
                if let Some(assertion) = assertion {
                    for (index, value) in assertion.iter().enumerate() {
                        visit(
                            OperandSlot(u32::try_from(index + 1).expect("assertion operand slot")),
                            &value.operand,
                        );
                    }
                }
                let offset = if assertion.is_some() { 4 } else { 1 };
                cleanup.visit_operands(|slot, operand| {
                    visit(
                        OperandSlot(
                            slot.0
                                .checked_add(offset)
                                .expect("SIR panic operand count exceeds u32"),
                        ),
                        operand,
                    );
                });
            }
            Self::Return { value: Some(value) }
            | Self::ResumeUnwind {
                handback: Some(value),
            } => visit(OperandSlot(0), &value.operand),
            Self::Branch {
                condition,
                then_target,
                else_target,
            } => {
                visit(OperandSlot(0), condition);
                let mut next = 1_u32;
                for operand in &then_target.args {
                    visit(OperandSlot(next), operand);
                    next = next
                        .checked_add(1)
                        .expect("SIR branch operand count exceeds u32");
                }
                for operand in &else_target.args {
                    visit(OperandSlot(next), operand);
                    next = next
                        .checked_add(1)
                        .expect("SIR branch operand count exceeds u32");
                }
            }
            Self::SwitchVariant {
                scrutinee, arms, ..
            } => visit_variant_switch_operands(scrutinee, arms, visit),
            Self::CheckedBinary {
                lhs,
                rhs,
                normal,
                failures,
                ..
            } => visit_checked_binary_operands(lhs, rhs, normal, failures, visit),
            Self::Call {
                args,
                normal,
                unwind,
                ..
            }
            | Self::IndirectCall {
                args,
                normal,
                unwind,
                ..
            }
            | Self::DynCall {
                args,
                normal,
                unwind,
                ..
            } => {
                visit_call_operands(args, normal.as_ref(), unwind, argument_start, visit);
            }
            Self::WireCodec {
                args,
                normal,
                unwind,
                ..
            }
            | Self::RtCall {
                args,
                normal,
                unwind,
                ..
            }
            | Self::ExternCall {
                args,
                normal,
                unwind,
                ..
            }
            | Self::ActorCall {
                args,
                normal,
                unwind,
                ..
            }
            | Self::ValueCall {
                args,
                normal,
                unwind,
                ..
            } => {
                visit_call_operands(args, Some(normal), unwind, argument_start, visit);
            }
            Self::Suspend {
                inputs,
                resumes,
                cancel,
                unwind,
                ..
            } => {
                let mut next = 0_u32;
                for input in inputs {
                    visit(OperandSlot(next), &input.operand);
                    next = next
                        .checked_add(1)
                        .expect("SIR suspend operand count exceeds u32");
                }
                for edge in resumes.iter().chain([cancel, unwind]) {
                    for operand in &edge.args {
                        visit(OperandSlot(next), operand);
                        next = next
                            .checked_add(1)
                            .expect("SIR suspend operand count exceeds u32");
                    }
                }
            }
            Self::Return { value: None }
            | Self::Trap { .. }
            | Self::ResumeUnwind { handback: None }
            | Self::Unreachable => {}
        }
    }

    /// Mutable counterpart to [`Self::visit_operands`].
    ///
    /// # Panics
    ///
    /// Panics only when a branch carries more operands than the module-local
    /// `u32` operand-slot range can represent.
    #[expect(
        clippy::too_many_lines,
        reason = "exhaustive terminator operand visitor"
    )]
    pub fn visit_operands_mut(&mut self, mut visit: impl FnMut(OperandSlot, &mut Operand)) {
        let argument_start = match self {
            Self::IndirectCall { callee, .. }
            | Self::DynCall {
                receiver: callee, ..
            } => {
                visit(OperandSlot(0), &mut callee.operand);
                1
            }
            _ => 0,
        };
        match self {
            Self::Materialize {
                operation,
                normal,
                failure,
            } => {
                let mut index = 0_u32;
                operation.visit_operands_mut(|_, operand| {
                    visit(OperandSlot(index), operand);
                    index = index
                        .checked_add(1)
                        .expect("materialization operand count exceeds u32");
                });
                for operand in normal.args.iter_mut().chain(&mut failure.args) {
                    visit(OperandSlot(index), operand);
                    index = index
                        .checked_add(1)
                        .expect("materialization operand count exceeds u32");
                }
            }
            Self::EnterDefer { body: edge, .. }
            | Self::FinishDefer { next: edge, .. }
            | Self::CheckedRaiseFault { cleanup: edge, .. }
            | Self::Safepoint {
                resume: edge,
                cancel: None,
            }
            | Self::Goto(edge) => edge.visit_operands_mut(visit),
            Self::CleanupDispatch { normal, fault }
            | Self::Safepoint {
                resume: normal,
                cancel: Some(fault),
            }
            | Self::RecoverFault {
                normal,
                unwind: fault,
                ..
            } => {
                let mut index = 0;
                for operand in normal.args.iter_mut().chain(fault.args.iter_mut()) {
                    visit(OperandSlot(index), operand);
                    index = index
                        .checked_add(1)
                        .expect("terminator operand count exceeds u32");
                }
            }
            Self::Panic {
                message,
                assertion,
                cleanup,
            } => {
                visit(OperandSlot(0), &mut message.operand);
                if let Some(assertion) = assertion {
                    for (index, value) in assertion.iter_mut().enumerate() {
                        visit(
                            OperandSlot(u32::try_from(index + 1).expect("assertion operand slot")),
                            &mut value.operand,
                        );
                    }
                }
                let offset = if assertion.is_some() { 4 } else { 1 };
                cleanup.visit_operands_mut(|slot, operand| {
                    visit(
                        OperandSlot(
                            slot.0
                                .checked_add(offset)
                                .expect("SIR panic operand count exceeds u32"),
                        ),
                        operand,
                    );
                });
            }
            Self::Return { value: Some(value) }
            | Self::ResumeUnwind {
                handback: Some(value),
            } => visit(OperandSlot(0), &mut value.operand),
            Self::Branch {
                condition,
                then_target,
                else_target,
            } => {
                visit(OperandSlot(0), condition);
                let mut next = 1_u32;
                for operand in &mut then_target.args {
                    visit(OperandSlot(next), operand);
                    next = next
                        .checked_add(1)
                        .expect("SIR branch operand count exceeds u32");
                }
                for operand in &mut else_target.args {
                    visit(OperandSlot(next), operand);
                    next = next
                        .checked_add(1)
                        .expect("SIR branch operand count exceeds u32");
                }
            }
            Self::SwitchVariant {
                scrutinee, arms, ..
            } => visit_variant_switch_operands_mut(scrutinee, arms, visit),
            Self::CheckedBinary {
                lhs,
                rhs,
                normal,
                failures,
                ..
            } => visit_checked_binary_operands_mut(lhs, rhs, normal, failures, visit),
            Self::Call {
                args,
                normal,
                unwind,
                ..
            }
            | Self::IndirectCall {
                args,
                normal,
                unwind,
                ..
            }
            | Self::DynCall {
                args,
                normal,
                unwind,
                ..
            } => {
                visit_call_operands_mut(args, normal.as_mut(), unwind, argument_start, visit);
            }
            Self::WireCodec {
                args,
                normal,
                unwind,
                ..
            }
            | Self::RtCall {
                args,
                normal,
                unwind,
                ..
            }
            | Self::ExternCall {
                args,
                normal,
                unwind,
                ..
            }
            | Self::ActorCall {
                args,
                normal,
                unwind,
                ..
            }
            | Self::ValueCall {
                args,
                normal,
                unwind,
                ..
            } => {
                visit_call_operands_mut(args, Some(normal), unwind, argument_start, visit);
            }
            Self::Suspend {
                inputs,
                resumes,
                cancel,
                unwind,
                ..
            } => {
                let mut next = 0_u32;
                for input in inputs.iter_mut() {
                    visit(OperandSlot(next), &mut input.operand);
                    next = next
                        .checked_add(1)
                        .expect("SIR suspend operand count exceeds u32");
                }
                for edge in resumes.iter_mut().chain([cancel, unwind]) {
                    for operand in &mut edge.args {
                        visit(OperandSlot(next), operand);
                        next = next
                            .checked_add(1)
                            .expect("SIR suspend operand count exceeds u32");
                    }
                }
            }
            Self::Return { value: None }
            | Self::Trap { .. }
            | Self::ResumeUnwind { handback: None }
            | Self::Unreachable => {}
        }
    }

    /// Visit CFG successors together with their stable structural slots.
    ///
    /// A slot identifies one edge within this terminator, not the target
    /// block. This preserves the distinction between duplicate edges such as
    /// `branch %condition, bb1, bb1`, which later CFG rewrites must be able
    /// to redirect independently.
    ///
    /// # Panics
    ///
    /// Panics only when a suspension carries more edges than the module-local
    /// `u32` successor-slot range can represent.
    #[expect(
        clippy::too_many_lines,
        reason = "Keep the exhaustive terminator vocabulary together"
    )]
    pub fn visit_successors_with_slots(&self, mut visit: impl FnMut(SuccessorSlot, &Edge)) {
        match self {
            Self::Materialize {
                normal, failure, ..
            } => {
                visit(SuccessorSlot(0), normal);
                visit(SuccessorSlot(1), failure);
            }
            Self::CleanupDispatch { normal, fault }
            | Self::Safepoint {
                resume: normal,
                cancel: Some(fault),
            }
            | Self::RecoverFault {
                normal,
                unwind: fault,
                ..
            } => {
                visit(SuccessorSlot(0), normal);
                visit(SuccessorSlot(1), fault);
            }
            Self::Return { .. }
            | Self::Trap { .. }
            | Self::ResumeUnwind { .. }
            | Self::Unreachable => {}
            Self::EnterDefer { body: edge, .. }
            | Self::FinishDefer { next: edge, .. }
            | Self::CheckedRaiseFault { cleanup: edge, .. }
            | Self::Safepoint {
                resume: edge,
                cancel: None,
            }
            | Self::Goto(edge)
            | Self::Panic { cleanup: edge, .. } => visit(SuccessorSlot(0), edge),
            Self::Branch {
                then_target,
                else_target,
                ..
            } => {
                visit(SuccessorSlot(0), then_target);
                visit(SuccessorSlot(1), else_target);
            }
            Self::SwitchVariant { arms, .. } => {
                for (index, arm) in arms.iter().enumerate() {
                    visit(
                        SuccessorSlot(
                            u32::try_from(index)
                                .expect("SIR variant-switch edge count exceeds u32"),
                        ),
                        &arm.target,
                    );
                }
            }
            Self::CheckedBinary {
                normal, failures, ..
            } => {
                visit(SuccessorSlot(0), normal);
                for (index, failure) in failures.iter().enumerate() {
                    visit(
                        SuccessorSlot(
                            u32::try_from(index + 1)
                                .expect("SIR checked-binary edge count exceeds u32"),
                        ),
                        &failure.edge,
                    );
                }
            }
            Self::Call { normal, unwind, .. }
            | Self::IndirectCall { normal, unwind, .. }
            | Self::DynCall { normal, unwind, .. } => {
                if let Some(normal) = normal {
                    visit(SuccessorSlot(0), normal);
                }
                if let CallUnwind::Cleanup(edge) = unwind {
                    visit(SuccessorSlot(1), edge);
                }
            }
            Self::WireCodec { normal, unwind, .. }
            | Self::RtCall { normal, unwind, .. }
            | Self::ExternCall { normal, unwind, .. }
            | Self::ActorCall { normal, unwind, .. }
            | Self::ValueCall { normal, unwind, .. } => {
                visit(SuccessorSlot(0), normal);
                if let CallUnwind::Cleanup(edge) = unwind {
                    visit(SuccessorSlot(1), edge);
                }
            }
            Self::Suspend {
                resumes,
                cancel,
                unwind,
                ..
            } => {
                for (index, edge) in resumes.iter().chain([cancel, unwind]).enumerate() {
                    visit(
                        SuccessorSlot(
                            u32::try_from(index).expect("SIR suspend edge count exceeds u32"),
                        ),
                        edge,
                    );
                }
            }
        }
    }

    /// Mutable counterpart to [`Self::visit_successors_with_slots`].
    ///
    /// # Panics
    ///
    /// Panics only when a suspension carries more edges than the module-local
    /// `u32` successor-slot range can represent.
    #[expect(
        clippy::too_many_lines,
        reason = "Keep the exhaustive terminator vocabulary together"
    )]
    pub fn visit_successors_with_slots_mut(
        &mut self,
        mut visit: impl FnMut(SuccessorSlot, &mut Edge),
    ) {
        match self {
            Self::Materialize {
                normal, failure, ..
            } => {
                visit(SuccessorSlot(0), normal);
                visit(SuccessorSlot(1), failure);
            }
            Self::CleanupDispatch { normal, fault }
            | Self::Safepoint {
                resume: normal,
                cancel: Some(fault),
            }
            | Self::RecoverFault {
                normal,
                unwind: fault,
                ..
            } => {
                visit(SuccessorSlot(0), normal);
                visit(SuccessorSlot(1), fault);
            }
            Self::Return { .. }
            | Self::Trap { .. }
            | Self::ResumeUnwind { .. }
            | Self::Unreachable => {}
            Self::EnterDefer { body: edge, .. }
            | Self::FinishDefer { next: edge, .. }
            | Self::CheckedRaiseFault { cleanup: edge, .. }
            | Self::Safepoint {
                resume: edge,
                cancel: None,
            }
            | Self::Goto(edge)
            | Self::Panic { cleanup: edge, .. } => visit(SuccessorSlot(0), edge),
            Self::Branch {
                then_target,
                else_target,
                ..
            } => {
                visit(SuccessorSlot(0), then_target);
                visit(SuccessorSlot(1), else_target);
            }
            Self::SwitchVariant { arms, .. } => {
                for (index, arm) in arms.iter_mut().enumerate() {
                    visit(
                        SuccessorSlot(
                            u32::try_from(index)
                                .expect("SIR variant-switch edge count exceeds u32"),
                        ),
                        &mut arm.target,
                    );
                }
            }
            Self::CheckedBinary {
                normal, failures, ..
            } => {
                visit(SuccessorSlot(0), normal);
                for (index, failure) in failures.iter_mut().enumerate() {
                    visit(
                        SuccessorSlot(
                            u32::try_from(index + 1)
                                .expect("SIR checked-binary edge count exceeds u32"),
                        ),
                        &mut failure.edge,
                    );
                }
            }
            Self::Call { normal, unwind, .. }
            | Self::IndirectCall { normal, unwind, .. }
            | Self::DynCall { normal, unwind, .. } => {
                if let Some(normal) = normal {
                    visit(SuccessorSlot(0), normal);
                }
                if let CallUnwind::Cleanup(edge) = unwind {
                    visit(SuccessorSlot(1), edge);
                }
            }
            Self::WireCodec { normal, unwind, .. }
            | Self::RtCall { normal, unwind, .. }
            | Self::ExternCall { normal, unwind, .. }
            | Self::ActorCall { normal, unwind, .. }
            | Self::ValueCall { normal, unwind, .. } => {
                visit(SuccessorSlot(0), normal);
                if let CallUnwind::Cleanup(edge) = unwind {
                    visit(SuccessorSlot(1), edge);
                }
            }
            Self::Suspend {
                resumes,
                cancel,
                unwind,
                ..
            } => {
                for (index, edge) in resumes.iter_mut().chain([cancel, unwind]).enumerate() {
                    visit(
                        SuccessorSlot(
                            u32::try_from(index).expect("SIR suspend edge count exceeds u32"),
                        ),
                        edge,
                    );
                }
            }
        }
    }

    /// Return the edge at one stable successor slot, if this terminator owns
    /// that slot.
    ///
    /// The slot is intentionally structural: callers can distinguish and
    /// inspect duplicate edges without comparing targets.
    #[must_use]
    pub fn successor(&self, slot: SuccessorSlot) -> Option<&Edge> {
        match self {
            Self::Materialize {
                normal, failure, ..
            } => match slot.0 {
                0 => Some(normal),
                1 => Some(failure),
                _ => None,
            },
            Self::CleanupDispatch { normal, fault }
            | Self::Safepoint {
                resume: normal,
                cancel: Some(fault),
            }
            | Self::RecoverFault {
                normal,
                unwind: fault,
                ..
            } => match slot.0 {
                0 => Some(normal),
                1 => Some(fault),
                _ => None,
            },
            Self::EnterDefer { body: edge, .. }
            | Self::FinishDefer { next: edge, .. }
            | Self::CheckedRaiseFault { cleanup: edge, .. }
            | Self::Safepoint {
                resume: edge,
                cancel: None,
            }
            | Self::Goto(edge)
            | Self::Panic { cleanup: edge, .. }
                if slot == SuccessorSlot(0) =>
            {
                Some(edge)
            }
            Self::Branch {
                then_target,
                else_target,
                ..
            } => match slot.0 {
                0 => Some(then_target),
                1 => Some(else_target),
                _ => None,
            },
            Self::SwitchVariant { arms, .. } => arms
                .get(usize::try_from(slot.0).ok()?)
                .map(|arm| &arm.target),
            Self::Call { normal, unwind, .. }
            | Self::IndirectCall { normal, unwind, .. }
            | Self::DynCall { normal, unwind, .. } => match slot.0 {
                0 => normal.as_ref(),
                1 => match unwind {
                    CallUnwind::NotApplicable => None,
                    CallUnwind::Cleanup(edge) => Some(edge),
                },
                _ => None,
            },
            Self::WireCodec { normal, unwind, .. }
            | Self::RtCall { normal, unwind, .. }
            | Self::ExternCall { normal, unwind, .. }
            | Self::ActorCall { normal, unwind, .. }
            | Self::ValueCall { normal, unwind, .. } => match slot.0 {
                0 => Some(normal),
                1 => match unwind {
                    CallUnwind::NotApplicable => None,
                    CallUnwind::Cleanup(edge) => Some(edge),
                },
                _ => None,
            },
            Self::CheckedBinary {
                normal, failures, ..
            } => match slot.0 {
                0 => Some(normal),
                value => failures
                    .get(usize::try_from(value - 1).ok()?)
                    .map(|failure| &failure.edge),
            },
            Self::Suspend {
                resumes,
                cancel,
                unwind,
                ..
            } => resumes
                .iter()
                .chain([cancel, unwind])
                .nth(usize::try_from(slot.0).ok()?),
            Self::EnterDefer { .. }
            | Self::FinishDefer { .. }
            | Self::CheckedRaiseFault { .. }
            | Self::Return { .. }
            | Self::Goto(_)
            | Self::Safepoint { cancel: None, .. }
            | Self::Panic { .. }
            | Self::Trap { .. }
            | Self::ResumeUnwind { .. }
            | Self::Unreachable => None,
        }
    }

    /// Mutable counterpart to [`Self::successor`].
    #[must_use]
    pub fn successor_mut(&mut self, slot: SuccessorSlot) -> Option<&mut Edge> {
        match self {
            Self::Materialize {
                normal, failure, ..
            } => match slot.0 {
                0 => Some(normal),
                1 => Some(failure),
                _ => None,
            },
            Self::CleanupDispatch { normal, fault }
            | Self::Safepoint {
                resume: normal,
                cancel: Some(fault),
            }
            | Self::RecoverFault {
                normal,
                unwind: fault,
                ..
            } => match slot.0 {
                0 => Some(normal),
                1 => Some(fault),
                _ => None,
            },
            Self::EnterDefer { body: edge, .. }
            | Self::FinishDefer { next: edge, .. }
            | Self::CheckedRaiseFault { cleanup: edge, .. }
            | Self::Safepoint {
                resume: edge,
                cancel: None,
            }
            | Self::Goto(edge)
            | Self::Panic { cleanup: edge, .. }
                if slot == SuccessorSlot(0) =>
            {
                Some(edge)
            }
            Self::Branch {
                then_target,
                else_target,
                ..
            } => match slot.0 {
                0 => Some(then_target),
                1 => Some(else_target),
                _ => None,
            },
            Self::SwitchVariant { arms, .. } => arms
                .get_mut(usize::try_from(slot.0).ok()?)
                .map(|arm| &mut arm.target),
            Self::Call { normal, unwind, .. }
            | Self::IndirectCall { normal, unwind, .. }
            | Self::DynCall { normal, unwind, .. } => match slot.0 {
                0 => normal.as_mut(),
                1 => match unwind {
                    CallUnwind::NotApplicable => None,
                    CallUnwind::Cleanup(edge) => Some(edge),
                },
                _ => None,
            },
            Self::WireCodec { normal, unwind, .. }
            | Self::RtCall { normal, unwind, .. }
            | Self::ExternCall { normal, unwind, .. }
            | Self::ActorCall { normal, unwind, .. }
            | Self::ValueCall { normal, unwind, .. } => match slot.0 {
                0 => Some(normal),
                1 => match unwind {
                    CallUnwind::NotApplicable => None,
                    CallUnwind::Cleanup(edge) => Some(edge),
                },
                _ => None,
            },
            Self::CheckedBinary {
                normal, failures, ..
            } => match slot.0 {
                0 => Some(normal),
                value => failures
                    .get_mut(usize::try_from(value - 1).ok()?)
                    .map(|failure| &mut failure.edge),
            },
            Self::Suspend {
                resumes,
                cancel,
                unwind,
                ..
            } => resumes
                .iter_mut()
                .chain([cancel, unwind])
                .nth(usize::try_from(slot.0).ok()?),
            Self::EnterDefer { .. }
            | Self::FinishDefer { .. }
            | Self::CheckedRaiseFault { .. }
            | Self::Return { .. }
            | Self::Goto(_)
            | Self::Safepoint { cancel: None, .. }
            | Self::Panic { .. }
            | Self::Trap { .. }
            | Self::ResumeUnwind { .. }
            | Self::Unreachable => None,
        }
    }

    /// Visit CFG successors without exposing terminator shape to each caller.
    ///
    /// This compatibility visitor deliberately delegates to
    /// [`Self::visit_successors_with_slots`]. New CFG analyzes should retain
    /// the slot so they can distinguish duplicate edges.
    pub fn visit_successors(&self, mut visit: impl FnMut(&Edge)) {
        self.visit_successors_with_slots(|_, edge| visit(edge));
    }

    /// Mutable counterpart to [`Self::visit_successors`].
    ///
    /// This compatibility visitor deliberately delegates to
    /// [`Self::visit_successors_with_slots_mut`].
    pub fn visit_successors_mut(&mut self, mut visit: impl FnMut(&mut Edge)) {
        self.visit_successors_with_slots_mut(|_, edge| visit(edge));
    }

    /// Human-readable role of one operand slot, for exact verifier
    /// diagnostics. Callers only pass slots previously produced by
    /// [`Self::visit_operands`].
    #[must_use]
    #[expect(
        clippy::too_many_lines,
        reason = "Keep the exhaustive terminator vocabulary together"
    )]
    pub fn operand_context(&self, slot: OperandSlot) -> &'static str {
        match self {
            Self::Materialize { .. } => "checked materialization operand",
            Self::Panic { .. } if slot.0 == 0 => "panic message",
            Self::Panic {
                assertion: Some(_), ..
            } if slot.0 == 1 => "assertion operator",
            Self::Panic {
                assertion: Some(_), ..
            } if slot.0 == 2 => "assertion left operand",
            Self::Panic {
                assertion: Some(_), ..
            } if slot.0 == 3 => "assertion right operand",
            Self::Panic { .. } => "panic cleanup-edge argument",
            Self::Return { .. } => "return value",
            Self::Goto(_) => "goto edge argument",
            Self::Branch { then_target, .. } if slot.0 == 0 => "branch condition",
            Self::Branch { then_target, .. }
                if usize::try_from(slot.0).is_ok_and(|slot| slot <= then_target.args.len()) =>
            {
                "branch then-edge argument"
            }
            Self::Branch { .. } => "branch else-edge argument",
            Self::SwitchVariant { .. } if slot.0 == 0 => "variant-switch scrutinee",
            Self::SwitchVariant { .. } => "variant-switch arm argument",
            Self::CheckedBinary { normal, .. }
                if usize::try_from(slot.0).is_ok_and(|slot| slot < 2 + normal.args.len()) =>
            {
                if slot.0 == 0 {
                    "checked-binary left operand"
                } else if slot.0 == 1 {
                    "checked-binary right operand"
                } else {
                    "checked-binary normal-edge argument"
                }
            }
            Self::CheckedBinary { .. } => "checked-binary failure-edge argument",
            Self::IndirectCall { .. } if slot.0 == 0 => "indirect callee",
            Self::DynCall { .. } if slot.0 == 0 => "dynamic dispatch receiver",
            Self::IndirectCall { args, .. } | Self::DynCall { args, .. }
                if usize::try_from(slot.0).is_ok_and(|slot| slot <= args.len()) =>
            {
                "call argument"
            }
            Self::IndirectCall { args, normal, .. } | Self::DynCall { args, normal, .. }
                if usize::try_from(slot.0).is_ok_and(|slot| {
                    slot <= args.len() + normal.as_ref().map_or(0, |edge| edge.args.len())
                }) =>
            {
                "call normal-edge argument"
            }
            Self::Call { args, .. }
            | Self::WireCodec { args, .. }
            | Self::RtCall { args, .. }
            | Self::ExternCall { args, .. }
            | Self::ActorCall { args, .. }
            | Self::ValueCall { args, .. }
                if usize::try_from(slot.0).is_ok_and(|slot| slot < args.len()) =>
            {
                "call argument"
            }
            Self::Call { args, normal, .. }
                if usize::try_from(slot.0).is_ok_and(|slot| {
                    slot < args.len() + normal.as_ref().map_or(0, |edge| edge.args.len())
                }) =>
            {
                "call normal-edge argument"
            }
            Self::WireCodec { args, normal, .. }
            | Self::RtCall { args, normal, .. }
            | Self::ExternCall { args, normal, .. }
            | Self::ActorCall { args, normal, .. }
            | Self::ValueCall { args, normal, .. }
                if usize::try_from(slot.0)
                    .is_ok_and(|slot| slot < args.len() + normal.args.len()) =>
            {
                "call normal-edge argument"
            }
            Self::Call { .. }
            | Self::WireCodec { .. }
            | Self::RtCall { .. }
            | Self::ExternCall { .. }
            | Self::ActorCall { .. }
            | Self::ValueCall { .. }
            | Self::IndirectCall { .. }
            | Self::DynCall { .. } => "call unwind-edge argument",
            Self::Suspend { inputs, .. }
                if usize::try_from(slot.0).is_ok_and(|slot| slot < inputs.len()) =>
            {
                "suspend input"
            }
            Self::Suspend { .. } => "suspend edge argument",
            Self::Safepoint { .. } => "safepoint edge argument",
            Self::EnterDefer { .. }
            | Self::FinishDefer { .. }
            | Self::CheckedRaiseFault { .. }
            | Self::CleanupDispatch { .. }
            | Self::RecoverFault { .. } => "cleanup edge operand",
            Self::Trap { .. } => "trap terminator operand",
            Self::ResumeUnwind { .. } => "resume-unwind receiver handback",
            Self::Unreachable => "unreachable terminator operand",
        }
    }

    /// Replace the value at one concrete terminator operand slot when the slot
    /// still holds the value the indexed use site named.
    #[must_use]
    pub fn replace_operand_at(
        &mut self,
        slot: OperandSlot,
        expected: ValueId,
        replacement: ValueId,
    ) -> bool {
        let mut replaced = false;
        self.visit_operands_mut(|candidate, operand| {
            if candidate == slot && operand.value == expected {
                operand.value = replacement;
                replaced = true;
            }
        });
        replaced
    }
}

fn visit_checked_binary_operands(
    lhs: &Operand,
    rhs: &Operand,
    normal: &Edge,
    failures: &[CheckedFailure],
    mut visit: impl FnMut(OperandSlot, &Operand),
) {
    visit(OperandSlot(0), lhs);
    visit(OperandSlot(1), rhs);
    let mut next = 2_u32;
    for edge in std::iter::once(normal).chain(failures.iter().map(|failure| &failure.edge)) {
        for operand in &edge.args {
            visit(OperandSlot(next), operand);
            next = next
                .checked_add(1)
                .expect("SIR checked-binary operand count exceeds u32");
        }
    }
}

fn visit_checked_binary_operands_mut(
    lhs: &mut Operand,
    rhs: &mut Operand,
    normal: &mut Edge,
    failures: &mut [CheckedFailure],
    mut visit: impl FnMut(OperandSlot, &mut Operand),
) {
    visit(OperandSlot(0), lhs);
    visit(OperandSlot(1), rhs);
    let mut next = 2_u32;
    for edge in std::iter::once(normal).chain(failures.iter_mut().map(|failure| &mut failure.edge))
    {
        for operand in &mut edge.args {
            visit(OperandSlot(next), operand);
            next = next
                .checked_add(1)
                .expect("SIR checked-binary operand count exceeds u32");
        }
    }
}

fn visit_variant_switch_operands(
    scrutinee: &Operand,
    arms: &[SemVariantArm],
    mut visit: impl FnMut(OperandSlot, &Operand),
) {
    visit(OperandSlot(0), scrutinee);
    let mut next = 1_u32;
    for arm in arms {
        for operand in &arm.target.args {
            visit(OperandSlot(next), operand);
            next = next
                .checked_add(1)
                .expect("SIR variant-switch operand count exceeds u32");
        }
    }
}

fn visit_variant_switch_operands_mut(
    scrutinee: &mut Operand,
    arms: &mut [SemVariantArm],
    mut visit: impl FnMut(OperandSlot, &mut Operand),
) {
    visit(OperandSlot(0), scrutinee);
    let mut next = 1_u32;
    for arm in arms {
        for operand in &mut arm.target.args {
            visit(OperandSlot(next), operand);
            next = next
                .checked_add(1)
                .expect("SIR variant-switch operand count exceeds u32");
        }
    }
}

fn visit_call_operands(
    args: &[BoundaryOperand],
    normal: Option<&Edge>,
    unwind: &CallUnwind,
    mut next: u32,
    mut visit: impl FnMut(OperandSlot, &Operand),
) {
    let failure = match unwind {
        CallUnwind::Cleanup(edge) => edge.args.as_slice(),
        CallUnwind::NotApplicable => &[],
    };
    for operand in args
        .iter()
        .map(|arg| &arg.operand)
        .chain(normal.into_iter().flat_map(|edge| &edge.args))
        .chain(failure)
    {
        visit(OperandSlot(next), operand);
        next = next
            .checked_add(1)
            .expect("SIR call operand count exceeds u32");
    }
}

fn visit_call_operands_mut(
    args: &mut [BoundaryOperand],
    normal: Option<&mut Edge>,
    unwind: &mut CallUnwind,
    mut next: u32,
    mut visit: impl FnMut(OperandSlot, &mut Operand),
) {
    let failure = match unwind {
        CallUnwind::Cleanup(edge) => edge.args.as_mut_slice(),
        CallUnwind::NotApplicable => &mut [],
    };
    for operand in args
        .iter_mut()
        .map(|arg| &mut arg.operand)
        .chain(normal.into_iter().flat_map(|edge| &mut edge.args))
        .chain(failure)
    {
        visit(OperandSlot(next), operand);
        next = next
            .checked_add(1)
            .expect("SIR call operand count exceeds u32");
    }
}
