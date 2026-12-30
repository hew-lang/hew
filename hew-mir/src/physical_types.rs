//! Physical MIR type definitions: storage, layouts, glue tables and the module shape.

use super::{
    ActorId, BTreeMap, BTreeSet, BinaryOp, BlockId, CallableId, ClosureId, DeferId, DeferScopeId,
    EncodingFormat, EntryExitPlan, FaultParkId, OwnKind, PhysicalCleanup, PhysicalExternResultAbi,
    PhysicalPlaceStorage, PhysicalStructuralGlue, PhysicalStructuralId, PhysicalValueCapability,
    ReleaseEffects, ResolvedTy, RuntimeCallFamily, TrapKind, TypeInstanceKey, UnaryOp,
    ValueCapability, ValueId,
};

/// Function-local identity of one concrete storage allocation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct StorageId(pub u32);

/// Module-local identity of one managed type descriptor.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct PhysicalManagedId(pub u32);

/// Module-local identity of one verified aggregate layout and glue recipe.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct PhysicalAggregateId(pub u32);

/// Module-local identity of one verified tagged-variant glue recipe.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct PhysicalVariantId(pub u32);

/// Module-local identity of one exact vector element copy/drop recipe.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct PhysicalVectorId(pub u32);

/// Module-local identity of a map key/value copy/drop recipe.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct PhysicalMapId(pub u32);

/// Module-local identity of a set element copy/drop recipe.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct PhysicalSetId(pub u32);

/// Module-local identity of a shared handle's payload copy/drop recipe.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct PhysicalSharedId(pub u32);

/// Module-local identity of an exact resource release contract.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct PhysicalResourceId(pub u32);

/// Checked semantic authority for a pointer-carried affine resource.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalResourceDescriptor {
    pub ty: ResolvedTy,
    pub release: hew_sir::ResourceRelease,
}

/// A canonical map and its exact key and value types, before target layout.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalMapDescriptor {
    pub ty: ResolvedTy,
    pub key: ResolvedTy,
    pub value: ResolvedTy,
}

/// A canonical set and its exact element type, before target layout.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalSetDescriptor {
    pub ty: ResolvedTy,
    pub element: ResolvedTy,
}

/// A vector value and its exact semantic element, before target layout.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalVectorDescriptor {
    pub ty: ResolvedTy,
    pub element: ResolvedTy,
}

/// An `Rc<T>` or `Weak<T>` handle and the exact payload the allocation holds.
/// Both spellings of one payload share the allocation, so both carry the same
/// payload recipe: `Rc.new` installs it as the allocation's destructor and
/// `Rc.get`/`Rc.set` read and replace the value it describes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalSharedDescriptor {
    pub ty: ResolvedTy,
    pub payload: ResolvedTy,
}

/// One exact demanded aggregate descriptor in the physical type inventory.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalAggregateDescriptor {
    pub ty: ResolvedTy,
    pub fields: Vec<ResolvedTy>,
}

/// One exact demanded tagged-variant descriptor in the physical inventory.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalVariantDescriptor {
    pub ty: ResolvedTy,
    pub is_indirect: bool,
    pub variants: Vec<Vec<ResolvedTy>>,
}

/// Concrete types and aggregate shapes demanded by verified SIR bodies.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct PhysicalTypeInventory {
    pub(crate) types: BTreeSet<ResolvedTy>,
    pub(crate) resources: BTreeMap<ResolvedTy, PhysicalResourceDescriptor>,
    pub(crate) aggregates: BTreeMap<ResolvedTy, PhysicalAggregateDescriptor>,
    pub(crate) variants: BTreeMap<ResolvedTy, PhysicalVariantDescriptor>,
    pub(crate) vectors: BTreeMap<ResolvedTy, PhysicalVectorDescriptor>,
    pub(crate) maps: BTreeMap<ResolvedTy, PhysicalMapDescriptor>,
    pub(crate) sets: BTreeMap<ResolvedTy, PhysicalSetDescriptor>,
    pub(crate) shared: BTreeMap<ResolvedTy, PhysicalSharedDescriptor>,
}

impl PhysicalTypeInventory {
    #[must_use]
    pub fn contains(&self, ty: &ResolvedTy) -> bool {
        self.types.contains(ty)
    }

    pub fn types(&self) -> impl Iterator<Item = &ResolvedTy> {
        self.types.iter()
    }

    pub fn resources(&self) -> impl Iterator<Item = &PhysicalResourceDescriptor> {
        self.resources.values()
    }

    pub fn aggregates(&self) -> impl Iterator<Item = &PhysicalAggregateDescriptor> {
        self.aggregates.values()
    }

    pub fn variants(&self) -> impl Iterator<Item = &PhysicalVariantDescriptor> {
        self.variants.values()
    }

    pub fn maps(&self) -> impl Iterator<Item = &PhysicalMapDescriptor> {
        self.maps.values()
    }

    pub fn sets(&self) -> impl Iterator<Item = &PhysicalSetDescriptor> {
        self.sets.values()
    }

    pub fn vectors(&self) -> impl Iterator<Item = &PhysicalVectorDescriptor> {
        self.vectors.values()
    }

    pub fn shared(&self) -> impl Iterator<Item = &PhysicalSharedDescriptor> {
        self.shared.values()
    }
}

/// LLVM-independent carrier chosen by the target layout resolver.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PhysicalRepr {
    Unit,
    Integer {
        bits: u16,
    },
    Float {
        bits: u16,
    },
    Pointer,
    Array {
        element: Box<PhysicalLayout>,
        len: u32,
    },
    Vector {
        element: Box<PhysicalLayout>,
        len: u32,
    },
    Struct(Vec<PhysicalLayout>),
}

/// Concrete target layout for one closed semantic type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalLayout {
    pub size: u64,
    pub align: u32,
    pub repr: PhysicalRepr,
}

/// Target-realized storage for one exact tagged-variant type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalVariantLayout {
    pub ty: ResolvedTy,
    pub is_indirect: bool,
    pub object: PhysicalLayout,
    pub variants: Vec<PhysicalLayout>,
}

// Share the target rule with the runtime build without linking native
// C helpers into the browser compiler.
#[path = "../../hew-cabi/src/stack_switch.rs"]
mod stack_switch;
pub use stack_switch::stackful_polls;

/// Complete target authority used to create one physical module.
///
/// The codegen crate constructs this from the active LLVM target machine and
/// `TargetData`. MIR merely consumes the resulting concrete rows; it does not
/// carry a second target-layout calculator.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalTarget {
    pub triple: String,
    pub data_layout: String,
    layouts: BTreeMap<TypeInstanceKey, PhysicalLayout>,
    variant_layouts: BTreeMap<TypeInstanceKey, PhysicalVariantLayout>,
    environment_layouts: BTreeMap<TypeInstanceKey, PhysicalLayout>,
    stackful_polls: bool,
}

impl PhysicalTarget {
    /// Whether a poll in an ordinary function parks the turn's stack, so
    /// loops and recursion leave a function ordinary. The runtime switches
    /// stacks on x86-64 and `AArch64` Linux, macOS and FreeBSD; other targets
    /// compile polling functions as resumable coroutines.
    #[must_use]
    pub fn stackful_polls(&self) -> bool {
        self.stackful_polls
    }

    /// Compile polling functions as resumable coroutines on any target, as
    /// on a target whose runtime does not switch stacks. Tests use it to
    /// exercise the coroutine machinery those targets rely on.
    #[must_use]
    pub fn with_stackless_polls(mut self) -> Self {
        self.stackful_polls = false;
        self
    }

    #[must_use]
    pub fn new(triple: impl Into<String>, data_layout: impl Into<String>) -> Self {
        let triple = triple.into();
        Self {
            stackful_polls: stackful_polls(&triple),
            triple,
            data_layout: data_layout.into(),
            layouts: BTreeMap::new(),
            variant_layouts: BTreeMap::new(),
            environment_layouts: BTreeMap::new(),
        }
    }

    /// Register the LLVM-derived layout for one concrete type.
    pub fn insert_layout(&mut self, ty: ResolvedTy, layout: PhysicalLayout) {
        self.layouts.insert(TypeInstanceKey(ty), layout);
    }

    #[must_use]
    pub fn layout(&self, ty: &ResolvedTy) -> Option<&PhysicalLayout> {
        self.layouts.get(&TypeInstanceKey(ty.clone()))
    }

    /// The one layout row for `ty`, failing closed when the target never
    /// realized it. Storage, parameters and dispatch tables name their
    /// layout by type and resolve it here instead of carrying a copy.
    ///
    /// # Errors
    ///
    /// Returns an error when the target has no concrete layout for `ty`.
    pub fn row(&self, ty: &ResolvedTy) -> Result<&PhysicalLayout, PhysicalError> {
        self.layout(ty).ok_or_else(|| {
            PhysicalError::new(format!(
                "target `{}` has no concrete layout for `{}`",
                self.triple,
                ty.user_facing()
            ))
        })
    }

    /// Register the target-measured initialization mask and capture storage.
    pub fn insert_environment_layout(&mut self, ty: ResolvedTy, layout: PhysicalLayout) {
        self.environment_layouts.insert(TypeInstanceKey(ty), layout);
    }

    #[must_use]
    pub fn environment_layout(&self, ty: &ResolvedTy) -> Option<&PhysicalLayout> {
        self.environment_layouts.get(&TypeInstanceKey(ty.clone()))
    }

    pub fn insert_variant_layout(&mut self, layout: PhysicalVariantLayout) {
        self.variant_layouts
            .insert(TypeInstanceKey(layout.ty.clone()), layout);
    }

    #[must_use]
    pub fn variant_layout(&self, ty: &ResolvedTy) -> Option<&PhysicalVariantLayout> {
        self.variant_layouts.get(&TypeInstanceKey(ty.clone()))
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum StorageOrigin {
    Session {
        context: StorageId,
        slot: u32,
        contents: hew_types::session::SessionContents,
        recipe: Box<PhysicalValueRecipe>,
    },
    /// A field of the actor state receiver. `initialized` is false only in
    /// init for a field init owns (D447): the slot starts uninitialized,
    /// must be initialized at every return and uninitialized at every fault
    /// propagation.
    ActorState {
        state: StorageId,
        field: u32,
        initialized: bool,
    },
    Capture {
        environment: StorageId,
        field: u32,
    },
    /// Aliases the root and path in `PhysicalFunction::place_storage`.
    Aggregate(hew_sir::PlaceId),
    Parameter(ValueId),
    BlockArgument(ValueId),
    Value(ValueId),
    Local(hew_sir::PlaceId),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalStorage {
    pub id: StorageId,
    pub ty: ResolvedTy,
    pub own: OwnKind,
    pub origin: StorageOrigin,
    /// Immediate SIR loan dependency, mapped to concrete storage. This is
    /// retained provenance for validation, never a physical cleanup decision.
    pub borrow_parent: Option<StorageId>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalParam {
    pub ty: ResolvedTy,
    pub passing: hew_sir::SemParamPassing,
    pub carrier: ParamCarrier,
}

/// Concrete private-ABI carrier selected before LLVM emission.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ParamCarrier {
    Direct,
    Indirect,
}

/// The one native private ABI: `i32(args..., result_out?, fault_out)`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalCallable {
    pub failure_domain: hew_types::CallableFailureDomain,
    pub id: CallableId,
    pub declaration: hew_types::DefId,
    pub instance: hew_sir::CallableInstance,
    pub symbol: String,
    pub params: Vec<PhysicalParam>,
    pub return_ty: ResolvedTy,
    /// Ownership recipe for a result retained by an invocation adapter.
    /// Presence also marks that the private ABI carries a `result_out` slot:
    /// every value return and every generator body, including one whose
    /// completion type is `Never`. Yields use the same slot as completion.
    pub return_recipe: Option<PhysicalValueRecipe>,
    /// The private body uses the resumable status/result/fault convention.
    /// Derived from verified suspension and call edges, then checked again
    /// against the physical CFG before emission.
    pub is_resumable: bool,
    /// Exact authored release body; invocation uses private cleanup ancestry.
    pub is_authored_close: bool,
    /// A `var self` method: its fault exits write the receiver into the
    /// dual result's receiver field instead of releasing it.
    pub receiver_handback: bool,
}

impl PhysicalCallable {
    pub(super) fn requires_return_slot(ty: &ResolvedTy, generator: bool) -> bool {
        generator || !matches!(ty, ResolvedTy::Unit | ResolvedTy::Never)
    }

    /// Whether the private ABI passes a `result_out` pointer parameter.
    #[must_use]
    pub fn has_return_slot(&self) -> bool {
        self.return_recipe.is_some()
    }

    /// Concrete target layout of the private `result_out` slot, if this
    /// callable carries one.
    ///
    /// # Errors
    ///
    /// Returns an error when the callable has a return slot whose type has no
    /// concrete layout on `target`.
    pub fn return_layout<'a>(
        &self,
        target: &'a PhysicalTarget,
    ) -> Result<Option<&'a PhysicalLayout>, PhysicalError> {
        self.has_return_slot()
            .then(|| target.row(&self.return_ty))
            .transpose()
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum PhysicalConst {
    ActorIngressAdapter(hew_sir::ActorIngressAdapter),
    /// Exact destination-width two's-complement bit pattern for an integer
    /// constant, derived once here from the SIR value and the destination's
    /// realized layout (D421). Codegen emits these bits unsigned; it decides
    /// nothing about signedness or width.
    IntegerBits(u64),
    Bool(bool),
    Float(f64),
    Char(char),
    Unit,
    Duration(i64),
    String(hew_sir::StringLiteralId),
    /// The static address of a string literal's UTF-8 bytes, lent to a
    /// runtime operation without materializing a string.
    LiteralBytes(hew_sir::StringLiteralId),
    Bytes(hew_sir::BytesLiteralId),
}

/// A clone selected once from an explicit SIR copy plus concrete type facts.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CloneAction {
    /// Run the selected non-suspending Clone implementation on a borrowed receiver.
    User(CallableId),
    Encoding(EncodingFormat),
    Callable,
    Bitwise,
    StringRetain,
    BytesRetain,
    /// Share an actor descriptor without owning its actor or issuer grant.
    ActorRetain,
    /// Share a supervisor children set's supervisor handle.
    ChildrenRetain,
    /// Retain one more strong reference to a shared allocation.
    RcRetain,
    /// Retain a counted erased value without copying its payload.
    TraitObjectRetain,
    /// Copy a counted erased payload into a box of its own through the
    /// concrete Clone. Only the source's `.clone()` selects it.
    TraitObjectDetach,
    /// Retain one more weak reference to a shared allocation.
    WeakRetain,
    Aggregate(PhysicalAggregateId),
    Variant(PhysicalVariantId),
    Vector(PhysicalVectorId),
    /// Fixed-array element storage with index-order cleanup.
    Array(PhysicalVectorId),
    Map(PhysicalMapId),
    Set(PhysicalSetId),
}

/// A release selected once from an explicit SIR destroy plus concrete type.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DestroyAction {
    /// Retire an affine raw handle. Only an explicit owner can call foreign cleanup.
    EndHandle,
    Resource(PhysicalResourceId),
    /// Release an erased value through its own vtable: the drop slot runs the
    /// concrete destructor, then the heap box is freed with the size and
    /// alignment the same table carries.
    TraitObject,
    /// Drop the erased payload only on release of the last carrier.
    SharedTraitObject,
    Encoding(EncodingFormat),
    Callable,
    StringRelease,
    BytesRelease,
    /// Release an actor descriptor, without requesting actor termination.
    ActorRelease,
    /// Release a supervisor children set's supervisor handle.
    ChildrenRelease,
    StartKeysRelease,
    /// Release one strong reference. When it was the last, the runtime runs
    /// the payload's release recipe - which the glue identity names - before
    /// the allocation goes.
    RcRelease(PhysicalSharedId),
    /// Release one weak reference. A weak handle never owns the payload, so
    /// this releases nothing a program can observe.
    WeakRelease,
    Aggregate(PhysicalAggregateId),
    Variant(PhysicalVariantId),
    Vector(PhysicalVectorId),
    /// Fixed-array element storage with index-order cleanup.
    Array(PhysicalVectorId),
    Map(PhysicalMapId),
    Set(PhysicalSetId),
}

/// Shared physical copy/drop recipe for one concrete value type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalValueRecipe {
    pub ty: ResolvedTy,
    pub own: OwnKind,
    pub clone: Option<CloneAction>,
    pub destroy: Option<DestroyAction>,
}

/// Owning-stage storage facts projected without target-dependent arithmetic.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalManagedType {
    pub id: PhysicalManagedId,
    pub slot_bytes: u64,
    pub shape: hew_sir::ManagedStorageShape,
    pub recipe: PhysicalValueRecipe,
}

impl PhysicalManagedType {
    /// Persistent actor occupancy is needed only for cleanup or child walks.
    #[must_use]
    pub fn tracks_occupancy(&self) -> bool {
        self.recipe.destroy.is_some() || self.shape.has_managed_children()
    }
}

/// One value an `#[offload]` job's environment owns.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalOffloadSlot {
    /// The slot's type is `recipe.ty`; its layout is that type's target row.
    pub recipe: PhysicalValueRecipe,
    pub carrier: ParamCarrier,
}

/// One `#[offload]` extern: the C endpoint the pool job calls and the
/// arguments and result its environment stores, in declaration order.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalOffload {
    pub kind: hew_types::extern_table::OffloadKind,
    pub observes_deadline: bool,
    pub failure_domain: hew_types::CallableFailureDomain,
    pub symbol: String,
    pub params: Vec<PhysicalOffloadSlot>,
    pub result: Option<PhysicalOffloadSlot>,
    pub result_abi: PhysicalExternResultAbi,
}

/// One exact closure body and its already selected concrete environment type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalClosure {
    pub generator_yield: Option<ResolvedTy>,
    pub id: ClosureId,
    pub entries: Vec<hew_sir::SemClosureEntry>,
    pub ty: ResolvedTy,
}

/// The user argument/result ABI of an indirect invocation, excluding its receiver.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalCallSignature {
    pub failure_domain: hew_types::CallableFailureDomain,
    pub params: Vec<PhysicalParam>,
    pub return_ty: ResolvedTy,
}

impl PhysicalCallSignature {
    /// Whether an indirect call through this signature passes a `result_out`
    /// pointer parameter.
    #[must_use]
    pub fn has_return_slot(&self) -> bool {
        !matches!(self.return_ty, ResolvedTy::Unit | ResolvedTy::Never)
    }

    /// Concrete target layout of the indirect call's `result_out` slot, if any.
    ///
    /// # Errors
    ///
    /// Returns an error when the signature returns a value whose type has no
    /// concrete layout on `target`.
    pub fn return_layout<'a>(
        &self,
        target: &'a PhysicalTarget,
    ) -> Result<Option<&'a PhysicalLayout>, PhysicalError> {
        self.has_return_slot()
            .then(|| target.row(&self.return_ty))
            .transpose()
    }
}

/// Preparation required before exposing the concrete receiver to a vtable slot.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DynAccess {
    Direct,
    /// Ensure a shared receiver is unique before mutation or consumption.
    Detach,
}

impl DynAccess {
    pub(super) fn for_receiver(ty: &ResolvedTy, receiver: ArgumentTransfer) -> Self {
        if ty.is_shared_trait_object() && !matches!(receiver, ArgumentTransfer::Borrow(_)) {
            Self::Detach
        } else {
            Self::Direct
        }
    }
}

/// Module-local identity of one realized trait-object dispatch table.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct PhysicalVtableId(pub u32);

/// One dispatchable slot of a realized trait-object table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalVtableSlot {
    pub receiver: hew_sir::SemParamPassing,
    pub slot: u32,
    /// Every table implementing this method uses the same completion ABI.
    pub is_resumable: bool,
    /// Trait method declaration selected by the checker for this slot.
    pub method: hew_types::DefId,
    pub callee: CallableId,
    /// The erased boundary: the receiver rides a pointer, the rest of the ABI
    /// is this signature.
    pub signature: PhysicalCallSignature,
}

/// Words of a trait-object table before its first method slot: the
/// `drop_in_place`, size and alignment words and the concrete value's
/// release descriptor (`hew-runtime/src/trait_object.rs::HewVtable`).
/// Physical MIR is the one compiler stage that places a layout slot past
/// them; the compiler builds for wasm32, where `hew-cabi` does not.
pub const VTABLE_PREFIX_WORDS: u32 = super::c_records::vtable::RECORD.field_count();

/// Realized dispatch table for one erasure of a concrete type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalVtable {
    pub id: PhysicalVtableId,
    pub shared: bool,
    pub dyn_ty: ResolvedTy,
    pub concrete_ty: ResolvedTy,
    /// Copy/drop recipe of the boxed concrete value, used to emit the table's
    /// drop slot.
    pub concrete: PhysicalValueRecipe,
    pub slots: Vec<PhysicalVtableSlot>,
}

/// Capture recipes shared by concrete environments of an exact closure type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalEnvironmentGlue {
    pub ty: ResolvedTy,
    pub fields: Vec<PhysicalValueRecipe>,
    pub cloneable: bool,
}

/// Shared physical glue for one exact concrete aggregate type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalAggregateGlue {
    pub id: PhysicalAggregateId,
    pub ty: ResolvedTy,
    pub own: OwnKind,
    pub fields: Vec<PhysicalValueRecipe>,
}

/// One declaration-order case in a tagged-variant copy/drop recipe.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalVariantCase {
    pub fields: Vec<PhysicalValueRecipe>,
}

/// Shared physical glue for one exact concrete tagged-variant type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalVariantGlue {
    pub id: PhysicalVariantId,
    pub ty: ResolvedTy,
    pub own: OwnKind,
    pub is_indirect: bool,
    pub variants: Vec<PhysicalVariantCase>,
    /// The closed runtime roles SIR froze for this exact shape.
    pub runtime_tags: Vec<(hew_sir::RuntimeVariantRole, u32)>,
}

impl PhysicalVariantGlue {
    /// The case index of a closed runtime role in this exact shape.
    #[must_use]
    pub fn runtime_tag(&self, role: hew_sir::RuntimeVariantRole) -> Option<u32> {
        self.runtime_tags
            .iter()
            .find_map(|(candidate, tag)| (*candidate == role).then_some(*tag))
    }
}

/// One `select` source in arm order. The physical index a selection reports is
/// this position, so the arms and the registrations share one order.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PhysicalSelectSource {
    /// A borrowed checked task handle; the winning arm awaits it.
    Task(ArgumentTransfer),
    /// A borrowed pipe stream; the winning arm performs the receive.
    StreamNext(ArgumentTransfer),
    /// A direct socket read watches the borrowed connection handle.
    ConnectionReceive(ArgumentTransfer, Option<StorageId>),
    /// A borrowed ephemeral completion; the winning arm consumes its result.
    ActorCall(ArgumentTransfer),
}

impl PhysicalSelectSource {
    /// The borrowed handle this source observes.
    #[must_use]
    pub const fn transfer(self) -> ArgumentTransfer {
        match self {
            Self::Task(transfer)
            | Self::ConnectionReceive(transfer, _)
            | Self::StreamNext(transfer)
            | Self::ActorCall(transfer) => transfer,
        }
    }
}

/// Element recipe shared by vector operations and ordinary value copy/drop.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalVectorGlue {
    pub id: PhysicalVectorId,
    pub ty: ResolvedTy,
    pub element: PhysicalValueRecipe,
}

impl PhysicalVectorGlue {
    /// Whether element access needs only a checked inline slot copy, without
    /// invoking cloning, destruction, or budget glue.
    ///
    /// Covers every non-zero-sized plain bit-copyable element (scalars,
    /// pointers, structs, tuples, arrays, and direct enums with plain
    /// payloads). Zero-sized elements stay on the runtime path.
    #[must_use]
    pub fn has_inline_plain_access(&self, layout: &PhysicalLayout) -> bool {
        self.element.own == OwnKind::None
            && self.element.clone == Some(CloneAction::Bitwise)
            && self.element.destroy.is_none()
            && layout.size > 0
            && layout.align > 0
            && layout.align.is_power_of_two()
            && layout.size.is_multiple_of(u64::from(layout.align))
    }
}

/// Key and value recipes shared by map operations and ordinary copy/drop.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalMapGlue {
    pub id: PhysicalMapId,
    pub ty: ResolvedTy,
    pub key: PhysicalValueRecipe,
    pub value: PhysicalValueRecipe,
}

/// Payload recipe shared by every operation over one shared allocation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalSharedGlue {
    pub id: PhysicalSharedId,
    pub ty: ResolvedTy,
    pub payload: PhysicalValueRecipe,
}

/// Element recipe shared by set operations and ordinary copy/drop.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalSetGlue {
    pub id: PhysicalSetId,
    pub ty: ResolvedTy,
    pub element: PhysicalValueRecipe,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum PhysicalVectorOp {
    Swap,
    New,
    IsUnique,
    Len,
    Contains,
    Index,
    OpenSlot {
        result: PhysicalAggregateId,
    },
    RefillSlot,
    Get {
        result: PhysicalVariantId,
    },
    Push,
    Set,
    Pop {
        result: PhysicalAggregateId,
    },
    Remove {
        result: PhysicalAggregateId,
    },
    Clear,
    /// A loan of the element the vector still owns: the slot bytes are read
    /// without a clone and the result carries no release obligation.
    IndexBorrow,
    /// `Some` carries a loan of the element the vector still owns; the result
    /// carries no release obligation.
    GetBorrow {
        result: PhysicalVariantId,
    },
    /// The consuming iterator's step: the first element moves out to the caller
    /// and the vector shrinks by one.
    TakeFirst {
        result: PhysicalAggregateId,
    },
    Slice,
    SliceFrom,
    /// Bulk add: every element of argument one joins the receiver.
    Append,
    /// Concatenate a vector of strings with a separator into a fresh string.
    Join,
}

impl PhysicalVectorOp {}

/// Map operations retain exact result-shape identities selected by physical lowering.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum PhysicalMapOp {
    New,
    IndexBorrow,
    CursorNext {
        result: PhysicalVariantId,
    },
    Len,
    Index,
    Get {
        result: PhysicalVariantId,
    },
    /// `Some` carries a loan of the value the map still owns; the result
    /// carries no release obligation.
    GetBorrow {
        result: PhysicalVariantId,
    },
    ContainsKey,
    Insert,
    OpenSlot {
        result: PhysicalAggregateId,
    },
    TryOpenSlot {
        result: PhysicalAggregateId,
        value: PhysicalVariantId,
    },
    RefillSlot,
    Remove {
        result: PhysicalAggregateId,
        value: PhysicalVariantId,
    },
    Clear,
    Keys,
    Values,
    Entries {
        result: PhysicalVectorId,
    },
}

impl PhysicalMapOp {}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum PhysicalSetOp {
    New,
    CursorNext { result: PhysicalVariantId },
    Len,
    Contains,
    Insert { result: PhysicalAggregateId },
    Remove { result: PhysicalAggregateId },
    Clear,
    Elements,
}

impl PhysicalSetOp {}

#[derive(Debug, Clone, PartialEq)]
pub enum PhysicalInvocationCallee {
    Direct(CallableId),
    Mutable {
        target: CallableId,
        receiver: ArgumentTransfer,
        update: hew_types::ReceiverUpdate,
        recipe: PhysicalValueRecipe,
    },
    Dyn {
        access: DynAccess,
        receiver: ArgumentTransfer,
        slot: u32,
        method: hew_types::DefId,
        is_resumable: bool,
        signature: PhysicalCallSignature,
    },
    Indirect {
        receiver: ArgumentTransfer,
        specialization: Option<hew_sir::CallableSpecializationId>,
    },
}

impl PhysicalInvocationCallee {
    #[must_use]
    pub fn receiver(&self) -> Option<ArgumentTransfer> {
        match self {
            Self::Direct(_) => None,
            Self::Indirect { receiver, .. }
            | Self::Mutable { receiver, .. }
            | Self::Dyn { receiver, .. } => Some(*receiver),
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum PhysicalOp {
    /// One bounded element pipe. Unconsumed elements are released through
    /// the element recipe by whichever half closes last.
    StreamPipe {
        capacity: u32,
        stream: StorageId,
        sink: StorageId,
        element: PhysicalValueRecipe,
    },
    GeneratorMake {
        closure: ClosureId,
        callable: StorageId,
        dest: StorageId,
        yielded: PhysicalValueRecipe,
        returned: PhysicalValueRecipe,
        callable_slot_bytes: u64,
    },
    TaskScopeEnter {
        scope: hew_sir::TaskScopeId,
        parent: Option<hew_sir::TaskScopeId>,
        duration: Option<StorageId>,
    },
    TaskScopeClose {
        scope: hew_sir::TaskScopeId,
    },
    TaskInvoke {
        scope: hew_sir::TaskScopeId,
        callee: PhysicalInvocationCallee,
        args: Vec<ArgumentTransfer>,
        dest: StorageId,
        output: Option<PhysicalValueRecipe>,
        callable_slot_bytes: u64,
    },
    TaskSpawn {
        scope: hew_sir::TaskScopeId,
        callable: StorageId,
        dest: StorageId,
        /// Absent only for the uninhabited result of Task<!>.
        output: Option<PhysicalValueRecipe>,
        callable_slot_bytes: u64,
    },
    /// Static scheduling marker; dependencies alias existing storage.
    RegisterDefer {
        defer: DeferId,
        scope: DeferScopeId,
        dependencies: Vec<StorageId>,
    },
    FunctionMake {
        dest: StorageId,
        callee: CallableId,
    },
    ClosureMake {
        dest: StorageId,
        closure: ClosureId,
        fields: Vec<StorageId>,
    },
    GeneratorCoerce {
        dest: StorageId,
        source: StorageId,
    },
    CallableCoerce {
        dest: StorageId,
        source: StorageId,
        specialization: Option<hew_sir::CallableSpecializationId>,
    },
    /// Box the concrete value and pair it with its table's constant.
    DynMake {
        dest: StorageId,
        vtable: PhysicalVtableId,
        source: StorageId,
    },
    Const {
        dest: StorageId,
        value: PhysicalConst,
    },
    Unary {
        dest: StorageId,
        op: UnaryOp,
        source: StorageId,
    },
    Binary {
        dest: StorageId,
        op: BinaryOp,
        lhs: StorageId,
        rhs: StorageId,
    },
    Cast {
        dest: StorageId,
        source: StorageId,
        to: ResolvedTy,
    },
    TupleMake {
        dest: StorageId,
        elements: Vec<StorageId>,
    },
    TupleGet {
        dest: StorageId,
        tuple: StorageId,
        index: u32,
    },
    AggregateMake {
        dest: StorageId,
        fields: Vec<StorageId>,
        glue: PhysicalAggregateId,
    },
    /// Heap-backed fixed array construction with one shared element recipe.
    ArrayMake {
        dest: StorageId,
        fields: Vec<StorageId>,
        glue: PhysicalVectorId,
    },
    ArrayRepeat {
        dest: StorageId,
        seed: StorageId,
        glue: PhysicalVectorId,
    },
    AggregateProjectCopy {
        dest: StorageId,
        aggregate: StorageId,
        field: u32,
        glue: PhysicalAggregateId,
        action: CloneAction,
    },
    AggregateProjectBorrow {
        dest: StorageId,
        aggregate: StorageId,
        field: u32,
        glue: PhysicalAggregateId,
    },
    AggregateDestructure {
        aggregate: StorageId,
        fields: Vec<StorageId>,
        glue: PhysicalAggregateId,
    },
    VariantMake {
        dest: StorageId,
        variant: u32,
        fields: Vec<StorageId>,
        glue: PhysicalVariantId,
    },
    VariantIs {
        dest: StorageId,
        source: StorageId,
        variant: u32,
        glue: PhysicalVariantId,
    },
    VariantProjectCopy {
        dest: StorageId,
        source: StorageId,
        variant: u32,
        field: u32,
        glue: PhysicalVariantId,
        action: CloneAction,
    },
    VariantProjectBorrow {
        dest: StorageId,
        source: StorageId,
        variant: u32,
        field: u32,
        glue: PhysicalVariantId,
    },
    VariantDestructure {
        source: StorageId,
        variant: u32,
        fields: Vec<StorageId>,
        glue: PhysicalVariantId,
    },
    Transfer {
        dest: StorageId,
        source: StorageId,
    },
    Clone {
        dest: StorageId,
        source: StorageId,
        action: CloneAction,
    },
    Destroy {
        source: StorageId,
        action: DestroyAction,
        cleanup: PhysicalCleanup,
    },
    Borrow {
        dest: StorageId,
        source: StorageId,
    },
    EndBorrow {
        source: StorageId,
    },
    StorageLive {
        storage: StorageId,
    },
    Assign {
        dest: StorageId,
        source: StorageId,
        destroy_old: Option<DestroyAction>,
        cleanup: PhysicalCleanup,
    },
    StorageDead {
        storage: StorageId,
        destroy: Option<DestroyAction>,
        cleanup: PhysicalCleanup,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalEdge {
    pub target: BlockId,
    /// Parallel moves from predecessor storage into target block-argument
    /// storage. No clone is implicit in an edge transfer.
    pub transfers: Vec<(StorageId, StorageId)>,
    /// Initialization identities transferred in parallel with the payloads.
    pub leaf_transfers: Vec<(StorageId, StorageId)>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArgumentTransfer {
    Borrow(StorageId),
    BorrowMut(StorageId),
    Move(StorageId),
    Clone {
        source: StorageId,
        action: CloneAction,
    },
}

/// Physical ownership transfers paired with their target-realized carriers.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalArguments {
    transfers: Vec<ArgumentTransfer>,
    carriers: Vec<ParamCarrier>,
    value_witnesses: Vec<PhysicalValueRecipe>,
}

impl PhysicalArguments {
    pub(crate) fn new(
        transfers: Vec<ArgumentTransfer>,
        carriers: Vec<ParamCarrier>,
    ) -> Result<Self, PhysicalError> {
        if transfers.len() != carriers.len() {
            return Err(PhysicalError::new(
                "physical argument transfers and carriers differ in length",
            ));
        }
        Ok(Self {
            transfers,
            carriers,
            value_witnesses: Vec::new(),
        })
    }

    #[must_use]
    pub fn carriers(&self) -> &[ParamCarrier] {
        &self.carriers
    }

    pub(crate) fn with_value_witnesses(mut self, recipes: Vec<PhysicalValueRecipe>) -> Self {
        self.value_witnesses = recipes;
        self
    }

    #[must_use]
    pub fn value_witnesses(&self) -> &[PhysicalValueRecipe] {
        &self.value_witnesses
    }

    #[cfg(test)]
    pub(crate) fn transfers_mut(&mut self) -> &mut [ArgumentTransfer] {
        &mut self.transfers
    }
}

impl std::ops::Deref for PhysicalArguments {
    type Target = [ArgumentTransfer];

    fn deref(&self) -> &Self::Target {
        &self.transfers
    }
}

impl<'a> IntoIterator for &'a PhysicalArguments {
    type Item = &'a ArgumentTransfer;
    type IntoIter = std::slice::Iter<'a, ArgumentTransfer>;

    fn into_iter(self) -> Self::IntoIter {
        self.transfers.iter()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ReturnTransfer {
    Borrow(StorageId),
    Move(StorageId),
    Clone {
        source: StorageId,
        action: CloneAction,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalCheckedFailure {
    pub kind: TrapKind,
    pub edge: PhysicalEdge,
}

/// One exact successor of a consuming tagged-variant switch.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalVariantArm {
    pub variant: u32,
    pub fields: Vec<StorageId>,
    pub target: PhysicalEdge,
}

/// The physical carriers one runtime action's result needs, resolved against
/// this module's glue tables. Which shape an operation takes is its row's
/// `physical` form, so lowering never has to recognize the operation twice.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum PhysicalRuntimeCarrier {
    /// Nothing beyond the call's own storage.
    None,
    /// One tagged-variant result built in place.
    Variant(PhysicalVariantId),
    /// A `(receiver, Option<element>)` pair: the pair and its optional half.
    PairWithOption {
        pair: PhysicalAggregateId,
        option: PhysicalVariantId,
    },
    /// `Result<string, Utf8Error>`, with the error aggregate and the variant
    /// carrying its length.
    Utf8Decode {
        result: PhysicalVariantId,
        error: PhysicalAggregateId,
        error_len: PhysicalVariantId,
    },
    /// A `Result` over two variant glues.
    NodeResult {
        result: PhysicalVariantId,
        error: PhysicalVariantId,
    },
    Vector {
        operation: PhysicalVectorOp,
        glue: PhysicalVectorId,
    },
    Map {
        operation: PhysicalMapOp,
        glue: PhysicalMapId,
    },
    Set {
        operation: PhysicalSetOp,
        glue: PhysicalSetId,
    },
    /// The shared allocation's payload recipe and layout.
    SharedHandle(PhysicalSharedId),
    /// The borrowed operand's rendering recipe.
    StructuralFormat(PhysicalStructuralId),
}

/// One no-unwind runtime ABI operation: the verified SIR operation itself plus
/// the physical carriers its result needs. The emitter executes this; it never
/// selects ownership or failure behaviour from a linker symbol.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct PhysicalRuntimeAction {
    pub family: RuntimeCallFamily,
    pub carrier: PhysicalRuntimeCarrier,
}

impl PhysicalRuntimeAction {
    /// A runtime action needing no physical carrier.
    #[must_use]
    pub const fn direct(family: RuntimeCallFamily) -> Self {
        Self {
            family,
            carrier: PhysicalRuntimeCarrier::None,
        }
    }
}

/// Physical Result storage with its SIR-selected success and error cases,
/// and the `wire.DecodeError` type a failure decodes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalWireDecodeResult {
    pub glue: PhysicalVariantId,
    pub ok: u32,
    pub error: u32,
    pub error_ty: ResolvedTy,
}

/// Exact source slot selected before a checked construction executes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PhysicalManagedSource {
    Value(StorageId),
    AggregateField {
        source: StorageId,
        field: u32,
    },
    VariantField {
        source: StorageId,
        variant: u32,
        field: u32,
        glue: PhysicalVariantId,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalManagedInput {
    pub source: PhysicalManagedSource,
    pub ty: ResolvedTy,
    pub copies: u64,
    pub consume: bool,
}

/// Owning-stage storage plan. LLVM supplies addresses, never accounting policy.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalMaterialization {
    pub result: StorageId,
    /// `None` is canonical arithmetic overflow and refuses bounded acquisition.
    pub fresh_bytes: Option<u64>,
    /// The bytes substrate supplies its actual literal capacity policy.
    pub bytes_literal_length: Option<u32>,
    pub inputs: Vec<PhysicalManagedInput>,
    pub start_task: bool,
}

#[derive(Debug, Clone, PartialEq)]
pub enum PhysicalTerminator {
    /// Execute the already selected physical value construction only after
    /// its managed-storage acquisition succeeds. No input moves or result
    /// publication occur on the failure edge.
    Materialize {
        operations: Vec<PhysicalOp>,
        acquisition: PhysicalMaterialization,
        normal: PhysicalEdge,
        failure: PhysicalEdge,
    },
    /// Take the next element from the exclusively borrowed stream. `park`
    /// waits for an element or for the producer to finish; without it an empty
    /// stream produces `None` at once.
    StreamNext {
        park: bool,
        stream: ArgumentTransfer,
        element: PhysicalValueRecipe,
        /// Inner witness for `Result<bytes, IoError>`. Only transport backings
        /// use it. Pipes and generators move whole items.
        transport: Option<Box<PhysicalValueRecipe>>,
        result: StorageId,
        normal: PhysicalEdge,
        cancel: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    /// Transfer one element into the borrowed sink. The element is consumed
    /// on every exit; `closed` resumes after the consumer closed its half.
    /// `park` waits for capacity, and `refused` resumes when a socket write
    /// deadline passes, with `committed` holding the bytes of the item the OS
    /// took. Without `park` a full pipe resumes at once on `refused` and
    /// `committed` is absent.
    StreamSend {
        park: bool,
        sink: ArgumentTransfer,
        receiver: PhysicalValueRecipe,
        value: ArgumentTransfer,
        element: Box<PhysicalValueRecipe>,
        normal: PhysicalEdge,
        closed: PhysicalEdge,
        refused: PhysicalEdge,
        committed: Option<StorageId>,
        cancel: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    ActorAsk {
        actor: ActorId,
        message: u32,
        /// Admission behaviour when the destination mailbox is full: `Wait`
        /// parks the caller, `Reject` refuses the call.
        policy: hew_types::actor_delivery::SendPolicy,
        sealed: bool,
        args: Vec<ArgumentTransfer>,
        result: StorageId,
        normal: PhysicalEdge,
        cancel: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    TaskSelect {
        order: hew_sir::TaskSelectionOrder,
        sources: Vec<PhysicalSelectSource>,
        timeout: Option<StorageId>,
        result: StorageId,
        normal: PhysicalEdge,
        cancel: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    GeneratorYield {
        value: ArgumentTransfer,
        normal: PhysicalEdge,
        cancel: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    GeneratorNext {
        may_wait: bool,
        generator: ArgumentTransfer,
        result: StorageId,
        normal: PhysicalEdge,
        cancel: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    TaskAwait {
        task: ArgumentTransfer,
        result: Option<StorageId>,
        normal: Option<PhysicalEdge>,
        cancel: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    TaskScopeJoin {
        scope: hew_sir::TaskScopeId,
        mode: hew_sir::TaskScopeJoinMode,
        normal: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    /// Hand an `#[offload]` extern call to the blocking pool and suspend.
    /// Every input moves into the job's environment; cancellation resumes
    /// at once and leaves the environment for the job to release.
    Offload {
        function: hew_sir::OffloadId,
        args: Vec<ArgumentTransfer>,
        result: Option<StorageId>,
        normal: PhysicalEdge,
        cancel: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    ServiceAcquire {
        actor: ActorId,
        operation: hew_types::runtime_call::ServiceOp,
        args: Vec<ArgumentTransfer>,
        result: StorageId,
        normal: PhysicalEdge,
        cancel: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    SemaphoreAcquire {
        operation: hew_types::runtime_call::SemaphoreOp,
        args: Vec<ArgumentTransfer>,
        result: StorageId,
        normal: PhysicalEdge,
        cancel: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    /// Submit once, suspend without blocking, and drain resource loans before exit.
    NativeIo {
        operation: hew_types::runtime_call::AsyncIoOp,
        args: Vec<ArgumentTransfer>,
        result: StorageId,
        normal: PhysicalEdge,
        cancel: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    /// A structural scheduling poll with SIR-authored cancellation cleanup.
    /// At a function's entry it is also the stack check: a frame below the
    /// thread's stack limit leaves through `cancel` with a `StackOverflow`
    /// fault. For mandatory cleanup this edge carries only overflow.
    /// The scheduling poll cannot cancel the cleanup.
    Safepoint {
        normal: PhysicalEdge,
        cancel: Option<PhysicalEdge>,
        checks_stack: bool,
    },
    /// The entry check of a function that cannot suspend. A frame below the
    /// thread's stack limit leaves through `overflow` with an active
    /// `StackOverflow` fault and the entry safepoint's cancellation cleanup.
    StackCheck {
        normal: PhysicalEdge,
        overflow: PhysicalEdge,
    },
    Sleep {
        duration: StorageId,
        normal: PhysicalEdge,
        cancel: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    /// Suspend until a monotonic deadline. The operand is an `instant`;
    /// the runtime measures the remaining wait when it arms the timer.
    SleepUntil {
        deadline: StorageId,
        normal: PhysicalEdge,
        cancel: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    ActorCall {
        operation: hew_sir::ActorOperation,
        args: Vec<ArgumentTransfer>,
        result: Option<StorageId>,
        normal: PhysicalEdge,
        unwind: Option<PhysicalEdge>,
    },
    /// Park the optional active fault for a bounded cleanup body; `defer` is
    /// the source action it runs, or none for a receiver handback.
    EnterDefer {
        defer: Option<DeferId>,
        park: FaultParkId,
        body: PhysicalEdge,
    },
    FinishDefer {
        defer: Option<DeferId>,
        park: FaultParkId,
        next: PhysicalEdge,
    },
    CleanupDispatch {
        normal: PhysicalEdge,
        fault: PhysicalEdge,
    },
    RecoverFault {
        result: StorageId,
        glue: PhysicalVariantId,
        deadline_variant: u32,
        fault_variant: u32,
        normal: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    CheckedRaiseFault {
        kind: TrapKind,
        cleanup: PhysicalEdge,
    },
    IndirectCall {
        targets: hew_sir::CallableTargets,
        specialization: Option<hew_sir::CallableSpecializationId>,
        callee: ArgumentTransfer,
        signature: PhysicalCallSignature,
        args: Vec<ArgumentTransfer>,
        result: Option<StorageId>,
        normal: Option<PhysicalEdge>,
        unwind: Option<PhysicalEdge>,
    },
    /// Load one slot from the receiver's vtable and call through it.
    /// `word` is `VTABLE_PREFIX_WORDS + slot`.
    DynCall {
        access: DynAccess,
        /// The plain slot and the callback arguments jointly prove no wait.
        nonwaiting_application: bool,
        receiver: ArgumentTransfer,
        /// Completion ABI shared by every table implementing this method.
        is_resumable: bool,
        /// The table word holding the slot: the layout slot past the
        /// runtime prefix.
        word: u32,
        /// Exact method declaration expected at the selected slot.
        method: hew_types::DefId,
        signature: PhysicalCallSignature,
        args: Vec<ArgumentTransfer>,
        result: Option<StorageId>,
        normal: Option<PhysicalEdge>,
        unwind: Option<PhysicalEdge>,
    },
    Return {
        value: Option<ReturnTransfer>,
    },
    Goto(PhysicalEdge),
    Branch {
        condition: StorageId,
        then_target: PhysicalEdge,
        else_target: PhysicalEdge,
    },
    SwitchVariant {
        scrutinee: StorageId,
        glue: PhysicalVariantId,
        arms: Vec<PhysicalVariantArm>,
    },
    CheckedBinary {
        op: BinaryOp,
        lhs: StorageId,
        rhs: StorageId,
        result: StorageId,
        normal: PhysicalEdge,
        failures: Vec<PhysicalCheckedFailure>,
    },
    /// Calls use the module's fixed status/result/fault ABI. A non-zero status
    /// writes a non-null owned fault and enters `unwind`; a zero status enters
    /// `normal`, where `result` (when present) is initialized. Never-returning
    /// calls have neither result storage nor a normal edge; success is invalid.
    Call {
        /// The checker discharged the callback effects for this application.
        /// The callee can still use the resumable ABI for other applications.
        nonwaiting_application: bool,
        callee: CallableId,
        args: Vec<ArgumentTransfer>,
        result: Option<StorageId>,
        normal: Option<PhysicalEdge>,
        unwind: Option<PhysicalEdge>,
        /// A failing `var self` callee writes its receiver into the dual
        /// result's receiver field; the unwind edge finds it here.
        handback: Option<StorageId>,
    },
    /// Execute the exact selected value callback with borrowed slots. Success
    /// initializes the scalar result; failure owns a fault on the cleanup edge.
    WireCodec {
        codec: hew_types::Codec,
        plan: std::sync::Arc<hew_sir::SemWirePlans>,
        recipes: BTreeMap<ResolvedTy, PhysicalValueRecipe>,
        decode_result: Option<PhysicalWireDecodeResult>,
        args: Vec<ArgumentTransfer>,
        result: StorageId,
        normal: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    ValueCall {
        ty: ResolvedTy,
        capability: ValueCapability,
        args: Vec<ArgumentTransfer>,
        result: StorageId,
        normal: PhysicalEdge,
        unwind: PhysicalEdge,
    },
    /// A direct call to a declared C-ABI symbol through its declared
    /// signature. Argument transfers carry the ownership the `extern`
    /// declaration pinned; a C call has no fault ABI and no unwind edge.
    ExternCall {
        failure_domain: hew_types::CallableFailureDomain,
        symbol: String,
        /// Preserved declaration authority used by process entry setup.
        runtime_capability: Option<hew_types::ExternRuntimeCapability>,
        args: PhysicalArguments,
        result: Option<StorageId>,
        result_abi: PhysicalExternResultAbi,
        /// `Some(n)` for a C variadic callee: the first `n` arguments match
        /// its declared parameters and the rest pass through `...`, already
        /// carrying C's default argument promotions.
        c_variadic: Option<usize>,
        normal: PhysicalEdge,
    },
    /// A closed no-unwind runtime operation. Logical failures are explicit
    /// SIR-authored CFG edges and never become C unwinds.
    RuntimeCall {
        action: PhysicalRuntimeAction,
        args: PhysicalArguments,
        result: Option<StorageId>,
        normal: PhysicalEdge,
        failure: Option<PhysicalEdge>,
    },
    /// Copy the borrowed message into the active fault, then enter cleanup.
    Panic {
        message: ArgumentTransfer,
        assertion: Option<[ArgumentTransfer; 3]>,
        cleanup: PhysicalEdge,
    },
    Trap(TrapKind),
    /// Propagate the currently owned fault and non-zero status through this
    /// function's private `fault_out` and status result. A `var self` method
    /// first hands its receiver back through the dual result's receiver field.
    PropagateFault {
        handback: Option<StorageId>,
    },
    Unreachable,
}

#[derive(Debug, Clone, PartialEq)]
pub struct PhysicalBlock {
    pub id: BlockId,
    pub arguments: Vec<StorageId>,
    pub ops: Vec<PhysicalOp>,
    pub terminator: PhysicalTerminator,
}

impl PhysicalBlock {
    /// Static inventory, including operations on checked acquisition success.
    /// Availability and execution retain the terminator's two distinct paths.
    #[must_use]
    pub fn operations(&self) -> impl DoubleEndedIterator<Item = &PhysicalOp> {
        let checked = match &self.terminator {
            PhysicalTerminator::Materialize { operations, .. } => operations.as_slice(),
            _ => &[],
        };
        self.ops.iter().chain(checked)
    }

    pub fn operations_mut(&mut self) -> impl DoubleEndedIterator<Item = &mut PhysicalOp> {
        let checked = match &mut self.terminator {
            PhysicalTerminator::Materialize { operations, .. } => operations.as_mut_slice(),
            _ => &mut [],
        };
        self.ops.iter_mut().chain(checked)
    }
}

/// Local owned storage that can be initialized at an invocation's quiescent
/// entry. Derived by the same flow analysis that verifies initialization.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct PhysicalFrameRootPlan {
    pub slots: BTreeSet<StorageId>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct PhysicalFunction {
    pub callable: CallableId,
    pub entry: BlockId,
    pub parameters: Vec<StorageId>,
    pub storage: Vec<PhysicalStorage>,
    /// Verified root partitions and their target-realized projection paths.
    pub place_storage: BTreeMap<StorageId, PhysicalPlaceStorage>,
    pub frame_roots: PhysicalFrameRootPlan,
    pub blocks: Vec<PhysicalBlock>,
}

/// A checker proof belongs to one application, including its callback
/// operands. A different call to the same body can wait.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum NonwaitingApplication {
    Direct(CallableId, Vec<ArgumentTransfer>),
    Dynamic(hew_types::DefId, ArgumentTransfer, Vec<ArgumentTransfer>),
}

pub(super) type NonwaitingApplications = BTreeMap<(CallableId, BlockId), NonwaitingApplication>;

#[derive(Debug, Clone, PartialEq)]
pub struct PhysicalModule {
    pub(super) nonwaiting: NonwaitingApplications,
    pub c_abi: hew_types::c_abi::SourceCAbi,
    pub coverage: hew_sir::CoveragePlan,
    pub actors: Vec<hew_sir::SemActor>,
    pub supervisors: Vec<hew_sir::SemSupervisor>,
    pub actor_recipes: BTreeMap<ResolvedTy, PhysicalValueRecipe>,
    pub managed_types: BTreeMap<ResolvedTy, PhysicalManagedType>,
    pub resources: Vec<PhysicalResourceDescriptor>,
    pub value_capabilities:
        BTreeMap<(ResolvedTy, hew_types::ValueCapability), PhysicalValueCapability>,
    pub target: PhysicalTarget,
    pub closures: Vec<PhysicalClosure>,
    pub callable_specializations: Vec<Vec<ResolvedTy>>,
    pub vtables: Vec<PhysicalVtable>,
    /// `#[offload]` externs, indexed by [`hew_sir::OffloadId`].
    pub offloads: Vec<PhysicalOffload>,
    pub environment_glue: Vec<PhysicalEnvironmentGlue>,
    pub aggregate_glue: Vec<PhysicalAggregateGlue>,
    pub variant_glue: Vec<PhysicalVariantGlue>,
    pub vector_glue: Vec<PhysicalVectorGlue>,
    pub map_glue: Vec<PhysicalMapGlue>,
    pub set_glue: Vec<PhysicalSetGlue>,
    pub shared_glue: Vec<PhysicalSharedGlue>,
    /// Rendering recipes for every type reached by `f"{v:?}"`, in identity
    /// order. Empty when the module renders nothing structurally.
    pub structural_glue: Vec<PhysicalStructuralGlue>,
    /// What releasing each glue identity does: whether it runs user-visible
    /// action, so the runtime may walk it iteratively instead of nesting a
    /// native frame per level, and whether it can raise a fault the enclosing
    /// frame must own.
    pub releases: ReleaseEffects,
    /// Checker-owned semantic facts retained to verify physical recipes.
    /// Lowering derives recipes from the SIR module's facts; consumers execute
    /// those explicit recipes rather than reclassifying types.
    pub(crate) type_facts: BTreeMap<TypeInstanceKey, hew_types::TypeFacts>,
    pub callables: Vec<PhysicalCallable>,
    pub functions: Vec<PhysicalFunction>,
    pub entry_callable: Option<CallableId>,
    pub entry_exit_plan: Option<EntryExitPlan>,
    /// Ordered checker-selected test entries and their typed exit actions.
    pub test_entries: Vec<hew_sir::SemTestEntry>,
    pub string_literals: BTreeMap<hew_sir::StringLiteralId, String>,
    pub bytes_literals: BTreeMap<hew_sir::BytesLiteralId, Vec<u8>>,
    /// Regex-literal patterns in slot order; each is compiled once into the
    /// module's handle array and selected by index at a match arm.
    pub regex_patterns: Vec<String>,
    /// Source attribution for `hew build -g`.
    pub debug: PhysicalDebug,
    /// The compilation's declaration table: every `DefId` in the module
    /// indexes it.
    pub defs: std::sync::Arc<hew_types::DefTable>,
}

impl PhysicalModule {
    /// Look up the concrete target layout row for `ty`, failing closed when
    /// absent.
    ///
    /// # Errors
    ///
    /// Returns an error when the module's target has no concrete layout for
    /// `ty`.
    pub fn layout(&self, ty: &ResolvedTy) -> Result<&PhysicalLayout, PhysicalError> {
        self.target.row(ty)
    }

    /// Occupancy bytes follow the state value and retain declaration indices.
    /// Trailing fields with no cleanup or managed children need no storage.
    #[must_use]
    pub fn actor_state_flag_count(&self, actor: &hew_sir::SemActor) -> usize {
        actor
            .fields
            .iter()
            .rposition(|field| self.managed_types[&field.ty].tracks_occupancy())
            .map_or(0, |index| index + 1)
    }

    #[must_use]
    pub fn actor_message_tracks_occupancy(&self, handler: &hew_sir::SemActorHandler) -> bool {
        handler
            .params
            .iter()
            .any(|ty| self.managed_types[ty].tracks_occupancy())
    }
}

pub use hew_sir::{SemDebugScope, SemSourceSite, ROOT_FILE};

/// Source attribution carried for native debug metadata and the always-emitted
/// source, site and function tables.
///
/// Every fact here is projected from SIR during lowering: codegen reads it and
/// decides nothing about naming or attribution. Each body, scope and site
/// names the file it indexes, a key of [`Self::files`].
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct PhysicalDebug {
    /// Every source file a body indexes, by file span index. The sole source
    /// of `DIFile` records and of the image's `__hew_file_table`.
    pub files: BTreeMap<u32, PhysicalSourceFile>,
    /// Every distinct terminator site of an attributed body, sorted. A site's
    /// position here is the id `hew_fault_set_site` receives and the index of
    /// its `__hew_site_table` entry.
    pub fault_sites: Vec<hew_sir::SemSourceSite>,
    /// Lexical blocks of every attributed file, in HIR scope order.
    pub scopes: Vec<hew_sir::SemDebugScope>,
    pub functions: BTreeMap<CallableId, PhysicalDebugFunction>,
    /// The display name of every callable, from [`super::debug_names`].
    pub names: BTreeMap<CallableId, super::debug_names::DisplayName>,
    /// Source field names of each concrete record, in declaration order.
    pub records: BTreeMap<ResolvedTy, Vec<PhysicalDebugField>>,
    /// Source variant names of each concrete enum, in declaration (tag) order.
    pub enums: BTreeMap<ResolvedTy, Vec<PhysicalDebugVariant>>,
}

impl PhysicalDebug {
    /// The site id of `site`, when it is a fault site of this module.
    #[must_use]
    pub fn fault_site_id(&self, site: hew_sir::SemSourceSite) -> Option<u32> {
        self.fault_sites
            .binary_search(&site)
            .ok()
            .and_then(|index| u32::try_from(index).ok())
    }
}

/// One source file as debuggers and the runtime see it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalSourceFile {
    /// Canonical absolute source path.
    pub path: std::path::PathBuf,
    /// Source path under the debugger's path-remapping policy.
    pub debug_path: std::path::PathBuf,
    /// The spelling shown to people and stored in the image's file table: the
    /// trimmed path under `--trim-paths`, otherwise the path as given.
    pub display: String,
    /// MD5 of the file's bytes, the `DIFile` checksum.
    pub md5: [u8; 16],
    /// Byte offset of every line start, the first being 0.
    pub line_starts: Vec<u32>,
    /// Offsets of UTF-8 continuation bytes, for source-character columns.
    pub continuation_bytes: Vec<u32>,
    /// Source length in bytes, capped at the representable offset limit.
    pub byte_len: u32,
}

impl PhysicalSourceFile {
    /// Measure `text`, the bytes of the file at `path`.
    #[must_use]
    pub fn new(path: std::path::PathBuf, display: String, text: &str) -> Self {
        use md5::Digest;
        Self {
            debug_path: path.clone(),
            path,
            display,
            md5: md5::Md5::digest(text.as_bytes()).into(),
            line_starts: hew_debug_abi::line_starts(text),
            continuation_bytes: text
                .bytes()
                .enumerate()
                .filter(|(_, byte)| byte & 0xc0 == 0x80)
                .filter_map(|(offset, _)| u32::try_from(offset).ok())
                .collect(),
            byte_len: u32::try_from(text.len()).unwrap_or(u32::MAX),
        }
    }

    /// One-based Unicode-scalar column of a source byte offset.
    #[must_use]
    pub fn column(&self, offset: u32) -> Option<u32> {
        if offset > self.byte_len || self.continuation_bytes.binary_search(&offset).is_ok() {
            return None;
        }
        let line = self
            .line_starts
            .partition_point(|start| *start <= offset)
            .checked_sub(1)?;
        let start = self.line_starts[line];
        let before = self
            .continuation_bytes
            .partition_point(|byte| *byte < offset);
        let prior = self
            .continuation_bytes
            .partition_point(|byte| *byte < start);
        let Ok(continuation_count) = u32::try_from(before - prior) else {
            return None;
        };
        offset
            .checked_sub(start)?
            .checked_sub(continuation_count)?
            .checked_add(1)
    }

    /// One-based line of `offset`.
    #[must_use]
    pub fn line(&self, offset: u32) -> u32 {
        hew_debug_abi::line_of(&self.line_starts, offset)
    }
}

/// One aggregate or variant-payload field as the source spells it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalDebugField {
    pub name: String,
    pub ty: ResolvedTy,
}

/// One enum variant as the source spells it. Its position in the enum's row is
/// its tag value.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalDebugVariant {
    pub name: String,
    /// Whether the payload is positional, named or absent: a tuple variant's
    /// field names are synthesized positions.
    pub kind: hew_sir::SemVariantKind,
    pub fields: Vec<PhysicalDebugField>,
}

pub(crate) fn debug_field(field: &hew_sir::SemAggregateField) -> PhysicalDebugField {
    PhysicalDebugField {
        name: field.name.clone(),
        ty: field.ty.clone(),
    }
}

pub(crate) fn debug_variant_field(field: &hew_sir::SemVariantField) -> PhysicalDebugField {
    PhysicalDebugField {
        name: field.name.clone(),
        ty: field.ty.clone(),
    }
}

/// One body's source name, declaration point, named locals and op attribution.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct PhysicalDebugFunction {
    pub name: String,
    /// The file `decl`, `end`, `sites` and every local's `decl` index: a key
    /// of [`PhysicalDebug::files`].
    pub file: u32,
    /// Byte offset where the declaration begins.
    pub decl: u32,
    /// Byte offset just past the declaration, bounding the body's scopes.
    pub end: u32,
    /// Named source locals by the storage that realizes them.
    pub locals: BTreeMap<StorageId, PhysicalDebugLocal>,
    /// Frame-backed source storage initialized on every incoming path.
    pub available: PhysicalDebugAvailability,
    /// The locals that start or stop holding a value after an op, by block and
    /// index within the block. Sparse: only an op that changes the set.
    pub changes: BTreeMap<(BlockId, u32), PhysicalDebugChange>,
    /// Source byte of each physical op, by block and index within the block.
    /// Sparse: an op lowered from a synthesized operation has no source point.
    pub sites: BTreeMap<(BlockId, u32), u32>,
}

/// Source storage that gains or loses its value across one op.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct PhysicalDebugChange {
    /// Certified initialized on every path after the op, and not before.
    pub bound: Vec<StorageId>,
    /// Initialized before the op on every path, and not after.
    pub ended: Vec<StorageId>,
}

/// Frame-backed source storage certified initialized at each reachable block's entry.
pub type PhysicalDebugAvailability = BTreeMap<BlockId, BTreeSet<StorageId>>;

/// One source binding and the storage that realizes it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalDebugLocal {
    pub name: String,
    /// Byte offset of the binding that names this storage.
    pub decl: u32,
    /// One-based position when this storage realizes a parameter.
    pub parameter: Option<u32>,
}

/// Immutable evidence that physical MIR passed its structural verifier.
#[derive(Debug, Clone, PartialEq)]
pub struct VerifiedPhysicalModule(pub(crate) PhysicalModule);

impl VerifiedPhysicalModule {
    #[must_use]
    pub const fn module(&self) -> &PhysicalModule {
        &self.0
    }

    /// Explicitly discard verification before applying a transform.
    #[must_use]
    pub fn into_unverified(self) -> PhysicalModule {
        self.0
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalError {
    pub message: String,
}

impl PhysicalError {
    pub(crate) fn new(message: impl Into<String>) -> Self {
        Self {
            message: message.into(),
        }
    }
}

impl std::fmt::Display for PhysicalError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str(&self.message)
    }
}

impl std::error::Error for PhysicalError {}

#[cfg(test)]
mod debug_table_tests {
    use super::*;

    #[test]
    fn source_columns_count_characters_and_reject_mid_codepoint_offsets() {
        let text = "first\né🦀x\n";
        let file = PhysicalSourceFile::new("source.hew".into(), "source.hew".into(), text);
        let x = u32::try_from(text.find('x').unwrap()).unwrap();
        assert_eq!(file.line(x), 2);
        assert_eq!(file.column(x), Some(3));
        assert_eq!(file.column(7), None);
        assert_eq!(file.column(u32::try_from(text.len() + 1).unwrap()), None);
    }

    #[test]
    fn source_file_measures_lines_and_checksum() {
        let file = PhysicalSourceFile::new(
            std::path::PathBuf::from("/src/app/main.hew"),
            "main.hew".to_owned(),
            "fn main() {\n    println(1);\n}\n",
        );
        assert_eq!(file.line_starts, [0, 12, 28, 30]);
        assert_eq!(file.line(0), 1);
        assert_eq!(file.line(16), 2);
        assert_eq!(file.line(28), 3);
        // MD5 of the exact bytes, as `md5sum` reports it.
        assert_eq!(
            file.md5,
            [
                0x00, 0x34, 0x6f, 0x88, 0xac, 0x7a, 0x8d, 0x18, 0x20, 0xe9, 0xa8, 0x22, 0x0e, 0x78,
                0x05, 0x69
            ]
        );
    }

    #[test]
    fn fault_site_ids_index_the_sorted_site_table() {
        let site = |file, offset| SemSourceSite { file, offset };
        let debug = PhysicalDebug {
            fault_sites: vec![site(0, 4), site(0, 90), site(3, 4)],
            ..PhysicalDebug::default()
        };
        assert_eq!(debug.fault_site_id(site(0, 4)), Some(0));
        assert_eq!(debug.fault_site_id(site(3, 4)), Some(2));
        assert_eq!(debug.fault_site_id(site(1, 4)), None);
    }

    #[test]
    fn inline_plain_access_matches_plain_non_empty_layouts_only() {
        let plain_glue = PhysicalVectorGlue {
            id: PhysicalVectorId(0),
            ty: ResolvedTy::named_builtin(hew_types::BuiltinType::Vec, vec![ResolvedTy::I64]),
            element: PhysicalValueRecipe {
                ty: ResolvedTy::I64,
                own: OwnKind::None,
                clone: Some(CloneAction::Bitwise),
                destroy: None,
            },
        };
        let scalar = PhysicalLayout {
            size: 8,
            align: 8,
            repr: PhysicalRepr::Integer { bits: 64 },
        };
        let padded_struct = PhysicalLayout {
            size: 24,
            align: 8,
            repr: PhysicalRepr::Struct(vec![
                PhysicalLayout {
                    size: 1,
                    align: 1,
                    repr: PhysicalRepr::Integer { bits: 8 },
                },
                scalar.clone(),
                PhysicalLayout {
                    size: 1,
                    align: 1,
                    repr: PhysicalRepr::Integer { bits: 8 },
                },
            ]),
        };
        let zero_sized = PhysicalLayout {
            size: 0,
            align: 1,
            repr: PhysicalRepr::Unit,
        };
        let bad_stride = PhysicalLayout {
            size: 10,
            align: 8,
            repr: PhysicalRepr::Struct(vec![]),
        };
        assert!(plain_glue.has_inline_plain_access(&scalar));
        assert!(plain_glue.has_inline_plain_access(&padded_struct));
        assert!(!plain_glue.has_inline_plain_access(&zero_sized));
        assert!(!plain_glue.has_inline_plain_access(&bad_stride));

        let owned_glue = PhysicalVectorGlue {
            element: PhysicalValueRecipe {
                own: OwnKind::Owned,
                ..plain_glue.element.clone()
            },
            ..plain_glue.clone()
        };
        assert!(!owned_glue.has_inline_plain_access(&padded_struct));

        let authored_clone_glue = PhysicalVectorGlue {
            element: PhysicalValueRecipe {
                clone: Some(CloneAction::User(CallableId(0))),
                ..plain_glue.element.clone()
            },
            ..plain_glue.clone()
        };
        assert!(!authored_clone_glue.has_inline_plain_access(&padded_struct));

        let non_cloneable_glue = PhysicalVectorGlue {
            element: PhysicalValueRecipe {
                clone: None,
                ..plain_glue.element.clone()
            },
            ..plain_glue.clone()
        };
        assert!(!non_cloneable_glue.has_inline_plain_access(&padded_struct));

        let destructible_glue = PhysicalVectorGlue {
            element: PhysicalValueRecipe {
                destroy: Some(DestroyAction::StringRelease),
                ..plain_glue.element.clone()
            },
            ..plain_glue
        };
        assert!(!destructible_glue.has_inline_plain_access(&padded_struct));
    }
}
