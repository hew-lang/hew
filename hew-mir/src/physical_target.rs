//! Pure target representation and layout realization from target primitive scalars.
//!
//! LLVM supplies only target primitive scalar sizes and alignments (plus the
//! target triple and data-layout string) through [`TargetScalars`]. All Hew
//! physical representation choices — primitive carriers, aggregate/tuple
//! structs, variant tag widths and payload carriers, case-count limits,
//! closure environment masks, and C `#[repr(C)]` record layouts — are pure
//! functions of those scalars and the semantic or C shapes in `hew-mir`.

use super::{
    collection_type_arguments, encoding_format, validate_array_allocation, BTreeMap, BTreeSet,
    BuiltinType, PhysicalAggregateDescriptor, PhysicalError, PhysicalLayout, PhysicalRepr,
    PhysicalResourceDescriptor, PhysicalTarget, PhysicalTypeInventory, PhysicalVariantDescriptor,
    PhysicalVariantLayout, ResolvedTy,
};

/// Maximum number of cases a tagged variant can encode (16-bit tag).
pub const MAX_VARIANT_CASES: usize = 65_536;

/// ABI size and alignment of one target primitive scalar or realized layout.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TargetScalarLayout {
    pub size: u64,
    pub align: u32,
}

impl TargetScalarLayout {
    fn valid(self) -> bool {
        self.size > 0
            && self.align > 0
            && self.align.is_power_of_two()
            && self.size.is_multiple_of(u64::from(self.align))
    }
}

/// Target-independent description of one field inside a C `#[repr(C)]` record.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CFieldRepr {
    Pointer,
    I8,
    I16,
    I32,
    I64,
    I128,
    Isize,
    F32,
    F64,
    Array { element: Box<CFieldRepr>, len: u32 },
    Struct(Vec<CFieldRepr>),
}

/// Target-realized layout and per-field byte offsets for a C `#[repr(C)]` record.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CRecordLayout {
    pub layout: PhysicalLayout,
    pub field_offsets: Vec<u64>,
}

/// Runtime C field carriers before target layout.
#[derive(Debug, Clone, Copy)]
pub enum CFieldKind {
    Pointer,
    Bool,
    I8,
    U8,
    I16,
    U16,
    I32,
    I64,
    Word,
    F32,
    F64,
    Array(&'static CFieldKind, u32),
    Record(&'static CRecord),
}

impl CFieldKind {
    fn repr(self) -> CFieldRepr {
        match self {
            Self::Pointer => CFieldRepr::Pointer,
            Self::Bool | Self::I8 | Self::U8 => CFieldRepr::I8,
            Self::I16 | Self::U16 => CFieldRepr::I16,
            Self::I32 => CFieldRepr::I32,
            Self::I64 => CFieldRepr::I64,
            Self::Word => CFieldRepr::Isize,
            Self::F32 => CFieldRepr::F32,
            Self::F64 => CFieldRepr::F64,
            Self::Array(element, len) => CFieldRepr::Array {
                element: Box::new(element.repr()),
                len,
            },
            Self::Record(record) => CFieldRepr::Struct(record.field_reprs()),
        }
    }
}

/// The field declaration of a runtime C record.
#[derive(Debug, Clone, Copy)]
pub struct CRecord {
    name: &'static str,
    fields: &'static [(&'static str, CFieldKind)],
}

impl CRecord {
    /// Construct a record description from its declaration-ordered fields.
    #[must_use]
    pub const fn new(name: &'static str, fields: &'static [(&'static str, CFieldKind)]) -> Self {
        Self { name, fields }
    }

    /// Name of the runtime record.
    #[must_use]
    pub const fn name(self) -> &'static str {
        self.name
    }

    /// Number of fields in declaration order.
    #[must_use]
    #[expect(
        clippy::cast_possible_truncation,
        reason = "generated C records have fewer than 2^32 fields"
    )]
    pub const fn field_count(self) -> u32 {
        self.fields.len() as u32
    }

    /// The field name at its C declaration index.
    #[must_use]
    pub fn field_name(self, index: u32) -> &'static str {
        self.fields[index as usize].0
    }

    fn field_reprs(self) -> Vec<CFieldRepr> {
        self.fields.iter().map(|(_, field)| field.repr()).collect()
    }

    /// Realize this record for the compilation target.
    ///
    /// # Errors
    /// Returns a physical error for invalid target scalars or layout overflow.
    pub fn layout(self, scalars: &TargetScalars) -> Result<CRecordLayout, PhysicalError> {
        scalars.c_record_layout(&self.field_reprs())
    }
}
/// Runtime C records generated from the Rust source.
#[path = "generated_c_records.rs"]
pub mod c_records;

/// Target primitive scalar sizes and alignments supplied by LLVM `TargetData`.
///
/// Codegen populates this descriptor once per target machine using only
/// primitive `TargetData` queries. `hew-mir` uses it to realize every Hew
/// physical layout and C `#[repr(C)]` record layout deterministically without
/// querying LLVM per composite type or embedding host `offset_of!` values.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TargetScalars {
    pub triple: String,
    pub data_layout: String,
    pub pointer_width: hew_types::PointerWidth,
    pub pointer: TargetScalarLayout,
    pub i8: TargetScalarLayout,
    pub i16: TargetScalarLayout,
    pub i32: TargetScalarLayout,
    pub i64: TargetScalarLayout,
    pub i128: Option<TargetScalarLayout>,
    pub f32: TargetScalarLayout,
    pub f64: TargetScalarLayout,
}

impl TargetScalars {
    /// Validate that every primitive scalar descriptor satisfies ABI invariants.
    ///
    /// # Errors
    /// Returns a [`PhysicalError`] if the triple or data-layout string is empty,
    /// the pointer width disagrees with `pointer.size`, or any scalar has
    /// invalid size or non-power-of-two alignment.
    pub fn validate(&self) -> Result<(), PhysicalError> {
        if self.triple.is_empty() || self.data_layout.is_empty() {
            return Err(PhysicalError::new(
                "target scalar descriptor requires a triple and data layout",
            ));
        }
        if !self.pointer.valid() || self.pointer.size != self.pointer_width.bytes() {
            return Err(PhysicalError::new(
                "target pointer scalar disagrees with declared pointer width or alignment",
            ));
        }
        for (name, scalar) in [
            ("i8", self.i8),
            ("i16", self.i16),
            ("i32", self.i32),
            ("i64", self.i64),
            ("f32", self.f32),
            ("f64", self.f64),
        ] {
            if !scalar.valid() {
                return Err(PhysicalError::new(format!(
                    "target scalar `{name}` has invalid size {} or alignment {}",
                    scalar.size, scalar.align
                )));
            }
        }
        if let Some(i128_scalar) = self.i128 {
            if !i128_scalar.valid() {
                return Err(PhysicalError::new(format!(
                    "target scalar `i128` has invalid size {} or alignment {}",
                    i128_scalar.size, i128_scalar.align
                )));
            }
        }
        Ok(())
    }

    /// Target pointer width in bits (`32` or `64`).
    #[must_use]
    pub const fn pointer_bits(&self) -> u16 {
        self.pointer_width.bits() as u16
    }

    /// Realize the target layout for a machine pointer.
    #[must_use]
    pub fn pointer_layout(&self) -> PhysicalLayout {
        PhysicalLayout {
            size: self.pointer.size,
            align: self.pointer.align,
            repr: PhysicalRepr::Pointer,
        }
    }

    /// Realize the target layout for a zero-sized unit carrier.
    #[must_use]
    pub fn unit_layout() -> PhysicalLayout {
        PhysicalLayout {
            size: 0,
            align: 1,
            repr: PhysicalRepr::Unit,
        }
    }

    /// Realize the target layout for an integer of `bits` width.
    ///
    /// # Errors
    /// Returns a [`PhysicalError`] when `bits` is not a supported scalar width
    /// on this target.
    pub fn integer_layout(&self, bits: u16) -> Result<PhysicalLayout, PhysicalError> {
        let scalar = match bits {
            8 => self.i8,
            16 => self.i16,
            32 => self.i32,
            64 => self.i64,
            128 => self.i128.ok_or_else(|| {
                PhysicalError::new("target scalar descriptor has no 128-bit integer layout")
            })?,
            _ => {
                return Err(PhysicalError::new(format!(
                    "unsupported physical integer width {bits}"
                )));
            }
        };
        Ok(PhysicalLayout {
            size: scalar.size,
            align: scalar.align,
            repr: PhysicalRepr::Integer { bits },
        })
    }

    /// Realize the target layout for an IEEE float of `bits` width.
    ///
    /// # Errors
    /// Returns a [`PhysicalError`] when `bits` is not `32` or `64`.
    pub fn float_layout(&self, bits: u16) -> Result<PhysicalLayout, PhysicalError> {
        let scalar = match bits {
            32 => self.f32,
            64 => self.f64,
            _ => {
                return Err(PhysicalError::new(format!(
                    "unsupported physical float width {bits}"
                )));
            }
        };
        Ok(PhysicalLayout {
            size: scalar.size,
            align: scalar.align,
            repr: PhysicalRepr::Float { bits },
        })
    }

    /// Realize a non-packed C/LLVM struct layout and compute each field's byte offset.
    ///
    /// # Errors
    /// Returns a [`PhysicalError`] if any field alignment is zero or struct
    /// size overflows `u64`.
    pub fn struct_layout_with_offsets(
        fields: Vec<PhysicalLayout>,
    ) -> Result<(PhysicalLayout, Vec<u64>), PhysicalError> {
        let mut offsets = Vec::with_capacity(fields.len());
        let mut cursor = 0_u64;
        let mut align = 1_u32;
        for field in &fields {
            if field.align == 0 || !field.align.is_power_of_two() {
                return Err(PhysicalError::new(
                    "physical struct field has an invalid alignment",
                ));
            }
            cursor = cursor
                .checked_next_multiple_of(u64::from(field.align))
                .ok_or_else(|| PhysicalError::new("physical struct offset overflow"))?;
            offsets.push(cursor);
            cursor = cursor
                .checked_add(field.size)
                .ok_or_else(|| PhysicalError::new("physical struct size overflow"))?;
            align = align.max(field.align);
        }
        let size = cursor
            .checked_next_multiple_of(u64::from(align))
            .ok_or_else(|| PhysicalError::new("physical struct tail-padding overflow"))?;
        Ok((
            PhysicalLayout {
                size,
                align,
                repr: PhysicalRepr::Struct(fields),
            },
            offsets,
        ))
    }

    /// Realize a non-packed C/LLVM struct layout.
    ///
    /// # Errors
    /// Returns a [`PhysicalError`] on invalid field alignment or size overflow.
    pub fn struct_layout(
        &self,
        fields: Vec<PhysicalLayout>,
    ) -> Result<PhysicalLayout, PhysicalError> {
        let _ = self;
        Self::struct_layout_with_offsets(fields).map(|(layout, _)| layout)
    }

    /// Realize a fixed-length C/LLVM array layout `[len x element]`.
    ///
    /// # Errors
    /// Returns a [`PhysicalError`] on invalid element alignment or size overflow.
    pub fn array_layout(
        &self,
        element: PhysicalLayout,
        len: u32,
    ) -> Result<PhysicalLayout, PhysicalError> {
        let _ = self;
        if element.align == 0 || !element.align.is_power_of_two() {
            return Err(PhysicalError::new(
                "physical array element has an invalid alignment",
            ));
        }
        let align = element.align;
        let stride = element
            .size
            .checked_next_multiple_of(u64::from(align))
            .ok_or_else(|| PhysicalError::new("physical array element stride overflow"))?;
        let size = stride
            .checked_mul(u64::from(len))
            .ok_or_else(|| PhysicalError::new("physical array size overflow"))?;
        Ok(PhysicalLayout {
            size,
            align,
            repr: PhysicalRepr::Array {
                element: Box::new(element),
                len,
            },
        })
    }

    /// Realize a single C `#[repr(C)]` field description for this target.
    ///
    /// # Errors
    /// Returns a [`PhysicalError`] if any scalar width is unsupported or a
    /// nested struct/array layout overflows.
    pub fn c_field_layout(&self, field: &CFieldRepr) -> Result<PhysicalLayout, PhysicalError> {
        match field {
            CFieldRepr::Pointer => Ok(self.pointer_layout()),
            CFieldRepr::I8 => self.integer_layout(8),
            CFieldRepr::I16 => self.integer_layout(16),
            CFieldRepr::I32 => self.integer_layout(32),
            CFieldRepr::I64 => self.integer_layout(64),
            CFieldRepr::I128 => self.integer_layout(128),
            CFieldRepr::Isize => self.integer_layout(self.pointer_bits()),
            CFieldRepr::F32 => self.float_layout(32),
            CFieldRepr::F64 => self.float_layout(64),
            CFieldRepr::Array { element, len } => {
                let element_layout = self.c_field_layout(element)?;
                self.array_layout(element_layout, *len)
            }
            CFieldRepr::Struct(fields) => {
                let layouts = fields
                    .iter()
                    .map(|item| self.c_field_layout(item))
                    .collect::<Result<Vec<_>, _>>()?;
                self.struct_layout(layouts)
            }
        }
    }

    /// Realize a C `#[repr(C)]` record layout and its exact target field offsets.
    ///
    /// # Errors
    /// Returns a [`PhysicalError`] if any field cannot be realized or overflows.
    pub fn c_record_layout(&self, fields: &[CFieldRepr]) -> Result<CRecordLayout, PhysicalError> {
        self.validate()?;
        let field_layouts = fields
            .iter()
            .map(|field| self.c_field_layout(field))
            .collect::<Result<Vec<_>, _>>()?;
        let (layout, field_offsets) = Self::struct_layout_with_offsets(field_layouts)?;
        Ok(CRecordLayout {
            layout,
            field_offsets,
        })
    }

    /// Canonical 64-bit native scalar descriptor for pure unit/property tests.
    #[cfg(test)]
    #[must_use]
    pub fn test_64() -> Self {
        Self {
            triple: "x86_64-unknown-linux-gnu".to_owned(),
            data_layout:
                "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-f80:128-n8:16:32:64-S128"
                    .to_owned(),
            pointer_width: hew_types::PointerWidth::Bits64,
            pointer: TargetScalarLayout { size: 8, align: 8 },
            i8: TargetScalarLayout { size: 1, align: 1 },
            i16: TargetScalarLayout { size: 2, align: 2 },
            i32: TargetScalarLayout { size: 4, align: 4 },
            i64: TargetScalarLayout { size: 8, align: 8 },
            i128: Some(TargetScalarLayout {
                size: 16,
                align: 16,
            }),
            f32: TargetScalarLayout { size: 4, align: 4 },
            f64: TargetScalarLayout { size: 8, align: 8 },
        }
    }

    /// Canonical 32-bit WASI/wasm32 scalar descriptor for pure unit/property tests.
    #[cfg(test)]
    #[must_use]
    pub fn test_32() -> Self {
        Self {
            triple: "wasm32-wasip1".to_owned(),
            data_layout: "e-m:e-p:32:32-p10:8:8-p20:8:8-i64:64-i128:128-n32:64-S128-ni:1:10:20"
                .to_owned(),
            pointer_width: hew_types::PointerWidth::Bits32,
            pointer: TargetScalarLayout { size: 4, align: 4 },
            i8: TargetScalarLayout { size: 1, align: 1 },
            i16: TargetScalarLayout { size: 2, align: 2 },
            i32: TargetScalarLayout { size: 4, align: 4 },
            i64: TargetScalarLayout { size: 8, align: 8 },
            i128: Some(TargetScalarLayout {
                size: 16,
                align: 16,
            }),
            f32: TargetScalarLayout { size: 4, align: 4 },
            f64: TargetScalarLayout { size: 8, align: 8 },
        }
    }
}

/// Select the minimal integer tag width in bits for a tagged variant type.
///
/// An indirect enum keeps one tag that names no case, for a node whose copy
/// has not been filled in yet.
///
/// # Errors
/// Refuses variants with more than [`MAX_VARIANT_CASES`] (`65,536`) cases.
pub fn variant_tag_bits(
    case_count: usize,
    is_indirect: bool,
    ty: &ResolvedTy,
) -> Result<u16, PhysicalError> {
    match case_count {
        0..=255 => Ok(8),
        256 if !is_indirect => Ok(8),
        MAX_VARIANT_CASES if is_indirect => Err(PhysicalError::new(format!(
            "physical variant `{}` has too many cases to be indirect",
            ty.user_facing()
        ))),
        256..=MAX_VARIANT_CASES => Ok(16),
        count => Err(PhysicalError::new(format!(
            "physical variant `{}` has unsupported case count {count}",
            ty.user_facing()
        ))),
    }
}

/// Canonical list of primitive semantic types always registered on every target.
#[must_use]
pub fn primitive_types() -> Vec<ResolvedTy> {
    vec![
        ResolvedTy::I8,
        ResolvedTy::I16,
        ResolvedTy::I32,
        ResolvedTy::I64,
        ResolvedTy::U8,
        ResolvedTy::U16,
        ResolvedTy::U32,
        ResolvedTy::U64,
        ResolvedTy::Isize,
        ResolvedTy::Usize,
        ResolvedTy::F32,
        ResolvedTy::F64,
        ResolvedTy::Bool,
        ResolvedTy::Char,
        ResolvedTy::String,
        ResolvedTy::Bytes,
        ResolvedTy::CancellationToken,
        ResolvedTy::Duration,
        ResolvedTy::Instant,
        ResolvedTy::Unit,
        ResolvedTy::Never,
    ]
}

/// Realize the target layout for a primitive or builtin semantic type.
///
/// # Errors
/// Returns a [`PhysicalError`] if `ty` has no primitive physical representation.
pub fn primitive_layout(
    scalars: &TargetScalars,
    ty: &ResolvedTy,
) -> Result<PhysicalLayout, PhysicalError> {
    let pointer_bits = scalars.pointer_bits();
    match ty {
        ResolvedTy::I8 | ResolvedTy::U8 | ResolvedTy::Bool => scalars.integer_layout(8),
        ResolvedTy::I16 | ResolvedTy::U16 => scalars.integer_layout(16),
        ResolvedTy::I32 | ResolvedTy::U32 | ResolvedTy::Char => scalars.integer_layout(32),
        ResolvedTy::I64 | ResolvedTy::U64 | ResolvedTy::Duration | ResolvedTy::Instant => {
            scalars.integer_layout(64)
        }
        ResolvedTy::Isize | ResolvedTy::Usize => scalars.integer_layout(pointer_bits),
        ResolvedTy::F32 => scalars.float_layout(32),
        ResolvedTy::F64 => scalars.float_layout(64),
        ResolvedTy::Borrow { .. }
        | ResolvedTy::String
        | ResolvedTy::CancellationToken
        | ResolvedTy::Array(_, _)
        | ResolvedTy::Pointer { .. } => Ok(scalars.pointer_layout()),
        ResolvedTy::GenericCallable { .. }
        | ResolvedTy::Function { .. }
        | ResolvedTy::Closure { .. } => {
            Ok(c_records::callable_value::RECORD.layout(scalars)?.layout)
        }
        ResolvedTy::TraitObject { .. } => {
            Ok(c_records::trait_object::RECORD.layout(scalars)?.layout)
        }
        // A lambda actor's handle addresses an ordinary actor; only its
        // spelling differs, because it names no source nominal.
        actor
            if actor.is_actor()
                || actor.is_builtin(BuiltinType::ActorHandle)
                || actor.is_builtin(BuiltinType::ActorFn) =>
        {
            scalars.integer_layout(pointer_bits)
        }
        node if node.is_builtin(BuiltinType::NodeId) => {
            Ok(c_records::node_id::RECORD.layout(scalars)?.layout)
        }
        location if location.is_builtin(BuiltinType::Location) => {
            Ok(c_records::location::RECORD.layout(scalars)?.layout)
        }
        handle if handle.is_builtin(BuiltinType::Children) => scalars.struct_layout(vec![
            scalars.integer_layout(pointer_bits)?,
            scalars.integer_layout(32)?,
        ]),
        keys if keys.is_builtin(BuiltinType::StartKeys) => Ok(scalars.pointer_layout()),
        // A strong handle is the payload pointer and a weak handle the
        // allocation header pointer; both are one machine pointer.
        shared if hew_types::runtime_call::shared_handle_payload(shared).is_some() => {
            Ok(scalars.pointer_layout())
        }
        collection if collection_type_arguments(collection).is_some() => {
            Ok(scalars.pointer_layout())
        }
        encoding if encoding_format(encoding).is_some() => Ok(scalars.pointer_layout()),
        ResolvedTy::Bytes => Ok(c_records::bytes_triple::RECORD.layout(scalars)?.layout),
        // Uninhabited outputs still need empty storage metadata in containers
        // such as Generator<Never, T> and Option<Never>. This does not create
        // a value or a returning call edge for the semantic Never type.
        ResolvedTy::Unit | ResolvedTy::Never => Ok(TargetScalars::unit_layout()),
        // An `#[opaque]` handle has pointer width independently of ownership.
        ResolvedTy::Named {
            head: hew_types::TypeHead::Nominal(_) | hew_types::TypeHead::Param(_),
            is_opaque: true,
            ..
        } => Ok(scalars.pointer_layout()),
        other => Err(PhysicalError::new(format!(
            "physical target resolver does not support `{}`",
            other.user_facing()
        ))),
    }
}

/// Mask bits track logical capture initialization, including zero-sized values.
/// MIR lays out the mask byte array and aligned capture fields as one struct.
///
/// # Errors
/// Returns a [`PhysicalError`] if the capture mask byte count exceeds `u32` or
/// any field alignment is invalid.
pub fn callable_environment_layout(
    scalars: &TargetScalars,
    fields: Vec<PhysicalLayout>,
) -> Result<PhysicalLayout, PhysicalError> {
    if fields.is_empty() {
        return Ok(TargetScalars::unit_layout());
    }
    let mask_len = u32::try_from(fields.len().div_ceil(8))
        .map_err(|_| PhysicalError::new("capture initialization mask exceeds u32 bytes"))?;
    let mask = scalars.array_layout(scalars.integer_layout(8)?, mask_len)?;
    let mut storage = Vec::with_capacity(fields.len() + 1);
    storage.push(mask);
    storage.extend(fields);
    scalars.struct_layout(storage)
}

/// Realize primitive physical layouts from target primitive scalars alone.
///
/// # Errors
/// Returns a [`PhysicalError`] if `scalars` fails validation.
pub fn realize_target_for_triple(scalars: &TargetScalars) -> Result<PhysicalTarget, PhysicalError> {
    realize_target_for_types(scalars, std::iter::empty::<&ResolvedTy>())
}

/// Realize physical layouts for primitives and a set of concrete types.
///
/// # Errors
/// Returns a [`PhysicalError`] when `scalars` is invalid or any type has no
/// admitted physical representation.
pub fn realize_target_for_types<'a>(
    scalars: &TargetScalars,
    types: impl IntoIterator<Item = &'a ResolvedTy>,
) -> Result<PhysicalTarget, PhysicalError> {
    realize_target_for_parts(
        scalars,
        types,
        std::iter::empty(),
        std::iter::empty(),
        std::iter::empty(),
    )
}

/// Realize exact target layouts for one demanded physical type inventory.
///
/// # Errors
/// Returns a [`PhysicalError`] when `scalars` is invalid, a variant exceeds
/// [`MAX_VARIANT_CASES`], or any demanded type has no admitted representation.
pub fn realize_target_for_inventory(
    scalars: &TargetScalars,
    inventory: &PhysicalTypeInventory,
) -> Result<PhysicalTarget, PhysicalError> {
    realize_target_for_parts(
        scalars,
        inventory.types(),
        inventory.aggregates(),
        inventory.variants(),
        inventory.resources(),
    )
}

fn realize_target_for_parts<'a>(
    scalars: &TargetScalars,
    types: impl IntoIterator<Item = &'a ResolvedTy>,
    aggregates: impl IntoIterator<Item = &'a PhysicalAggregateDescriptor>,
    variants: impl IntoIterator<Item = &'a PhysicalVariantDescriptor>,
    resources: impl IntoIterator<Item = &'a PhysicalResourceDescriptor>,
) -> Result<PhysicalTarget, PhysicalError> {
    scalars.validate()?;
    let mut target = PhysicalTarget::new(scalars.triple.clone(), scalars.data_layout.clone());
    let aggregate_fields = aggregates
        .into_iter()
        .map(|aggregate| (aggregate.ty.clone(), aggregate.fields.clone()))
        .collect::<BTreeMap<_, _>>();
    let variant_shapes = variants
        .into_iter()
        .map(|variant| {
            variant_tag_bits(variant.variants.len(), variant.is_indirect, &variant.ty)?;
            Ok((variant.ty.clone(), variant.clone()))
        })
        .collect::<Result<BTreeMap<_, _>, PhysicalError>>()?;
    for resource in resources {
        let layout = match resource.release.carrier().map_err(PhysicalError::new)? {
            hew_sir::ResourceCarrier::Pointer => scalars.pointer_layout(),
            hew_sir::ResourceCarrier::I32 => scalars.integer_layout(32)?,
            // A record resource carries its own fields; the ordinary
            // aggregate walk below realizes its layout.
            hew_sir::ResourceCarrier::Record => continue,
        };
        target.insert_layout(resource.ty.clone(), layout);
    }
    let mut visiting = BTreeSet::new();
    for ty in primitive_types() {
        realize_layout(
            scalars,
            &mut target,
            &ty,
            &aggregate_fields,
            &variant_shapes,
            &mut visiting,
        )?;
    }
    for ty in types {
        realize_layout(
            scalars,
            &mut target,
            ty,
            &aggregate_fields,
            &variant_shapes,
            &mut visiting,
        )?;
    }
    Ok(target)
}

fn realize_layout(
    scalars: &TargetScalars,
    target: &mut PhysicalTarget,
    ty: &ResolvedTy,
    aggregate_fields: &BTreeMap<ResolvedTy, Vec<ResolvedTy>>,
    variant_shapes: &BTreeMap<ResolvedTy, PhysicalVariantDescriptor>,
    visiting: &mut BTreeSet<ResolvedTy>,
) -> Result<(), PhysicalError> {
    if target.layout(ty).is_some() {
        return Ok(());
    }
    if !visiting.insert(ty.clone()) {
        return Err(PhysicalError::new(format!(
            "physical aggregate `{}` contains itself by value",
            ty.user_facing()
        )));
    }
    if let ResolvedTy::Array(element, length) = ty {
        realize_layout(
            scalars,
            target,
            element,
            aggregate_fields,
            variant_shapes,
            visiting,
        )?;
        let element = target.row(element)?;
        validate_array_allocation(*length, element, scalars.pointer.size).map_err(|error| {
            PhysicalError::new(format!("{}: {}", ty.user_facing(), error.message))
        })?;
    }
    let captures = match ty.callable_body() {
        ResolvedTy::Closure { captures, .. } => Some(captures.as_slice()),
        ResolvedTy::Function { .. } => Some([].as_slice()),
        _ => None,
    };
    if let Some(captures) = captures {
        for capture in captures {
            realize_layout(
                scalars,
                target,
                capture,
                aggregate_fields,
                variant_shapes,
                visiting,
            )?;
        }
        let fields = captures
            .iter()
            .map(|capture| target.row(capture).cloned())
            .collect::<Result<Vec<_>, _>>()?;
        let environment = callable_environment_layout(scalars, fields)?;
        target.insert_environment_layout(ty.clone(), environment);
    }
    if let Some(shape) = variant_shapes.get(ty) {
        let variant_layout = realize_variant_layout(
            scalars,
            target,
            ty,
            shape,
            aggregate_fields,
            variant_shapes,
            visiting,
        )?;
        if !shape.is_indirect {
            target.insert_layout(ty.clone(), variant_layout.object.clone());
        }
        target.insert_variant_layout(variant_layout);
        visiting.remove(ty);
        return Ok(());
    }
    let fields = match ty {
        ResolvedTy::Tuple(fields) => Some(fields.as_slice()),
        _ => aggregate_fields.get(ty).map(Vec::as_slice),
    };
    let layout = if let Some(fields) = fields {
        let mut layouts = Vec::with_capacity(fields.len());
        for field in fields {
            realize_layout(
                scalars,
                target,
                field,
                aggregate_fields,
                variant_shapes,
                visiting,
            )?;
            layouts.push(target.row(field).cloned()?);
        }
        scalars.struct_layout(layouts)?
    } else {
        primitive_layout(scalars, ty)?
    };
    target.insert_layout(ty.clone(), layout);
    visiting.remove(ty);
    Ok(())
}

fn realize_variant_layout(
    scalars: &TargetScalars,
    target: &mut PhysicalTarget,
    ty: &ResolvedTy,
    shape: &PhysicalVariantDescriptor,
    aggregate_fields: &BTreeMap<ResolvedTy, Vec<ResolvedTy>>,
    variant_shapes: &BTreeMap<ResolvedTy, PhysicalVariantDescriptor>,
    visiting: &mut BTreeSet<ResolvedTy>,
) -> Result<PhysicalVariantLayout, PhysicalError> {
    let tag_bits = variant_tag_bits(shape.variants.len(), shape.is_indirect, ty)?;
    // An indirect enum value is a pointer to its heap node, so the value
    // layout lands before the node fields: a recursive occurrence finds
    // it and terminates, and nothing behind the box is by-value containment.
    let mut node_visiting = BTreeSet::new();
    let field_visiting = if shape.is_indirect {
        target.insert_layout(ty.clone(), scalars.pointer_layout());
        &mut node_visiting
    } else {
        visiting
    };
    let mut variant_layouts = Vec::with_capacity(shape.variants.len());
    for fields in &shape.variants {
        let mut layouts = Vec::with_capacity(fields.len());
        for field in fields {
            realize_layout(
                scalars,
                target,
                field,
                aggregate_fields,
                variant_shapes,
                field_visiting,
            )?;
            layouts.push(target.row(field).cloned()?);
        }
        variant_layouts.push(scalars.struct_layout(layouts)?);
    }
    let payload_size = variant_layouts
        .iter()
        .map(|layout| layout.size)
        .max()
        .unwrap_or(0)
        .max(1);
    let payload_align = variant_layouts
        .iter()
        .map(|layout| layout.align)
        .max()
        .unwrap_or(1)
        .max(1);
    let payload_bits = u16::try_from(
        payload_align
            .checked_mul(8)
            .ok_or_else(|| PhysicalError::new("physical variant payload alignment overflow"))?,
    )
    .map_err(|_| PhysicalError::new("physical variant payload alignment exceeds u16"))?;
    let payload_element = scalars.integer_layout(payload_bits)?;
    if payload_element.size != u64::from(payload_align) || payload_element.align != payload_align {
        return Err(PhysicalError::new(format!(
            "target cannot realize variant payload alignment {payload_align} with an exact integer carrier"
        )));
    }
    let payload_len = u32::try_from(payload_size.div_ceil(u64::from(payload_align)))
        .map_err(|_| PhysicalError::new("physical variant payload exceeds u32 elements"))?;
    let payload_layout = scalars.array_layout(payload_element, payload_len)?;
    if payload_layout.size < payload_size || payload_layout.align != payload_align {
        return Err(PhysicalError::new(
            "target variant payload carrier disagrees with its required size or alignment",
        ));
    }
    let tag_layout = scalars.integer_layout(tag_bits)?;
    let object = scalars.struct_layout(vec![tag_layout, payload_layout])?;
    Ok(PhysicalVariantLayout {
        ty: ty.clone(),
        is_indirect: shape.is_indirect,
        object,
        variants: variant_layouts,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use proptest::prelude::*;

    fn arb_prim_ty() -> impl Strategy<Value = ResolvedTy> {
        prop_oneof![
            Just(ResolvedTy::Unit),
            Just(ResolvedTy::Bool),
            Just(ResolvedTy::I8),
            Just(ResolvedTy::I16),
            Just(ResolvedTy::I32),
            Just(ResolvedTy::I64),
            Just(ResolvedTy::U8),
            Just(ResolvedTy::U16),
            Just(ResolvedTy::U32),
            Just(ResolvedTy::U64),
            Just(ResolvedTy::Isize),
            Just(ResolvedTy::Usize),
            Just(ResolvedTy::F32),
            Just(ResolvedTy::F64),
            Just(ResolvedTy::Char),
            Just(ResolvedTy::String),
            Just(ResolvedTy::Bytes),
        ]
    }

    fn arb_c_field() -> impl Strategy<Value = CFieldRepr> {
        let leaf = prop_oneof![
            Just(CFieldRepr::Pointer),
            Just(CFieldRepr::I8),
            Just(CFieldRepr::I16),
            Just(CFieldRepr::I32),
            Just(CFieldRepr::I64),
            Just(CFieldRepr::Isize),
            Just(CFieldRepr::F32),
            Just(CFieldRepr::F64),
        ];
        leaf.prop_recursive(2, 16, 4, |inner| {
            prop_oneof![
                (inner.clone(), 0_u32..=4).prop_map(|(element, len)| CFieldRepr::Array {
                    element: Box::new(element),
                    len,
                }),
                prop::collection::vec(inner, 0..=4).prop_map(CFieldRepr::Struct),
            ]
        })
    }

    fn verify_struct_invariants(
        layout: &PhysicalLayout,
        offsets: &[u64],
    ) -> Result<(), TestCaseError> {
        prop_assert!(layout.align.is_power_of_two());
        prop_assert_eq!(layout.size % u64::from(layout.align), 0);
        let PhysicalRepr::Struct(fields) = &layout.repr else {
            return Err(TestCaseError::fail("expected struct repr"));
        };
        prop_assert_eq!(fields.len(), offsets.len());
        let expected_align = fields.iter().map(|f| f.align).max().unwrap_or(1);
        prop_assert_eq!(layout.align, expected_align);
        let mut prev_end = 0_u64;
        for (field, &offset) in fields.iter().zip(offsets) {
            prop_assert!(offset >= prev_end);
            prop_assert_eq!(offset % u64::from(field.align), 0);
            prev_end = offset + field.size;
        }
        prop_assert!(prev_end <= layout.size);
        Ok(())
    }

    #[test]
    fn variant_case_count_boundaries_decide_tag_width_and_refuse_above_65536() {
        let ty = ResolvedTy::user_for_test("BigEnum", vec![]);
        for scalars in [TargetScalars::test_32(), TargetScalars::test_64()] {
            for (count, expected_bits) in
                [(0, 8), (1, 8), (255, 8), (256, 8), (257, 16), (65_536, 16)]
            {
                let mut inventory = PhysicalTypeInventory::default();
                inventory.types.insert(ty.clone());
                inventory.variants.insert(
                    ty.clone(),
                    PhysicalVariantDescriptor {
                        ty: ty.clone(),
                        is_indirect: false,
                        variants: vec![vec![]; count],
                    },
                );
                let target = realize_target_for_inventory(&scalars, &inventory)
                    .unwrap_or_else(|error| panic!("case count {count} should succeed: {error}"));
                let variant = target.variant_layout(&ty).expect("variant layout");
                let PhysicalRepr::Struct(fields) = &variant.object.repr else {
                    panic!("variant object must be struct");
                };
                assert_eq!(
                    fields[0].repr,
                    PhysicalRepr::Integer {
                        bits: expected_bits
                    },
                    "count={count}"
                );
            }

            let mut too_many = PhysicalTypeInventory::default();
            too_many.types.insert(ty.clone());
            too_many.variants.insert(
                ty.clone(),
                PhysicalVariantDescriptor {
                    ty: ty.clone(),
                    is_indirect: false,
                    variants: vec![vec![]; MAX_VARIANT_CASES + 1],
                },
            );
            let error = realize_target_for_inventory(&scalars, &too_many)
                .expect_err("65,537 cases must be refused in hew-mir before codegen");
            assert!(
                error.to_string().contains("unsupported case count 65537"),
                "unexpected error: {error}"
            );
        }
    }

    #[test]
    fn physical_plan_lower_for_target_refuses_over_65536_cases_before_codegen() {
        let mut sem = super::super::tests::lower_source(
            "enum Small { A; B; } fn main() { let _ = Small.A; }",
        );
        let template = sem.variant_shapes[0].variants[0].clone();
        while sem.variant_shapes[0].variants.len() <= MAX_VARIANT_CASES {
            let index = sem.variant_shapes[0].variants.len();
            let mut next = template.clone();
            next.name = format!("Case{index}");
            sem.variant_shapes[0].variants.push(next);
        }
        for scalars in [TargetScalars::test_32(), TargetScalars::test_64()] {
            let checked =
                hew_sir::check_module(&sem).expect("SIR checks with >65536 variant shapes");
            let err = super::super::PhysicalPlan::new(checked)
                .lower_for_target(&scalars)
                .expect_err(
                    "65,537 cases must fail in PhysicalPlan::lower_for_target before codegen",
                );
            assert!(
                err.to_string().contains("unsupported case count 65537"),
                "unexpected error: {err}"
            );
        }
    }

    #[test]
    fn recursive_indirect_variant_terminates_while_by_value_cycle_is_refused() {
        let indirect_ty = ResolvedTy::user_for_test("Node", vec![]);
        let direct_ty = ResolvedTy::user_for_test("Cycle", vec![]);

        for scalars in [TargetScalars::test_32(), TargetScalars::test_64()] {
            let mut ok_inv = PhysicalTypeInventory::default();
            ok_inv.types.insert(indirect_ty.clone());
            ok_inv.variants.insert(
                indirect_ty.clone(),
                PhysicalVariantDescriptor {
                    ty: indirect_ty.clone(),
                    is_indirect: true,
                    variants: vec![vec![], vec![ResolvedTy::I32, indirect_ty.clone()]],
                },
            );
            let target = realize_target_for_inventory(&scalars, &ok_inv)
                .expect("indirect recursive variant must realize");
            assert_eq!(
                target.layout(&indirect_ty).expect("indirect layout").repr,
                PhysicalRepr::Pointer
            );
            assert_eq!(
                target.layout(&indirect_ty).expect("indirect layout").size,
                scalars.pointer.size
            );

            let mut bad_inv = PhysicalTypeInventory::default();
            bad_inv.types.insert(direct_ty.clone());
            bad_inv.variants.insert(
                direct_ty.clone(),
                PhysicalVariantDescriptor {
                    ty: direct_ty.clone(),
                    is_indirect: false,
                    variants: vec![vec![direct_ty.clone()]],
                },
            );
            let error = realize_target_for_inventory(&scalars, &bad_inv)
                .expect_err("by-value recursive variant must fail closed");
            assert!(
                error.to_string().contains("contains itself by value"),
                "unexpected error: {error}"
            );
        }
    }

    proptest! {
        #[test]
        fn record_layout_satisfies_alignment_and_monotonicity_on_32_and_64_bit_targets(
            fields in prop::collection::vec(arb_prim_ty(), 0..8),
            extra in arb_prim_ty(),
        ) {
            let rec_ty = ResolvedTy::user_for_test("Rec", vec![]);
            let extended_ty = ResolvedTy::user_for_test("RecExt", vec![]);
            let mut extended_fields = fields.clone();
            extended_fields.push(extra);

            for scalars in [TargetScalars::test_32(), TargetScalars::test_64()] {
                let mut inv = PhysicalTypeInventory::default();
                inv.types.insert(rec_ty.clone());
                inv.types.insert(extended_ty.clone());
                for ty in &extended_fields {
                    inv.types.insert(ty.clone());
                }
                inv.aggregates.insert(
                    rec_ty.clone(),
                    PhysicalAggregateDescriptor {
                        ty: rec_ty.clone(),
                        fields: fields.clone(),
                    },
                );
                inv.aggregates.insert(
                    extended_ty.clone(),
                    PhysicalAggregateDescriptor {
                        ty: extended_ty.clone(),
                        fields: extended_fields.clone(),
                    },
                );

                let target = realize_target_for_inventory(&scalars, &inv).unwrap();
                let rec = target.layout(&rec_ty).unwrap();
                let ext = target.layout(&extended_ty).unwrap();
                let PhysicalRepr::Struct(rec_fields) = &rec.repr else {
                    return Err(TestCaseError::fail("record must have struct repr"));
                };
                let (_, offsets) = TargetScalars::struct_layout_with_offsets(rec_fields.clone()).unwrap();
                verify_struct_invariants(rec, &offsets)?;

                let PhysicalRepr::Struct(ext_fields) = &ext.repr else {
                    return Err(TestCaseError::fail("extended record must have struct repr"));
                };
                let (_, ext_offsets) = TargetScalars::struct_layout_with_offsets(ext_fields.clone()).unwrap();
                verify_struct_invariants(ext, &ext_offsets)?;

                prop_assert!(ext.size >= rec.size);
                prop_assert!(ext.align >= rec.align);
            }
        }

        #[test]
        fn variant_layout_satisfies_carrier_tag_and_monotonicity_on_32_and_64_bit_targets(
            variants in prop::collection::vec(prop::collection::vec(arb_prim_ty(), 0..5), 1..8),
            extra_case in prop::collection::vec(arb_prim_ty(), 0..5),
            is_indirect in any::<bool>(),
        ) {
            let enum_ty = ResolvedTy::user_for_test("Enum", vec![]);
            let extended_ty = ResolvedTy::user_for_test("EnumExt", vec![]);
            let mut extended = variants.clone();
            extended.push(extra_case);

            for scalars in [TargetScalars::test_32(), TargetScalars::test_64()] {
                let mut inv = PhysicalTypeInventory::default();
                inv.types.insert(enum_ty.clone());
                inv.types.insert(extended_ty.clone());
                for fields in &extended {
                    for ty in fields {
                        inv.types.insert(ty.clone());
                    }
                }
                inv.variants.insert(
                    enum_ty.clone(),
                    PhysicalVariantDescriptor {
                        ty: enum_ty.clone(),
                        is_indirect,
                        variants: variants.clone(),
                    },
                );
                inv.variants.insert(
                    extended_ty.clone(),
                    PhysicalVariantDescriptor {
                        ty: extended_ty.clone(),
                        is_indirect,
                        variants: extended.clone(),
                    },
                );

                let target = realize_target_for_inventory(&scalars, &inv).unwrap();
                let v1 = target.variant_layout(&enum_ty).unwrap();
                let v2 = target.variant_layout(&extended_ty).unwrap();

                let PhysicalRepr::Struct(obj_fields) = &v1.object.repr else {
                    return Err(TestCaseError::fail("variant object must be struct"));
                };
                prop_assert_eq!(obj_fields.len(), 2);
                prop_assert_eq!(&obj_fields[0].repr, &PhysicalRepr::Integer { bits: 8 });
                let payload = &obj_fields[1];
                prop_assert!(payload.align.is_power_of_two());
                prop_assert_eq!(payload.size % u64::from(payload.align), 0);
                for case in &v1.variants {
                    prop_assert!(payload.size >= case.size);
                    prop_assert!(payload.align >= case.align);
                }

                if is_indirect {
                    prop_assert_eq!(
                        &target.layout(&enum_ty).unwrap().repr,
                        &PhysicalRepr::Pointer
                    );
                    prop_assert_eq!(target.layout(&enum_ty).unwrap().size, scalars.pointer.size);
                } else {
                    prop_assert_eq!(target.layout(&enum_ty).unwrap(), &v1.object);
                }

                // Adding a variant monotonically preserves object size and alignment.
                prop_assert!(v2.object.size >= v1.object.size);
                prop_assert!(v2.object.align >= v1.object.align);
            }
        }

        #[test]
        fn closure_environment_layout_preserves_mask_and_monotonicity_on_32_and_64_bit_targets(
            captures in prop::collection::vec(arb_prim_ty(), 0..18),
            extra in arb_prim_ty(),
        ) {
            let fn_ty = ResolvedTy::Closure {
                capabilities: hew_types::CallableCapabilities::default(),
                params: vec![],
                ret: Box::new(ResolvedTy::Unit),
                captures: captures.clone(),
            };
            let mut ext_captures = captures.clone();
            ext_captures.push(extra);
            let ext_ty = ResolvedTy::Closure {
                capabilities: hew_types::CallableCapabilities::default(),
                params: vec![],
                ret: Box::new(ResolvedTy::Unit),
                captures: ext_captures,
            };

            for scalars in [TargetScalars::test_32(), TargetScalars::test_64()] {
                let target = realize_target_for_types(&scalars, [&fn_ty, &ext_ty]).unwrap();
                let env1 = target.environment_layout(&fn_ty).unwrap();
                let env2 = target.environment_layout(&ext_ty).unwrap();
                if captures.is_empty() {
                    prop_assert_eq!(env1.size, 0);
                    prop_assert_eq!(env1.align, 1);
                    prop_assert_eq!(&env1.repr, &PhysicalRepr::Unit);
                } else {
                    let PhysicalRepr::Struct(fields) = &env1.repr else {
                        return Err(TestCaseError::fail("non-empty closure env must be struct"));
                    };
                    prop_assert_eq!(fields.len(), captures.len() + 1);
                    let PhysicalRepr::Array { len, .. } = fields[0].repr else {
                        return Err(TestCaseError::fail("closure env mask must be array"));
                    };
                    prop_assert_eq!(usize::try_from(len).unwrap(), captures.len().div_ceil(8));
                }
                prop_assert!(env2.size >= env1.size);
                prop_assert!(env2.align >= env1.align);
                // Callable handle itself is always two target pointers.
                let handle = target.layout(&fn_ty).unwrap();
                prop_assert_eq!(handle.size, scalars.pointer.size * 2);
                prop_assert_eq!(handle.align, scalars.pointer.align);
            }
        }

        #[test]
        fn c_record_layout_invariants_hold_on_32_and_64_bit_targets(
            fields in prop::collection::vec(arb_c_field(), 0..8),
            extra in arb_c_field(),
        ) {
            let mut ext_fields = fields.clone();
            ext_fields.push(extra);

            for scalars in [TargetScalars::test_32(), TargetScalars::test_64()] {
                let rec = scalars.c_record_layout(&fields).unwrap();
                let ext = scalars.c_record_layout(&ext_fields).unwrap();
                verify_struct_invariants(&rec.layout, &rec.field_offsets)?;
                verify_struct_invariants(&ext.layout, &ext.field_offsets)?;
                prop_assert!(ext.layout.size >= rec.layout.size);
                prop_assert!(ext.layout.align >= rec.layout.align);
            }
        }
    }
}
