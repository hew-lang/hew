//! Pure target representation and layout realization from target primitive scalars.
//!
//! LLVM supplies only target primitive scalar sizes and alignments (plus the
//! target triple and data-layout string) through [`TargetScalars`]. All Hew
//! physical representation choices — primitive carriers, aggregate/tuple
//! structs, variant tag widths and payload carriers, case-count limits,
//! closure environment masks, and C `#[repr(C)]` record layouts — are pure
//! functions of those scalars and the semantic or C shapes in `hew-mir`.

use super::{
    collection_type_arguments, encoding_format, required_layout, validate_array_allocation,
    BTreeMap, BTreeSet, BuiltinType, PhysicalAggregateDescriptor, PhysicalError, PhysicalLayout,
    PhysicalRepr, PhysicalResourceDescriptor, PhysicalTarget, PhysicalTypeInventory,
    PhysicalVariantDescriptor, PhysicalVariantLayout, ResolvedTy,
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
    /// the pointer width is not 32 or 64 bits, or any scalar has invalid size or
    /// non-power-of-two alignment.
    pub fn validate(&self) -> Result<(), PhysicalError> {
        if self.triple.is_empty() || self.data_layout.is_empty() {
            return Err(PhysicalError::new(
                "target scalar descriptor requires a triple and data layout",
            ));
        }
        if !self.pointer.valid() || !matches!(self.pointer.size, 4 | 8) {
            return Err(PhysicalError::new(
                "target pointer scalar must be 32-bit or 64-bit with valid alignment",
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
    ///
    /// # Errors
    /// Returns a [`PhysicalError`] when the pointer size is neither 4 nor 8 bytes.
    pub fn pointer_bits(&self) -> Result<u16, PhysicalError> {
        match self.pointer.size {
            4 => Ok(32),
            8 => Ok(64),
            other => Err(PhysicalError::new(format!(
                "unsupported target pointer byte size {other}"
            ))),
        }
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
            CFieldRepr::Isize => self.integer_layout(self.pointer_bits()?),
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
/// # Errors
/// Refuses variants with more than [`MAX_VARIANT_CASES`] (`65,536`) cases.
pub fn variant_tag_bits(case_count: usize, ty: &ResolvedTy) -> Result<u16, PhysicalError> {
    match case_count {
        0..=256 => Ok(8),
        257..=MAX_VARIANT_CASES => Ok(16),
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
    let pointer_bits = scalars.pointer_bits()?;
    match ty {
        ResolvedTy::I8 | ResolvedTy::U8 | ResolvedTy::Bool => scalars.integer_layout(8),
        ResolvedTy::I16 | ResolvedTy::U16 => scalars.integer_layout(16),
        ResolvedTy::I32 | ResolvedTy::U32 | ResolvedTy::Char => scalars.integer_layout(32),
        ResolvedTy::I64 | ResolvedTy::U64 | ResolvedTy::Duration => scalars.integer_layout(64),
        ResolvedTy::Isize | ResolvedTy::Usize => scalars.integer_layout(pointer_bits),
        ResolvedTy::F32 => scalars.float_layout(32),
        ResolvedTy::F64 => scalars.float_layout(64),
        ResolvedTy::Borrow { .. }
        | ResolvedTy::String
        | ResolvedTy::CancellationToken
        | ResolvedTy::Array(_, _)
        | ResolvedTy::Pointer { .. } => Ok(scalars.pointer_layout()),
        // A trait object is the runtime's two-word `HewTraitObject`:
        // the boxed value and its dispatch table.
        ResolvedTy::GenericCallable { .. }
        | ResolvedTy::Function { .. }
        | ResolvedTy::Closure { .. }
        | ResolvedTy::TraitObject { .. } => {
            scalars.struct_layout(vec![scalars.pointer_layout(), scalars.pointer_layout()])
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
        node if node.is_builtin(BuiltinType::NodeId) => scalars.struct_layout(vec![
            scalars.integer_layout(64)?,
            scalars.integer_layout(64)?,
        ]),
        location if location.is_builtin(BuiltinType::Location) => {
            // Matches `HewLocation`: the NodeId words are
            // flattened; target identity, session and target kind follow.
            scalars.struct_layout(vec![
                scalars.integer_layout(64)?,
                scalars.integer_layout(64)?,
                scalars.integer_layout(64)?,
                scalars.integer_layout(32)?,
                scalars.integer_layout(32)?,
            ])
        }
        // A pool view addresses its members the same way a role addresses one
        // child: the owning supervisor and the first of the pool's consecutive
        // slots, with the immutable extent evaluated at construction.
        pool if pool.is_builtin(BuiltinType::SupervisorPool) => scalars.struct_layout(vec![
            scalars.integer_layout(pointer_bits)?,
            scalars.integer_layout(32)?,
            scalars.integer_layout(64)?,
        ]),
        // A strong handle is the payload pointer and a weak handle the
        // allocation header pointer; both are one machine pointer.
        shared if hew_types::runtime_call::shared_handle_payload(shared).is_some() => {
            Ok(scalars.pointer_layout())
        }
        collection if collection_type_arguments(collection).is_some() => {
            Ok(scalars.pointer_layout())
        }
        encoding if encoding_format(encoding).is_some() => Ok(scalars.pointer_layout()),
        ResolvedTy::Bytes => scalars.struct_layout(vec![
            scalars.pointer_layout(),
            scalars.integer_layout(32)?,
            scalars.integer_layout(32)?,
        ]),
        // Uninhabited outputs still need empty storage metadata in containers
        // such as Generator<Never, T> and Option<Never>. This does not create
        // a value or a returning call edge for the semantic Never type.
        ResolvedTy::Unit | ResolvedTy::Never => Ok(TargetScalars::unit_layout()),
        // An `#[opaque]` nominal with no resource descriptor is a bit-copied
        // FFI id of pointer width; its lifecycle belongs to whatever owns it.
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
            variant_tag_bits(variant.variants.len(), &variant.ty)?;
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
        let element = required_layout(target, element)?;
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
            .map(|capture| required_layout(target, capture).cloned())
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
            layouts.push(required_layout(target, field).cloned()?);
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
    let tag_bits = variant_tag_bits(shape.variants.len(), ty)?;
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
            layouts.push(required_layout(target, field).cloned()?);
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
}
