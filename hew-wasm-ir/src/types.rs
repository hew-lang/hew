use super::*;
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(crate) enum Shape {
    Void,
    Ptr,
    Int(u32),
    Float(u32),
    Array(Id, u32),
    Struct(Vec<Id>, bool),
    Fn(Vec<Id>, Id),
}
#[derive(Debug)]
pub(crate) struct Layout {
    pub shape: Shape,
    pub size: u32,
    pub align: u32,
    pub offsets: Vec<u32>,
}
pub struct Text(pub(crate) &'static CStr);
impl Text {
    pub fn as_str(&self) -> &CStr {
        self.0
    }
}
pub struct TargetMachine;
pub struct TargetData;
impl TargetMachine {
    pub fn get_target_data(&self) -> TargetData {
        TargetData
    }
    pub fn get_triple(&self) -> Text {
        Text(c"wasm32-wasip1")
    }
}
impl TargetData {
    pub fn create(_: &str) -> Self {
        Self
    }
    pub fn get_data_layout(&self) -> Text {
        Text(c"e-m:e-p:32:32-p10:8:8-p20:8:8-i64:64-i128:128-n32:64-S128-ni:1:10:20")
    }
    pub fn get_pointer_byte_size(&self, _: Option<AddressSpace>) -> u32 {
        4
    }
    pub fn get_abi_size<'a>(&self, t: &impl BasicType<'a>) -> u64 {
        let h = t.handle();
        h.ctx.ir.borrow().types[h.id].size.into()
    }
    pub fn get_store_size<'a>(&self, t: &impl BasicType<'a>) -> u64 {
        self.get_abi_size(t)
    }
    pub fn get_abi_alignment<'a>(&self, t: &impl BasicType<'a>) -> u32 {
        let h = t.handle();
        h.ctx.ir.borrow().types[h.id].align
    }
    pub fn offset_of_element(&self, t: &StructType, i: u32) -> Option<u64> {
        t.0.ctx.ir.borrow().types[t.0.id]
            .offsets
            .get(i as usize)
            .copied()
            .map(Into::into)
    }
}
impl Context {
    pub(crate) fn ty(&self, s: Shape) -> Handle<'_> {
        let mut ir = self.ir.borrow_mut();
        if let Some(&id) = ir.intern.get(&s) {
            return Handle::new(self, id);
        }
        let mut offsets = vec![];
        let (size, align) = match &s {
            Shape::Void | Shape::Fn(..) => (0, 1),
            Shape::Ptr => (4, 4),
            Shape::Int(n) | Shape::Float(n) => {
                let a = n.div_ceil(8);
                (a, a)
            }
            Shape::Array(t, n) => (ir.types[*t].size.saturating_mul(*n), ir.types[*t].align),
            Shape::Struct(fields, packed) => {
                let (mut p, mut a) = (0u64, 1);
                for &t in fields {
                    let field = &ir.types[t];
                    let align = if *packed { 1 } else { field.align };
                    p = p.next_multiple_of(align.into());
                    offsets.push(p as u32);
                    a = a.max(align);
                    p += u64::from(field.size)
                }
                (
                    p.next_multiple_of(a.into()).try_into().unwrap_or(u32::MAX),
                    a,
                )
            }
        };
        if size > i32::MAX as u32 {
            ir.error = Some("type exceeds wasm32 address space".into())
        }
        let id = ir.types.len();
        ir.intern.insert(s.clone(), id);
        ir.types.push(Layout {
            shape: s,
            size,
            align,
            offsets,
        });
        Handle::new(self, id)
    }
    pub fn custom_width_int_type(&self, n: std::num::NonZeroU32) -> Result<IntType<'_>, String> {
        match n.get() {
            1 | 8 | 16 | 32 | 64 | 128 => Ok(IntType(self.ty(Shape::Int(n.get())))),
            _ => Err(format!("unsupported integer i{n}")),
        }
    }
    pub fn void_type(&self) -> VoidType<'_> {
        VoidType(self.ty(Shape::Void))
    }
    pub fn bool_type(&self) -> IntType<'_> {
        IntType(self.ty(Shape::Int(1)))
    }
    pub fn i8_type(&self) -> IntType<'_> {
        IntType(self.ty(Shape::Int(8)))
    }
    pub fn i16_type(&self) -> IntType<'_> {
        IntType(self.ty(Shape::Int(16)))
    }
    pub fn i32_type(&self) -> IntType<'_> {
        IntType(self.ty(Shape::Int(32)))
    }
    pub fn i64_type(&self) -> IntType<'_> {
        IntType(self.ty(Shape::Int(64)))
    }
    pub fn i128_type(&self) -> IntType<'_> {
        IntType(self.ty(Shape::Int(128)))
    }
    pub fn f32_type(&self) -> FloatType<'_> {
        FloatType(self.ty(Shape::Float(32)))
    }
    pub fn f64_type(&self) -> FloatType<'_> {
        FloatType(self.ty(Shape::Float(64)))
    }
    pub fn ptr_type(&self, a: AddressSpace) -> PointerType<'_> {
        if a.0 != 0 {
            self.refuse("nonzero address space")
        }
        PointerType(self.ty(Shape::Ptr))
    }
    pub fn ptr_sized_int_type(&self, _: &TargetData, _: Option<AddressSpace>) -> IntType<'_> {
        self.i32_type()
    }
    pub fn struct_type(&self, fields: &[BasicTypeEnum], packed: bool) -> StructType<'_> {
        StructType(self.ty(Shape::Struct(
            fields.iter().map(|v| v.id()).collect(),
            packed,
        )))
    }
    pub(crate) fn basic(&self, i: Id) -> BasicTypeEnum<'_> {
        let h = Handle::new(self, i);
        match self.ir.borrow().types[i].shape {
            Shape::Ptr => PointerType(h).into(),
            Shape::Int(_) => IntType(h).into(),
            Shape::Float(_) => FloatType(h).into(),
            Shape::Struct(..) => StructType(h).into(),
            Shape::Array(..) => ArrayType(h).into(),
            _ => unreachable!(),
        }
    }
}
pub trait BasicType<'a>: Copy {
    fn handle(self) -> Handle<'a>;
    fn id(self) -> Id {
        self.handle().id
    }
    fn as_basic_type_enum(self) -> BasicTypeEnum<'a> {
        let h = self.handle();
        h.ctx.basic(h.id)
    }
    fn array_type(self, n: u32) -> ArrayType<'a> {
        let h = self.handle();
        ArrayType(h.ctx.ty(Shape::Array(h.id, n)))
    }
    fn fn_type(self, p: &[BasicTypeEnum], va: bool) -> FunctionType<'a> {
        let h = self.handle();
        if va {
            h.ctx.refuse("variadic function")
        };
        FunctionType(
            h.ctx
                .ty(Shape::Fn(p.iter().map(|x| x.id()).collect(), h.id)),
        )
    }
}
pub type BasicMetadataTypeEnum<'a> = BasicTypeEnum<'a>;
// The lowering pattern matches the concrete type variants. All variants
// intern into the same layout table.
macro_rules! types {
    ($($ty:ident => $val:ident),* $(,)?) => {
        #[derive(Debug, Clone, Copy, PartialEq, Eq)]
        pub enum BasicTypeEnum<'a> { $($ty($ty<'a>)),* }

        impl<'a> BasicType<'a> for BasicTypeEnum<'a> {
            fn handle(self) -> Handle<'a> {
                match self { $(Self::$ty(t) => t.0),* }
            }
        }
        $(
            #[derive(Debug, Clone, Copy, PartialEq, Eq)]
            pub struct $ty<'a>(pub(crate) Handle<'a>);

            impl<'a> BasicType<'a> for $ty<'a> {
                fn handle(self) -> Handle<'a> { self.0 }
            }
            impl<'a> From<$ty<'a>> for BasicTypeEnum<'a> {
                fn from(t: $ty<'a>) -> Self { Self::$ty(t) }
            }
            impl<'a> $ty<'a> {
                pub fn const_zero(self) -> $val<'a> {
                    $val(self.0.ctx.node(self.id(), Op::Bits(0), vec![]))
                }
                pub fn get_undef(self) -> $val<'a> { self.const_zero() }
                pub fn const_array(self, values: &[$val]) -> ArrayValue<'a> {
                    let ty = self.array_type(values.len() as u32);
                    let ids = values.iter().map(|v| v.0.id).collect();
                    ArrayValue(self.0.ctx.node(ty.id(), Op::Aggregate, ids))
                }
                pub fn vec_type(self, n: u32) -> VectorType<'a> {
                    self.0.ctx.refuse(format!("unsupported SIMD vector of length {n}"));
                    VectorType(self.0)
                }
                pub fn fn_type(self, args: &[BasicTypeEnum], variadic: bool) -> FunctionType<'a> {
                    BasicType::fn_type(self, args, variadic)
                }
                pub fn array_type(self, n: u32) -> ArrayType<'a> {
                    BasicType::array_type(self, n)
                }
            }
        )*
    }
}
types! {
    IntType => IntValue,
    FloatType => FloatValue,
    PointerType => PointerValue,
    ArrayType => ArrayValue,
    StructType => StructValue,
    VectorType => VectorValue,
    ScalableVectorType => VectorValue,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct FunctionType<'a>(pub(crate) Handle<'a>);
pub struct VoidType<'a>(Handle<'a>);
impl<'a> VoidType<'a> {
    pub fn fn_type(self, p: &[BasicTypeEnum], va: bool) -> FunctionType<'a> {
        IntType(self.0).fn_type(p, va)
    }
}
impl<'a> FunctionType<'a> {
    pub fn get_context(self) -> &'a Context {
        self.0.ctx
    }
    pub fn get_param_types(self) -> Vec<BasicTypeEnum<'a>> {
        let c = self.0.ctx;
        let ir = c.ir.borrow();
        let Shape::Fn(p, _) = &ir.types[self.0.id].shape else {
            unreachable!()
        };
        p.iter().map(|&i| c.basic(i)).collect()
    }
    pub fn get_return_type(self) -> Option<BasicTypeEnum<'a>> {
        let c = self.0.ctx;
        let ir = c.ir.borrow();
        let Shape::Fn(_, r) = ir.types[self.0.id].shape else {
            unreachable!()
        };
        (ir.types[r].shape != Shape::Void).then(|| c.basic(r))
    }
}
pub trait AnyType<'a>: BasicType<'a> {
    fn as_any_type_enum(self) -> BasicTypeEnum<'a> {
        self.as_basic_type_enum()
    }
}
impl<'a, T: BasicType<'a>> AnyType<'a> for T {}
impl<'a> BasicTypeEnum<'a> {
    pub fn into_int_type(self) -> IntType<'a> {
        IntType(self.handle())
    }
    pub fn into_struct_type(self) -> StructType<'a> {
        StructType(self.handle())
    }
    pub fn into_float_type(self) -> FloatType<'a> {
        FloatType(self.handle())
    }
    pub fn is_int_type(self) -> bool {
        matches!(self, Self::IntType(_))
    }
    pub fn const_zero(self) -> BasicValueEnum<'a> {
        self.handle()
            .ctx
            .node(self.id(), Op::Bits(0), vec![])
            .value()
    }
    pub fn get_undef(self) -> BasicValueEnum<'a> {
        self.const_zero()
    }
}
impl<'a> StructType<'a> {
    pub fn get_field_types(self) -> Vec<BasicTypeEnum<'a>> {
        let c = self.0.ctx;
        let ir = c.ir.borrow();
        let Shape::Struct(p, _) = &ir.types[self.id()].shape else {
            unreachable!()
        };
        p.iter().map(|&i| c.basic(i)).collect()
    }
    pub fn get_field_type_at_index(self, i: u32) -> Option<BasicTypeEnum<'a>> {
        self.get_field_types().get(i as usize).copied()
    }
    pub fn const_named_struct(self, v: &[BasicValueEnum]) -> StructValue<'a> {
        StructValue(self.0.ctx.node(
            self.id(),
            Op::Aggregate,
            v.iter().map(|x| x.as_value_ref()).collect(),
        ))
    }
}
impl<'a> PointerType<'a> {
    pub fn const_null(self) -> PointerValue<'a> {
        self.const_zero()
    }
}
impl<'a> FloatType<'a> {
    pub fn const_float(self, v: f64) -> FloatValue<'a> {
        let bits = if TargetData.get_abi_size(&self) == 4 {
            (v as f32).to_bits() as u128
        } else {
            v.to_bits() as u128
        };
        FloatValue(self.0.ctx.node(self.id(), Op::Bits(bits), vec![]))
    }
}
impl<'a> IntType<'a> {
    pub fn get_bit_width(self) -> u32 {
        let Shape::Int(n) = self.0.ctx.ir.borrow().types[self.id()].shape else {
            unreachable!()
        };
        n
    }
    fn bits(self, x: u128) -> IntValue<'a> {
        IntValue(self.0.ctx.node(
            self.id(),
            Op::Bits(x & (u128::MAX >> (128 - self.get_bit_width()))),
            vec![],
        ))
    }
    pub fn const_int(self, v: u64, s: bool) -> IntValue<'a> {
        self.bits(if s { v as i64 as u128 } else { v as u128 })
    }
    pub fn const_all_ones(self) -> IntValue<'a> {
        self.bits(u128::MAX)
    }
    pub fn const_int_arbitrary_precision(self, w: &[u64]) -> IntValue<'a> {
        self.bits(w.iter().rev().fold(0u128, |a, &b| a << 64 | u128::from(b)))
    }
}
impl StructType<'_> {
    pub fn count_fields(self) -> u32 {
        self.get_field_types().len() as u32
    }
}
impl BasicTypeEnum<'_> {
    pub fn print_to_string(self) -> String {
        format!("{:?}", self.handle().ctx.ir.borrow().types[self.id()].shape)
    }
}
impl std::fmt::Display for IntType<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "i{}", self.get_bit_width())
    }
}
impl std::fmt::Display for FunctionType<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{:?} -> {:?}",
            self.get_param_types(),
            self.get_return_type()
        )
    }
}
