use super::*;
pub trait AsValueRef {
    fn as_value_ref(&self) -> Id;
}
pub trait BasicValue<'a>: AsValueRef {
    fn as_basic_value_enum(&self) -> BasicValueEnum<'a>;
}
pub trait AnyValue: AsValueRef {}
impl<T: AsValueRef> AnyValue for T {}
impl<'a> Handle<'a> {
    pub(crate) fn ty(self) -> Handle<'a> {
        Handle::new(self.ctx, self.ctx.ir.borrow().nodes[self.id].ty)
    }
    pub(crate) fn value(self) -> BasicValueEnum<'a> {
        match self.ctx.basic(self.ty().id) {
            BasicTypeEnum::IntType(_) => IntValue(self).into(),
            BasicTypeEnum::FloatType(_) => FloatValue(self).into(),
            BasicTypeEnum::PointerType(_) => PointerValue(self).into(),
            BasicTypeEnum::ArrayType(_) => ArrayValue(self).into(),
            BasicTypeEnum::StructType(_) => StructValue(self).into(),
            _ => unreachable!(),
        }
    }
    fn attr(self, k: AttributeLoc, a: Attribute) {
        self.ctx.ir.borrow_mut().nodes[self.id].attrs.push((k, a))
    }
    pub(crate) fn bits(self) -> Option<u128> {
        if let Op::Bits(x) = self.ctx.ir.borrow().nodes[self.id].op {
            Some(x)
        } else {
            None
        }
    }
}
macro_rules! handles {
    ($($name:ident),*) => {
        $(
            #[derive(Debug, Clone, Copy, PartialEq, Eq)]
            pub struct $name<'a>(pub(crate) Handle<'a>);
            impl AsValueRef for $name<'_> {
                fn as_value_ref(&self) -> Id { self.0.id }
            }
        )*
    }
}
handles!(
    FunctionValue,
    GlobalValue,
    InstructionValue,
    CallSiteValue,
    PhiValue,
    BasicBlock,
    VectorValue
);

macro_rules! values {
    ($($val:ident: $ty:ident, $into:ident, $is:ident;)*) => {
        handles!($($val),*);
        #[derive(Debug, Clone, Copy, PartialEq, Eq)]
        pub enum BasicValueEnum<'a> { $($val($val<'a>)),* }
        impl AsValueRef for BasicValueEnum<'_> {
            fn as_value_ref(&self) -> Id { self.handle().id }
        }
        impl<'a> BasicValue<'a> for BasicValueEnum<'a> {
            fn as_basic_value_enum(&self) -> Self { *self }
        }
        impl<'a> BasicValueEnum<'a> {
            fn handle(self) -> Handle<'a> {
                match self { $(Self::$val(v) => v.0),* }
            }
            pub fn get_type(self) -> BasicTypeEnum<'a> {
                let t = self.handle().ty();
                t.ctx.basic(t.id)
            }
            pub fn as_instruction_value(self) -> Option<InstructionValue<'a>> {
                let h = self.handle();
                h.ctx.ir.borrow().nodes[h.id].block.map(|_| InstructionValue(h))
            }
            $(
                pub fn $into(self) -> $val<'a> {
                    let Self::$val(v) = self else { panic!("expected {}", stringify!($val)) };
                    v
                }
                pub fn $is(self) -> bool { matches!(self, Self::$val(_)) }
            )*
        }
        $(
            impl<'a> From<$val<'a>> for BasicValueEnum<'a> {
                fn from(v: $val<'a>) -> Self { Self::$val(v) }
            }
            impl<'a> BasicValue<'a> for $val<'a> {
                fn as_basic_value_enum(&self) -> BasicValueEnum<'a> { (*self).into() }
            }
            impl<'a> $val<'a> {
                pub fn get_type(self) -> $ty<'a> { $ty(self.0.ty()) }
                pub fn as_instruction(self) -> Option<InstructionValue<'a>> {
                    self.as_basic_value_enum().as_instruction_value()
                }
            }
        )*
    }
}
values! {
    IntValue: IntType, into_int_value, is_int_value;
    FloatValue: FloatType, into_float_value, is_float_value;
    PointerValue: PointerType, into_pointer_value, is_pointer_value;
    StructValue: StructType, into_struct_value, is_struct_value;
    ArrayValue: ArrayType, into_array_value, is_array_value;
}
pub type BasicMetadataValueEnum<'a> = BasicValueEnum<'a>;
#[derive(Clone, Copy, Debug)]
pub enum AggregateValueEnum<'a> {
    StructValue(StructValue<'a>),
    ArrayValue(ArrayValue<'a>),
}
impl<'a> AggregateValueEnum<'a> {
    pub fn into_struct_value(self) -> StructValue<'a> {
        self.as_basic_value_enum().into_struct_value()
    }
    pub fn into_array_value(self) -> ArrayValue<'a> {
        self.as_basic_value_enum().into_array_value()
    }
}
impl AsValueRef for AggregateValueEnum<'_> {
    fn as_value_ref(&self) -> Id {
        self.as_basic_value_enum().as_value_ref()
    }
}
impl<'a> BasicValue<'a> for AggregateValueEnum<'a> {
    fn as_basic_value_enum(&self) -> BasicValueEnum<'a> {
        match self {
            Self::StructValue(v) => (*v).into(),
            Self::ArrayValue(v) => (*v).into(),
        }
    }
}
impl<'a> IntValue<'a> {
    pub fn const_to_pointer(self, t: PointerType<'a>) -> PointerValue<'a> {
        PointerValue(
            self.0
                .ctx
                .node(t.id(), Op::Bits(self.0.bits().unwrap()), vec![]),
        )
    }
}
impl Context {
    pub fn const_string(&self, b: &[u8], nul: bool) -> ArrayValue<'_> {
        let mut v = b.to_vec();
        if nul {
            v.push(0)
        }
        ArrayValue(self.node(
            self.i8_type().array_type(v.len() as u32).id(),
            Op::Bytes(v),
            vec![],
        ))
    }
    pub fn const_struct(&self, v: &[BasicValueEnum], packed: bool) -> StructValue<'_> {
        self.struct_type(&v.iter().map(|x| x.get_type()).collect::<Vec<_>>(), packed)
            .const_named_struct(v)
    }
}
impl<'a> GlobalValue<'a> {
    pub fn as_pointer_value(self) -> PointerValue<'a> {
        let c = self.0.ctx;
        PointerValue(c.node(
            c.ptr_type(AddressSpace::default()).id(),
            Op::Address(self.0.id),
            vec![],
        ))
    }
    pub fn set_initializer(self, v: &dyn BasicValue<'a>) {
        self.0.ctx.ir.borrow_mut().nodes[self.0.id].args = vec![v.as_value_ref()]
    }
    pub fn get_initializer(self) -> Option<BasicValueEnum<'a>> {
        let id = *self.0.ctx.ir.borrow().nodes[self.0.id].args.first()?;
        Some(Handle::new(self.0.ctx, id).value())
    }
    pub fn set_constant(self, _: bool) {} // All data lives in linear memory.
    pub fn set_linkage(self, l: Linkage) {
        match &mut self.0.ctx.ir.borrow_mut().nodes[self.0.id].op {
            Op::Global(_, x) => *x = l,
            Op::Function(s) => s.linkage = l,
            _ => unreachable!(),
        }
    }
    pub fn set_alignment(self, a: u32) {
        self.0.ctx.ir.borrow_mut().nodes[self.0.id].align = a
    }
    pub fn set_thread_local(self, on: bool) {
        if on
            && !matches!(&self.0.ctx.ir.borrow().nodes[self.0.id].op,Op::Global(n,_) if n=="__hew_stack_limit")
        {
            self.0.ctx.refuse("thread-local global")
        }
    }
    pub fn is_thread_local(self) -> bool {
        false
    }
}
pub struct Name(String);
impl Name {
    pub fn to_string_lossy(&self) -> std::borrow::Cow<'static, str> {
        self.0.clone().into()
    }
}
impl<'a> FunctionValue<'a> {
    fn read<T>(self, f: impl FnOnce(&Symbol) -> T) -> T {
        let ir = self.0.ctx.ir.borrow();
        let Op::Function(s) = &ir.nodes[self.0.id].op else {
            unreachable!()
        };
        f(s)
    }
    pub fn get_name(self) -> Name {
        self.read(|s| Name(s.name.clone()))
    }
    pub fn get_type(self) -> FunctionType<'a> {
        FunctionType(self.0.ty())
    }
    pub fn as_global_value(self) -> GlobalValue<'a> {
        GlobalValue(self.0)
    }
    pub fn set_linkage(self, l: Linkage) {
        self.as_global_value().set_linkage(l)
    }
    pub fn get_linkage(self) -> Linkage {
        self.read(|s| s.linkage)
    }
    pub fn count_params(self) -> u32 {
        self.read(|s| s.params.len() as u32)
    }
    pub fn get_nth_param(self, n: u32) -> Option<BasicValueEnum<'a>> {
        self.read(|s| {
            s.params
                .get(n as usize)
                .map(|&i| Handle::new(self.0.ctx, i).value())
        })
    }
    pub fn get_first_param(self) -> Option<BasicValueEnum<'a>> {
        self.get_nth_param(0)
    }
    pub fn get_last_param(self) -> Option<BasicValueEnum<'a>> {
        self.get_nth_param(self.count_params().checked_sub(1)?)
    }
    pub fn get_param_iter(self) -> impl Iterator<Item = BasicValueEnum<'a>> {
        (0..self.count_params()).map(move |i| self.get_nth_param(i).unwrap())
    }
    pub fn get_params(self) -> Vec<BasicValueEnum<'a>> {
        self.get_param_iter().collect()
    }
    pub fn count_basic_blocks(self) -> u32 {
        self.read(|s| s.blocks.len() as u32)
    }
    pub fn get_first_basic_block(self) -> Option<BasicBlock<'a>> {
        self.read(|s| {
            s.blocks
                .first()
                .map(|&i| BasicBlock(Handle::new(self.0.ctx, i)))
        })
    }
    pub fn get_basic_block_iter(self) -> impl Iterator<Item = BasicBlock<'a>> {
        self.read(|s| s.blocks.clone())
            .into_iter()
            .map(move |i| BasicBlock(Handle::new(self.0.ctx, i)))
    }
    pub fn get_basic_blocks(self) -> Vec<BasicBlock<'a>> {
        self.get_basic_block_iter().collect()
    }
    pub fn get_intrinsic_id(self) -> u32 {
        self.read(|s| s.intrinsic.is_some() as u32)
    }
    pub fn add_attribute(self, k: AttributeLoc, a: Attribute) {
        self.0.attr(k, a)
    }
    pub fn get_enum_attribute(self, k: AttributeLoc, id: u32) -> Option<Attribute> {
        self.0.ctx.ir.borrow().nodes[self.0.id]
            .attrs
            .iter()
            .find(|(l, a)| *l == k && a.0 == id)
            .map(|x| x.1)
    }
    pub fn get_call_conventions(self) -> u32 {
        0
    }
}
impl<'a> BasicBlock<'a> {
    pub fn get_parent(self) -> Option<FunctionValue<'a>> {
        Some(FunctionValue(Handle::new(
            self.0.ctx,
            self.0.ctx.ir.borrow().blocks[self.0.id].func,
        )))
    }
    pub fn get_first_instruction(self) -> Option<InstructionValue<'a>> {
        self.0.ctx.ir.borrow().blocks[self.0.id]
            .inst
            .front()
            .map(|&i| InstructionValue(Handle::new(self.0.ctx, i)))
    }
    pub fn get_instructions(self) -> impl Iterator<Item = InstructionValue<'a>> {
        self.0.ctx.ir.borrow().blocks[self.0.id]
            .inst
            .clone()
            .into_iter()
            .map(move |i| InstructionValue(Handle::new(self.0.ctx, i)))
    }
    pub fn get_terminator(self) -> Option<InstructionValue<'a>> {
        let ir = self.0.ctx.ir.borrow();
        let &i = ir.blocks[self.0.id].inst.back()?;
        matches!(
            ir.nodes[i].op,
            Op::Return | Op::Br(_) | Op::Cond(..) | Op::Switch(..) | Op::Unreachable
        )
        .then_some(InstructionValue(Handle::new(self.0.ctx, i)))
    }
}
#[derive(PartialEq, Eq)]
pub enum InstructionOpcode {
    Call,
    Return,
    Other,
}
impl InstructionValue<'_> {
    pub fn set_alignment(self, a: u32) -> Result<(), String> {
        self.0.ctx.ir.borrow_mut().nodes[self.0.id].align = a;
        Ok(())
    }
    // Execution is single-threaded and memory operations stay in program order.
    pub fn set_atomic_ordering(self, _: AtomicOrdering) -> Result<(), String> {
        Ok(())
    }
    pub fn set_volatile(self, _: bool) -> Result<(), String> {
        Ok(())
    }
    pub fn get_opcode(self) -> InstructionOpcode {
        match self.0.ctx.ir.borrow().nodes[self.0.id].op {
            Op::Call(_) | Op::Indirect(_) => InstructionOpcode::Call,
            Op::Return => InstructionOpcode::Return,
            _ => InstructionOpcode::Other,
        }
    }
}
impl<'a> TryFrom<InstructionValue<'a>> for CallSiteValue<'a> {
    type Error = ();
    fn try_from(v: InstructionValue<'a>) -> Result<Self, ()> {
        (v.get_opcode() == InstructionOpcode::Call)
            .then_some(Self(v.0))
            .ok_or(())
    }
}
impl<'a> CallSiteValue<'a> {
    pub fn try_as_basic_value(self) -> Self {
        self
    }
    pub fn basic(self) -> Option<BasicValueEnum<'a>> {
        let h = self.0.ty();
        (h.ctx.ir.borrow().types[h.id].shape != Shape::Void).then(|| self.0.value())
    }
    pub fn get_called_fn_value(self) -> Option<FunctionValue<'a>> {
        if let Op::Call(i) = self.0.ctx.ir.borrow().nodes[self.0.id].op {
            Some(FunctionValue(Handle::new(self.0.ctx, i)))
        } else {
            None
        }
    }
    pub fn get_call_convention(self) -> u32 {
        0
    }
    pub fn add_attribute(self, k: AttributeLoc, a: Attribute) {
        self.0.attr(k, a)
    }
}
impl<'a> PhiValue<'a> {
    pub fn as_basic_value(self) -> BasicValueEnum<'a> {
        self.0.value()
    }
    pub fn add_incoming(self, incoming: &[(&dyn BasicValue<'a>, BasicBlock<'a>)]) {
        for (v, b) in incoming {
            let id = v.as_value_ref();
            let mut ir = self.0.ctx.ir.borrow_mut();
            let n = &mut ir.nodes[self.0.id];
            if let Op::Phi(p) = &mut n.op {
                p.push(b.0.id);
                n.args.push(id)
            }
        }
    }
}
impl GlobalValue<'_> {
    pub fn set_unnamed_addr(self, _: bool) {}
}
impl PointerValue<'_> {
    pub fn is_null(self) -> bool {
        self.0.bits() == Some(0)
    }
}
