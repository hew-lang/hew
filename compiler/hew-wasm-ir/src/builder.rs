use super::*;
type R<T> = Result<T, String>;
pub struct Builder<'a>(
    pub(crate) &'a Context,
    pub(crate) Cell<Option<(Id, Option<Id>)>>,
);
macro_rules! binary {
    ($t:ident, $($method:ident: $op:ident),*) => {
        $(
            pub fn $method(&self, x: $t<'a>, y: $t<'a>, _: &str) -> R<$t<'a>> {
                Ok($t(self.push(x.0.ty().id, Op::Binary(Binary::$op), vec![x.0.id, y.0.id])))
            }
        )*
    }
}
macro_rules! cast {
    ($src:ident, $ty:ident, $dst:ident, $($method:ident: $op:expr),*) => {
        $(
            pub fn $method(&self, x: $src<'a>, t: $ty<'a>, _: &str) -> R<$dst<'a>> {
                Ok($dst(self.push(t.id(), Op::Unary($op), vec![x.0.id])))
            }
        )*
    }
}
impl<'a> Builder<'a> {
    pub fn position_at_end(&self, b: BasicBlock) {
        self.1.set(Some((b.0.id, None)))
    }
    pub fn position_before(&self, i: &InstructionValue) {
        let b = self.0.ir.borrow().nodes[i.0.id].block.unwrap();
        self.1.set(Some((b, Some(i.0.id))))
    }
    pub fn get_insert_block(&self) -> Option<BasicBlock<'a>> {
        Some(BasicBlock(Handle::new(self.0, self.1.get()?.0)))
    }
    fn push(&self, t: Id, op: Op, args: Vec<Id>) -> Handle<'a> {
        let (b, before) = self.1.get().expect("builder position");
        let h = self.0.node(t, op, args);
        let mut ir = self.0.ir.borrow_mut();
        ir.nodes[h.id].block = Some(b);
        let list = &mut ir.blocks[b].inst;
        if let Some(i) = before {
            let pos = list.iter().position(|&x| x == i).unwrap();
            list.insert(pos, h.id)
        } else {
            list.push_back(h.id)
        }
        h
    }
    fn void(&self, op: Op, a: Vec<Id>) -> InstructionValue<'a> {
        InstructionValue(self.push(self.0.ty(Shape::Void).id, op, a))
    }
    fn ptr(&self, op: Op, a: Vec<Id>) -> PointerValue<'a> {
        PointerValue(self.push(self.0.ty(Shape::Ptr).id, op, a))
    }
    binary!(
        IntValue,
        build_int_add:Add,
        build_int_nuw_add:Add,
        build_int_sub:Sub,
        build_int_mul:Mul,
        build_int_signed_div:DivS,
        build_int_unsigned_div:DivU,
        build_int_signed_rem:RemS,
        build_int_unsigned_rem:RemU,
        build_and:And,
        build_or:Or,
        build_xor:Xor,
        build_left_shift:Shl
    );
    binary!(
        FloatValue,
        build_float_add: FAdd,
        build_float_sub: FSub,
        build_float_mul: FMul,
        build_float_div: FDiv,
        build_float_rem: FRem
    );
    cast!(
        IntValue,
        IntType,
        IntValue,
        build_int_cast: Unary::Cast(true),
        build_int_s_extend: Unary::Cast(true),
        build_int_z_extend: Unary::Cast(false),
        build_int_s_extend_or_bit_cast: Unary::Cast(true),
        build_int_z_extend_or_bit_cast: Unary::Cast(false),
        build_int_truncate: Unary::Cast(false),
        build_int_truncate_or_bit_cast: Unary::Cast(false)
    );
    cast!(
        IntValue,
        PointerType,
        PointerValue,
        build_int_to_ptr: Unary::Cast(false)
    );
    cast!(
        PointerValue,
        IntType,
        IntValue,
        build_ptr_to_int: Unary::Cast(false)
    );
    cast!(
        FloatValue,
        FloatType,
        FloatValue,
        build_float_cast: Unary::Cast(false),
        build_float_ext: Unary::Cast(false),
        build_float_trunc: Unary::Cast(false)
    );
    cast!(
        IntValue,
        FloatType,
        FloatValue,
        build_signed_int_to_float: Unary::ToFloat(true),
        build_unsigned_int_to_float: Unary::ToFloat(false)
    );
    pub fn build_int_cast_sign_flag(
        &self,
        x: IntValue<'a>,
        t: IntType<'a>,
        s: bool,
        _: &str,
    ) -> R<IntValue<'a>> {
        Ok(IntValue(self.push(
            t.id(),
            Op::Unary(Unary::Cast(s)),
            vec![x.0.id],
        )))
    }
    pub fn build_bit_cast(
        &self,
        x: impl BasicValue<'a>,
        t: impl BasicType<'a>,
        _: &str,
    ) -> R<BasicValueEnum<'a>> {
        Ok(self
            .push(t.id(), Op::Unary(Unary::BitCast), vec![x.as_value_ref()])
            .value())
    }
    pub fn build_right_shift(
        &self,
        x: IntValue<'a>,
        y: IntValue<'a>,
        s: bool,
        _: &str,
    ) -> R<IntValue<'a>> {
        Ok(IntValue(self.push(
            x.0.ty().id,
            Op::Binary(if s { Binary::ShrS } else { Binary::ShrU }),
            vec![x.0.id, y.0.id],
        )))
    }
    pub fn build_int_neg(&self, x: IntValue<'a>, _: &str) -> R<IntValue<'a>> {
        Ok(IntValue(self.push(
            x.0.ty().id,
            Op::Unary(Unary::Neg),
            vec![x.0.id],
        )))
    }
    pub fn build_not(&self, x: IntValue<'a>, _: &str) -> R<IntValue<'a>> {
        Ok(IntValue(self.push(
            x.0.ty().id,
            Op::Unary(Unary::Not),
            vec![x.0.id],
        )))
    }
    pub fn build_float_neg(&self, x: FloatValue<'a>, _: &str) -> R<FloatValue<'a>> {
        Ok(FloatValue(self.push(
            x.0.ty().id,
            Op::Unary(Unary::FNeg),
            vec![x.0.id],
        )))
    }
    pub fn build_int_compare(
        &self,
        p: IntPredicate,
        x: impl BasicValue<'a>,
        y: impl BasicValue<'a>,
        _: &str,
    ) -> R<IntValue<'a>> {
        Ok(IntValue(self.push(
            self.0.bool_type().id(),
            Op::ICmp(p),
            vec![x.as_value_ref(), y.as_value_ref()],
        )))
    }
    pub fn build_float_compare(
        &self,
        p: FloatPredicate,
        x: FloatValue,
        y: FloatValue,
        _: &str,
    ) -> R<IntValue<'a>> {
        Ok(IntValue(self.push(
            self.0.bool_type().id(),
            Op::FCmp(p),
            vec![x.0.id, y.0.id],
        )))
    }
    pub fn build_is_null(&self, x: PointerValue<'a>, n: &str) -> R<IntValue<'a>> {
        self.build_int_compare(IntPredicate::EQ, x, x.get_type().const_null(), n)
    }
    pub fn build_is_not_null(&self, x: PointerValue<'a>, n: &str) -> R<IntValue<'a>> {
        self.build_int_compare(IntPredicate::NE, x, x.get_type().const_null(), n)
    }
    pub fn build_select(
        &self,
        p: IntValue,
        x: impl BasicValue<'a>,
        y: impl BasicValue<'a>,
        _: &str,
    ) -> R<BasicValueEnum<'a>> {
        Ok(self
            .push(
                x.as_basic_value_enum().get_type().id(),
                Op::Select,
                vec![p.0.id, x.as_value_ref(), y.as_value_ref()],
            )
            .value())
    }
    pub fn build_alloca(&self, t: impl BasicType<'a>, _: &str) -> R<PointerValue<'a>> {
        Ok(self.ptr(Op::Alloca(t.id()), vec![]))
    }
    pub fn build_load(
        &self,
        t: impl BasicType<'a>,
        p: PointerValue,
        _: &str,
    ) -> R<BasicValueEnum<'a>> {
        Ok(self.push(t.id(), Op::Load, vec![p.0.id]).value())
    }
    pub fn build_store(&self, p: PointerValue, x: impl BasicValue<'a>) -> R<InstructionValue<'a>> {
        Ok(self.void(Op::Store, vec![p.0.id, x.as_value_ref()]))
    }
    pub fn build_memcpy(
        &self,
        d: PointerValue,
        _: u32,
        s: PointerValue,
        _: u32,
        n: IntValue,
    ) -> R<PointerValue<'a>> {
        Ok(self.ptr(Op::Copy, vec![d.0.id, s.0.id, n.0.id]))
    }
    pub fn build_cmpxchg(
        &self,
        p: PointerValue,
        x: IntValue,
        y: IntValue,
        _: AtomicOrdering,
        _: AtomicOrdering,
    ) -> R<StructValue<'a>> {
        let t = self
            .0
            .struct_type(&[x.get_type().into(), self.0.bool_type().into()], false);
        Ok(StructValue(self.push(
            t.id(),
            Op::Cas,
            vec![p.0.id, x.0.id, y.0.id],
        )))
    }
    pub fn build_struct_gep(
        &self,
        t: StructType,
        p: PointerValue,
        i: u32,
        _: &str,
    ) -> R<PointerValue<'a>> {
        let off = TargetData.offset_of_element(&t, i).ok_or("invalid field")?;
        Ok(self.ptr(Op::Gep(off as u32, vec![]), vec![p.0.id]))
    }
    /// # Safety
    /// The physical emitter must supply valid indices for the pointee.
    pub unsafe fn build_gep(
        &self,
        t: impl BasicType<'a>,
        p: PointerValue,
        idx: &[IntValue],
        _: &str,
    ) -> R<PointerValue<'a>> {
        let mut args = vec![p.0.id];
        let mut strides = vec![];
        let mut ty = t.id();
        let mut off = 0;
        {
            let ir = self.0.ir.borrow();
            for (i, x) in idx.iter().enumerate() {
                if i > 0 {
                    let l = &ir.types[ty];
                    match &l.shape {
                        Shape::Array(e, _) => ty = *e,
                        Shape::Struct(fs, _) => {
                            let j = x.0.bits().ok_or("dynamic struct index")? as usize;
                            ty = *fs.get(j).ok_or("invalid field")?;
                            off += l.offsets[j];
                            continue;
                        }
                        _ => return Err("unsupported GEP pointee".into()),
                    }
                }
                args.push(x.0.id);
                strides.push(ir.types[ty].size);
            }
        }
        Ok(self.ptr(Op::Gep(off, strides), args))
    }
    /// # Safety
    /// All offsets must stay inside the underlying object.
    pub unsafe fn build_in_bounds_gep(
        &self,
        t: impl BasicType<'a>,
        p: PointerValue,
        idx: &[IntValue],
        n: &str,
    ) -> R<PointerValue<'a>> {
        unsafe { self.build_gep(t, p, idx, n) }
    }
    pub fn build_extract_value(
        &self,
        x: impl BasicValue<'a>,
        i: u32,
        _: &str,
    ) -> R<BasicValueEnum<'a>> {
        let t = x.as_basic_value_enum().get_type().id();
        let ty = match &self.0.ir.borrow().types[t].shape {
            Shape::Array(e, n) if i < *n => *e,
            Shape::Struct(fs, _) => *fs.get(i as usize).ok_or("field index")?,
            _ => return Err("unsupported extractvalue".into()),
        };
        Ok(self
            .push(ty, Op::Extract(i), vec![x.as_value_ref()])
            .value())
    }
    pub fn build_insert_value(
        &self,
        x: impl BasicValue<'a>,
        v: impl BasicValue<'a>,
        i: u32,
        _: &str,
    ) -> R<AggregateValueEnum<'a>> {
        let t = x.as_basic_value_enum().get_type();
        let h = self.push(
            t.id(),
            Op::Insert(i),
            vec![x.as_value_ref(), v.as_value_ref()],
        );
        Ok(if matches!(t, BasicTypeEnum::ArrayType(_)) {
            AggregateValueEnum::ArrayValue(ArrayValue(h))
        } else {
            AggregateValueEnum::StructValue(StructValue(h))
        })
    }
    pub fn build_phi(&self, t: impl BasicType<'a>, _: &str) -> R<PhiValue<'a>> {
        Ok(PhiValue(self.push(t.id(), Op::Phi(vec![]), vec![])))
    }
    pub fn build_unconditional_branch(&self, b: BasicBlock) -> R<InstructionValue<'a>> {
        Ok(self.void(Op::Br(b.0.id), vec![]))
    }
    pub fn build_conditional_branch(
        &self,
        p: IntValue,
        b: BasicBlock,
        c: BasicBlock,
    ) -> R<InstructionValue<'a>> {
        Ok(self.void(Op::Cond(b.0.id, c.0.id), vec![p.0.id]))
    }
    pub fn build_switch(
        &self,
        x: IntValue,
        b: BasicBlock,
        cases: &[(IntValue, BasicBlock)],
    ) -> R<InstructionValue<'a>> {
        let mut arms = vec![];
        for (v, t) in cases {
            arms.push((v.0.bits().ok_or("nonconstant switch")?, t.0.id))
        }
        Ok(self.void(Op::Switch(b.0.id, arms), vec![x.0.id]))
    }
    pub fn build_return(&self, v: Option<&dyn BasicValue<'a>>) -> R<InstructionValue<'a>> {
        Ok(self.void(Op::Return, v.iter().map(|x| x.as_value_ref()).collect()))
    }
    pub fn build_unreachable(&self) -> R<InstructionValue<'a>> {
        Ok(self.void(Op::Unreachable, vec![]))
    }
    pub fn build_global_string_ptr(&self, s: &str, n: &str) -> R<GlobalValue<'a>> {
        let v = self.0.const_string(s.as_bytes(), true);
        let g = Module(self.0).add_global(v.get_type(), None, n);
        g.set_linkage(Linkage::Private);
        g.set_initializer(&v);
        Ok(g)
    }
    fn call(&self, t: FunctionType, op: Op, args: Vec<Id>) -> CallSiteValue<'a> {
        let r = t
            .get_return_type()
            .map_or_else(|| self.0.ty(Shape::Void).id, |t| t.id());
        CallSiteValue(self.push(r, op, args))
    }
    pub fn build_call(
        &self,
        f: FunctionValue,
        a: &[BasicValueEnum],
        _: &str,
    ) -> R<CallSiteValue<'a>> {
        Ok(self.call(
            f.get_type(),
            Op::Call(f.0.id),
            a.iter().map(AsValueRef::as_value_ref).collect(),
        ))
    }
    pub fn build_indirect_call(
        &self,
        t: FunctionType,
        p: PointerValue,
        a: &[BasicValueEnum],
        _: &str,
    ) -> R<CallSiteValue<'a>> {
        let mut args = vec![p.0.id];
        args.extend(a.iter().map(AsValueRef::as_value_ref));
        Ok(self.call(t, Op::Indirect(t.0.id), args))
    }
}
pub fn token_call<'a>(b: &Builder<'a>, f: FunctionValue<'a>, a: &mut [Id]) -> CallSiteValue<'a> {
    b.call(f.get_type(), Op::Call(f.0.id), a.to_vec())
}
pub fn token_none(ctx: &Context) -> Id {
    ctx.token_none()
}
