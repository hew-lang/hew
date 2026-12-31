use super::*;
use body::FunctionBody;
use I::*;
pub(super) fn helper(ir: &Ir, v: Id) -> Option<String> {
    let n = &ir.nodes[v];
    if let Some(h) = wide_helper(ir, v) {
        return Some(h.into());
    }
    let name = match n.op {
        Op::Binary(Binary::FRem) => "fmod",
        _ => ir.intrinsic(v)?.strip_prefix("llvm.")?,
    };
    let f32 = matches!(ir.types[n.ty].shape, Shape::Float(32));
    match name {
        "powi" => Some(if f32 { "__powisf2" } else { "__powidf2" }.into()),
        "acos" | "asin" | "atan" | "atan2" | "cos" | "cosh" | "exp" | "exp2" | "fma" | "fmod"
        | "log" | "log2" | "log10" | "pow" | "round" | "sin" | "sinh" | "tan" | "tanh" => {
            Some(format!("{}{}", name, if f32 { "f" } else { "" }))
        }
        _ => None,
    }
}
pub(super) fn helper_signature(name: &str) -> Signature {
    match name {
        "__multi3" | "__divti3" | "__udivti3" | "__modti3" | "__umodti3" => {
            (vec![I32, I64, I64, I64, I64], vec![])
        }
        "__muloti4" => (vec![I32, I64, I64, I64, I64, I32], vec![]),
        "__ashlti3" | "__ashrti3" | "__lshrti3" => (vec![I32, I64, I64, I32], vec![]),
        "__floattisf" | "__floatuntisf" => (vec![I64, I64], vec![F32]),
        "__floattidf" | "__floatuntidf" => (vec![I64, I64], vec![F64]),
        "__fixsfti" | "__fixunssfti" => (vec![I32, F32], vec![]),
        "__fixdfti" | "__fixunsdfti" => (vec![I32, F64], vec![]),
        "__powisf2" => (vec![F32, I32], vec![F32]),
        "__powidf2" => (vec![F64, I32], vec![F64]),
        _ => {
            let (float, op) = name.strip_suffix('f').map_or((F64, name), |op| (F32, op));
            let arity = match op {
                "fma" => 3,
                "atan2" | "pow" | "fmod" => 2,
                _ => 1,
            };
            (vec![float; arity], vec![float])
        }
    }
}

impl FunctionBody<'_> {
    pub(super) fn sign(&mut self, b: u32) {
        match b {
            1 => self.seq([I32Const(31), I32Shl, I32Const(31), I32ShrS]),
            8 => self.ins(I32Extend8S),
            16 => self.ins(I32Extend16S),
            _ => {}
        }
    }
    fn operand(&mut self, x: Id, signed: bool) -> EmitResult<()> {
        self.get(x)?;
        if signed {
            self.sign(self.bits(x))
        }
        Ok(())
    }
    pub(super) fn arithmetic(&mut self, v: Id, n: &Node) -> EmitResult<()> {
        let x = n.args[0];
        let b = self.bits(x);
        let dst = self.bits(v);
        let wide = b == 64;
        if b > 64 || dst > 64 {
            return self.arithmetic128(v, n);
        }
        macro_rules! width {
            ($a:ident,$b:ident) => {
                if wide {
                    $b
                } else {
                    $a
                }
            };
        }
        match n.op {
            Op::Unary(u) => {
                if matches!(u, Unary::Neg) {
                    self.ins(if wide { I64Const(0) } else { I32Const(0) })
                }
                self.operand(x, matches!(u, Unary::Cast(true) | Unary::ToFloat(true)))?;
                let float = matches!(self.plan.ir.types[self.node(x).ty].shape, Shape::Float(_));
                match u {
                    Unary::Neg => self.ins(width!(I32Sub, I64Sub)),
                    Unary::Not => {
                        if wide {
                            self.seq([I64Const(-1), I64Xor])
                        } else {
                            self.seq([I32Const(-1), I32Xor])
                        }
                    }
                    Unary::FNeg => self.ins(width!(F32Neg, F64Neg)),
                    Unary::Cast(s) => {
                        if wide && dst < 64 {
                            self.ins(if float { F32DemoteF64 } else { I32WrapI64 })
                        } else if !wide && dst == 64 {
                            self.ins(if float {
                                F64PromoteF32
                            } else if s {
                                I64ExtendI32S
                            } else {
                                I64ExtendI32U
                            })
                        }
                    }
                    Unary::ToFloat(s) => self.ins(match (dst == 64, s) {
                        (true, true) => width!(F64ConvertI32S, F64ConvertI64S),
                        (true, false) => width!(F64ConvertI32U, F64ConvertI64U),
                        (false, true) => width!(F32ConvertI32S, F32ConvertI64S),
                        (false, false) => width!(F32ConvertI32U, F32ConvertI64U),
                    }),
                    Unary::BitCast => self.ins(if float {
                        width!(I32ReinterpretF32, I64ReinterpretF64)
                    } else {
                        width!(F32ReinterpretI32, F64ReinterpretI64)
                    }),
                }
            }
            Op::Binary(op) => {
                use Binary::*;
                let signed = matches!(op, DivS | RemS | ShrS);
                self.operand(x, signed)?;
                self.operand(n.args[1], signed && !matches!(op, ShrS))?;
                self.ins(match op {
                    Add => width!(I32Add, I64Add),
                    Sub => width!(I32Sub, I64Sub),
                    Mul => width!(I32Mul, I64Mul),
                    DivS => width!(I32DivS, I64DivS),
                    DivU => width!(I32DivU, I64DivU),
                    RemS => width!(I32RemS, I64RemS),
                    RemU => width!(I32RemU, I64RemU),
                    And => width!(I32And, I64And),
                    Or => width!(I32Or, I64Or),
                    Xor => width!(I32Xor, I64Xor),
                    Shl => width!(I32Shl, I64Shl),
                    ShrS => width!(I32ShrS, I64ShrS),
                    ShrU => width!(I32ShrU, I64ShrU),
                    FAdd => width!(F32Add, F64Add),
                    FSub => width!(F32Sub, F64Sub),
                    FMul => width!(F32Mul, F64Mul),
                    FDiv => width!(F32Div, F64Div),
                    FRem => Call(self.plan.helpers[&helper(self.plan.ir, v).unwrap()]),
                })
            }
            Op::ICmp(q) => {
                use IntPredicate::*;
                let signed = matches!(q, SLT | SLE | SGT | SGE);
                for &a in &n.args {
                    self.operand(a, signed)?
                }
                self.ins(match q {
                    EQ => width!(I32Eq, I64Eq),
                    NE => width!(I32Ne, I64Ne),
                    SLT => width!(I32LtS, I64LtS),
                    SLE => width!(I32LeS, I64LeS),
                    SGT => width!(I32GtS, I64GtS),
                    SGE => width!(I32GeS, I64GeS),
                    ULT => width!(I32LtU, I64LtU),
                    ULE => width!(I32LeU, I64LeU),
                    UGT => width!(I32GtU, I64GtU),
                    UGE => width!(I32GeU, I64GeU),
                })
            }
            Op::FCmp(q) => {
                use FloatPredicate::*;
                if matches!(q, ONE | ORD | UNO) {
                    for &a in &n.args {
                        self.get(a)?;
                        self.get(a)?;
                        self.ins(width!(F32Eq, F64Eq))
                    }
                    self.ins(I32And);
                    if matches!(q, UNO) {
                        self.ins(I32Eqz)
                    }
                    if !matches!(q, ONE) {
                        return Ok(());
                    }
                }
                for &a in &n.args {
                    self.get(a)?
                }
                self.ins(match q {
                    OEQ => width!(F32Eq, F64Eq),
                    ONE | UNE => width!(F32Ne, F64Ne),
                    OLT => width!(F32Lt, F64Lt),
                    OLE => width!(F32Le, F64Le),
                    OGT => width!(F32Gt, F64Gt),
                    OGE => width!(F32Ge, F64Ge),
                    _ => unreachable!(),
                });
                if matches!(q, ONE) {
                    self.ins(I32And)
                }
            }
            _ => unreachable!(),
        }
        Ok(())
    }
    fn overflow(&mut self, name: &str, x: Id, y: Id) -> EmitResult<()> {
        let b = self.bits(x);
        let signed = name.starts_with("llvm.s");
        let sub = name.contains("sub");
        let mul = name.contains("mul");
        if b > 64 {
            return Err(format!("unsupported {name}.i{b}"));
        }
        for a in [x, y] {
            self.operand(a, signed)?;
            if b < 64 {
                self.ins(if signed { I64ExtendI32S } else { I64ExtendI32U })
            }
        }
        let t = self.wide;
        self.seq([
            if mul {
                I64Mul
            } else if sub {
                I64Sub
            } else {
                I64Add
            },
            LocalTee(t),
        ]);
        if b < 64 {
            self.ins(I32WrapI64);
            let min = if signed { -(1i64 << (b - 1)) } else { 0 };
            let max = if signed { !min } else { (1i64 << b) - 1 };
            self.seq([
                LocalGet(t),
                I64Const(min),
                I64LtS,
                LocalGet(t),
                I64Const(max),
                I64GtS,
                I32Or,
            ]);
            if !signed && mul && b == 32 {
                self.ins(Drop);
                self.seq([LocalGet(t), I64Const(max), I64GtU])
            }
        } else if mul {
            // Division recovers the first operand iff multiplication was exact.
            // Avoid division by zero and the trapping MIN / -1 pair.
            self.get(y)?;
            self.seq([I64Eqz, If(w::BlockType::Result(I32)), I32Const(0), Else]);
            if signed {
                self.get(y)?;
                self.seq([I64Const(-1), I64Eq, If(w::BlockType::Result(I32))]);
                self.get(x)?;
                self.seq([I64Const(i64::MIN), I64Eq, Else])
            }
            self.ins(LocalGet(t));
            self.get(y)?;
            self.ins(if signed { I64DivS } else { I64DivU });
            self.get(x)?;
            self.ins(I64Ne);
            if signed {
                self.ins(End)
            }
            self.ins(End)
        } else if signed {
            self.get(x)?;
            self.ins(LocalGet(t));
            self.ins(I64Xor);
            self.get(y)?;
            if sub {
                self.get(x)?
            } else {
                self.ins(LocalGet(t))
            }
            self.seq([I64Xor, I64And, I64Const(0), I64LtS])
        } else {
            self.ins(LocalGet(t));
            self.get(x)?;
            self.ins(if sub { I64GtU } else { I64LtU })
        }
        Ok(())
    }
    pub(super) fn intrinsic(&mut self, v: Id, name: &str, args: &[Id]) -> EmitResult<()> {
        if wide_helper(self.plan.ir, v).is_some()
            || (args.first().is_some_and(|&x| self.bits(x) == 128)
                && name.ends_with(".with.overflow"))
        {
            return self.intrinsic128(v, name, args);
        }
        if name.ends_with(".with.overflow") {
            return self.overflow(name, args[0], args[1]);
        }
        if let Some(s) = helper(self.plan.ir, v) {
            for &a in args {
                self.get(a)?
            }
            self.ins(Call(self.plan.helpers[&s]));
            return Ok(());
        }
        let Some(&x) = args.first() else {
            return Err(format!("unsupported intrinsic {name}"));
        };
        let b = self.bits(x);
        if b > 64 {
            return Err(format!("unsupported {name}.i{b}"));
        }
        let wide = b == 64;
        macro_rules! width {
            ($a:ident,$b:ident) => {
                if wide {
                    $b
                } else {
                    $a
                }
            };
        }
        if name.ends_with(".sat") && !name.starts_with("llvm.fp") {
            let signed = name.starts_with("llvm.s");
            self.overflow(name, x, args[1])?;
            self.ins(LocalSet(self.tmp + 1));
            let limit = if signed {
                (1u64 << (b - 1)) - 1
            } else if name.contains("sub") {
                0
            } else {
                u64::MAX
            };
            let lane = Lane {
                kind: if wide { I64 } else { I32 },
                bits: b,
                off: 0,
            };
            self.ins(lane.constant(limit.into()));
            if signed {
                self.operand(x, true)?;
                if !wide {
                    self.ins(I64ExtendI32S)
                }
                self.seq([I64Const(63), I64ShrS]);
                if !wide {
                    self.ins(I32WrapI64)
                }
                self.ins(width!(I32Xor, I64Xor))
            }
            self.seq([LocalGet(self.tmp + 1), I32Eqz, Select]);
            return Ok(());
        }
        self.get(x)?;
        match name {
            "llvm.minimumnum" | "llvm.maximumnum" => {
                // Wasm min/max preserve signed zero but propagate either NaN. Select
                // the numeric operand when exactly one argument is a NaN.
                let y = args[1];
                self.get(y)?;
                self.ins(if name == "llvm.minimumnum" {
                    width!(F32Min, F64Min)
                } else {
                    width!(F32Max, F64Max)
                });
                self.get(y)?;
                self.get(x)?;
                self.get(x)?;
                self.seq([width!(F32Eq, F64Eq), Select]);
                self.get(x)?;
                self.get(y)?;
                self.get(y)?;
                self.seq([width!(F32Eq, F64Eq), Select]);
                return Ok(());
            }
            "llvm.fptoui.sat" | "llvm.fptosi.sat" if self.bits(v) < 32 => {
                let bits = self.bits(v);
                // Convert once (including the NaN-to-zero rule), then clamp the
                // narrower destination before the ordinary stored-width mask.
                if name == "llvm.fptosi.sat" {
                    let min = -(1i32 << (bits - 1));
                    self.seq([
                        width!(I32TruncSatF32S, I32TruncSatF64S),
                        LocalTee(self.tmp),
                        I32Const(min),
                        LocalGet(self.tmp),
                        I32Const(min),
                        I32GtS,
                        Select,
                        LocalTee(self.tmp),
                        I32Const(!min),
                        LocalGet(self.tmp),
                        I32Const(!min),
                        I32LtS,
                        Select,
                    ]);
                } else {
                    let max = (1i32 << bits) - 1;
                    self.seq([
                        width!(I32TruncSatF32U, I32TruncSatF64U),
                        LocalTee(self.tmp),
                        I32Const(max),
                        LocalGet(self.tmp),
                        I32Const(max),
                        I32LtU,
                        Select,
                    ]);
                }
                return Ok(());
            }
            "llvm.copysign" => {
                self.get(args[1])?;
                self.ins(width!(F32Copysign, F64Copysign));
                return Ok(());
            }
            "llvm.fshl" | "llvm.fshr" if args[0] == args[1] => {
                let left = name.ends_with("shl");
                if b < 32 {
                    self.get(args[2])?;
                    self.seq([
                        I32Const(b as i32 - 1),
                        I32And,
                        LocalTee(self.tmp),
                        if left { I32Shl } else { I32ShrU },
                    ]);
                    self.get(x)?;
                    self.seq([
                        I32Const(b as i32),
                        LocalGet(self.tmp),
                        I32Sub,
                        if left { I32ShrU } else { I32Shl },
                        I32Or,
                    ])
                } else {
                    self.get(args[2])?;
                    self.ins(if left {
                        width!(I32Rotl, I64Rotl)
                    } else {
                        width!(I32Rotr, I64Rotr)
                    })
                }
                return Ok(());
            }
            "llvm.bswap" | "llvm.bitreverse" => {
                // Swap adjacent groups, doubling their width at every step.
                let mut shift = if name == "llvm.bswap" { 8 } else { 1 };
                if !wide {
                    self.ins(I64ExtendI32U)
                }
                while shift < b {
                    let mask = (u64::MAX / ((1u64 << shift) + 1)) as i64;
                    self.seq([
                        LocalTee(self.wide),
                        I64Const(mask),
                        I64And,
                        I64Const(shift.into()),
                        I64Shl,
                        LocalGet(self.wide),
                        I64Const(shift.into()),
                        I64ShrU,
                        I64Const(mask),
                        I64And,
                        I64Or,
                    ]);
                    shift *= 2;
                }
                if !wide {
                    self.ins(I32WrapI64)
                }
                return Ok(());
            }
            "llvm.ctlz" if b < 32 => {
                self.seq([I32Clz, I32Const(32 - b as i32), I32Sub]);
                return Ok(());
            }
            "llvm.cttz" if b < 32 => {
                self.seq([I32Const(1 << b), I32Or, I32Ctz]);
                return Ok(());
            }
            _ => {}
        }
        self.ins(match name {
            "llvm.sqrt" => width!(F32Sqrt, F64Sqrt),
            "llvm.fabs" => width!(F32Abs, F64Abs),
            "llvm.ceil" => width!(F32Ceil, F64Ceil),
            "llvm.floor" => width!(F32Floor, F64Floor),
            "llvm.trunc" => width!(F32Trunc, F64Trunc),
            "llvm.ctpop" => width!(I32Popcnt, I64Popcnt),
            "llvm.ctlz" if b >= 32 => width!(I32Clz, I64Clz),
            "llvm.cttz" if b >= 32 => width!(I32Ctz, I64Ctz),
            "llvm.fptosi.sat" if self.bits(v) == 64 => width!(I64TruncSatF32S, I64TruncSatF64S),
            "llvm.fptoui.sat" if self.bits(v) == 64 => width!(I64TruncSatF32U, I64TruncSatF64U),
            "llvm.fptosi.sat" if self.bits(v) == 32 => width!(I32TruncSatF32S, I32TruncSatF64S),
            "llvm.fptoui.sat" if self.bits(v) == 32 => width!(I32TruncSatF32U, I32TruncSatF64U),
            _ => return Err(format!("unsupported intrinsic {name} ({b} bits)")),
        });
        Ok(())
    }
}

// compiler-rt's wasm32 ABI passes i128 as two i64s, low word first.
// Functions returning i128 take an explicit result pointer.
fn wide_helper(ir: &Ir, v: Id) -> Option<&'static str> {
    let n = &ir.nodes[v];
    let shape = |a: Id| &ir.types[ir.nodes[a].ty].shape;
    let wide = |a| matches!(shape(a), Shape::Int(128));
    match n.op {
        Op::Binary(op) if wide(v) => Some(match op {
            Binary::Mul => "__multi3",
            Binary::DivS => "__divti3",
            Binary::DivU => "__udivti3",
            Binary::RemS => "__modti3",
            Binary::RemU => "__umodti3",
            Binary::Shl => "__ashlti3",
            Binary::ShrU => "__lshrti3",
            Binary::ShrS => "__ashrti3",
            _ => return None,
        }),
        Op::Unary(Unary::ToFloat(s)) if wide(n.args[0]) => {
            Some(match (s, matches!(shape(v), Shape::Float(32))) {
                (true, true) => "__floattisf",
                (true, false) => "__floattidf",
                (false, true) => "__floatuntisf",
                (false, false) => "__floatuntidf",
            })
        }
        Op::Call(_) if !n.args.is_empty() => match ir.intrinsic(v)? {
            "llvm.smul.with.overflow" if wide(n.args[0]) => Some("__muloti4"),
            "llvm.umul.with.overflow" if wide(n.args[0]) => Some("__multi3"),
            "llvm.fptosi.sat" if wide(v) => Some(if matches!(shape(n.args[0]), Shape::Float(32)) {
                "__fixsfti"
            } else {
                "__fixdfti"
            }),
            "llvm.fptoui.sat" if wide(v) => Some(if matches!(shape(n.args[0]), Shape::Float(32)) {
                "__fixunssfti"
            } else {
                "__fixunsdfti"
            }),
            _ => None,
        },
        _ => None,
    }
}
pub(super) fn uses_scratch(ir: &Ir, v: Id) -> bool {
    wide_helper(ir, v).is_some_and(|h| !h.starts_with("__float"))
}
impl FunctionBody<'_> {
    fn word(&mut self, x: Id, hi: bool) -> EmitResult<()> {
        self.get_range(x, if hi { 8 } else { 0 }, 1)
    }
    fn add128(&mut self, x: Id, y: Id, sub: bool, overflow: Option<bool>) -> EmitResult<()> {
        let t = self.wide;
        let op = || if sub { I64Sub } else { I64Add };
        self.word(x, false)?;
        self.word(y, false)?;
        self.seq([op(), LocalTee(t)]);
        self.word(x, true)?;
        self.word(y, true)?;
        self.ins(op());
        self.ins(LocalGet(t));
        self.word(x, false)?;
        self.seq([if sub { I64GtU } else { I64LtU }, I64ExtendI32U, op()]);
        if let Some(signed) = overflow {
            self.ins(LocalTee(t + 1));
            if signed {
                self.word(x, true)?;
                self.seq([LocalGet(t + 1), I64Xor]);
                self.word(y, true)?;
                if sub {
                    self.word(x, true)?
                } else {
                    self.ins(LocalGet(t + 1))
                }
                self.seq([I64Xor, I64And, I64Const(0), I64LtS])
            } else {
                self.ins(LocalGet(t + 1));
                self.word(x, true)?;
                self.ins(if sub { I64GtU } else { I64LtU });
                self.ins(LocalGet(t + 1));
                self.word(x, true)?;
                self.seq([I64Eq, LocalGet(t)]);
                self.word(x, false)?;
                self.seq([if sub { I64GtU } else { I64LtU }, I32And, I32Or])
            }
        }
        Ok(())
    }
    fn helper128(&mut self, v: Id, a: &[Id]) -> EmitResult<()> {
        let name = wide_helper(self.plan.ir, v).ok_or("unsupported i128 helper")?;
        let result = !name.starts_with("__float");
        if result {
            self.ins(LocalGet(self.base))
        }
        self.get(a[0])?;
        if a.len() > 1 {
            if matches!(name, "__ashlti3" | "__ashrti3" | "__lshrti3") {
                self.word(a[1], false)?;
                self.ins(I32WrapI64)
            } else {
                self.get(a[1])?
            }
        }
        if name == "__muloti4" {
            self.seq([LocalGet(self.base), I32Const(16), I32Add])
        }
        self.ins(Call(self.plan.helpers[name]));
        if result {
            self.seq([
                LocalGet(self.base),
                I64Load(mem(0)),
                LocalGet(self.base),
                I64Load(mem(8)),
            ])
        }
        if name == "__muloti4" {
            self.seq([LocalGet(self.base), I32Load(mem(16))])
        }
        Ok(())
    }
    fn intrinsic128(&mut self, v: Id, name: &str, a: &[Id]) -> EmitResult<()> {
        match name {
            "llvm.sadd.with.overflow"
            | "llvm.uadd.with.overflow"
            | "llvm.ssub.with.overflow"
            | "llvm.usub.with.overflow" => self.add128(
                a[0],
                a[1],
                name.contains("sub"),
                Some(name.starts_with("llvm.s")),
            ),
            "llvm.smul.with.overflow" | "llvm.fptosi.sat" | "llvm.fptoui.sat" => {
                self.helper128(v, a)
            }
            "llvm.umul.with.overflow" => {
                self.helper128(v, a)?;
                // Nonzero high halves on both factors guarantee overflow. Otherwise
                // the high half of low*low plus the one cross product must fit in u64.
                let t = self.wide;
                for &x in a {
                    self.word(x, true)?;
                    self.ins(I64Eqz)
                }
                self.seq([I32Or, I32Eqz, LocalSet(self.tmp)]);
                for &(x, y) in &[(a[0], a[1]), (a[1], a[0])] {
                    self.word(x, true)?;
                    self.seq([I64Eqz, If(w::BlockType::Empty), Else, I64Const(-1)]);
                    self.word(x, true)?;
                    self.ins(I64DivU);
                    self.word(y, false)?;
                    self.seq([I64LtU, LocalGet(self.tmp), I32Or, LocalSet(self.tmp), End]);
                }
                self.seq([LocalTee(t), LocalGet(t)]);
                self.word(a[0], true)?;
                self.word(a[1], false)?;
                self.ins(I64Mul);
                self.word(a[1], true)?;
                self.word(a[0], false)?;
                self.seq([I64Mul, I64Add, I64LtU, LocalGet(self.tmp), I32Or]);
                Ok(())
            }
            _ => Err(format!("unsupported intrinsic {name}.i128")),
        }
    }
    fn arithmetic128(&mut self, v: Id, n: &Node) -> EmitResult<()> {
        let a = &n.args;
        let x = a[0];
        if wide_helper(self.plan.ir, v).is_some() {
            return self.helper128(v, a);
        }
        match n.op {
            Op::Unary(Unary::Cast(sign)) => {
                if self.bits(x) == 128 {
                    self.word(x, false)?;
                    if self.bits(v) <= 32 {
                        self.ins(I32WrapI64)
                    } else if self.bits(v) == 128 {
                        self.word(x, true)?
                    }
                } else {
                    self.operand(x, sign)?;
                    if self.bits(x) <= 32 {
                        self.ins(if sign { I64ExtendI32S } else { I64ExtendI32U })
                    }
                    if sign {
                        self.seq([
                            LocalTee(self.wide),
                            LocalGet(self.wide),
                            I64Const(63),
                            I64ShrS,
                        ])
                    } else {
                        self.ins(I64Const(0))
                    }
                }
            }
            Op::Unary(Unary::Not) => {
                for hi in [false, true] {
                    self.word(x, hi)?;
                    self.seq([I64Const(-1), I64Xor])
                }
            }
            Op::Unary(Unary::Neg) => {
                self.ins(I64Const(0));
                self.word(x, false)?;
                self.seq([I64Sub, I64Const(0)]);
                self.word(x, true)?;
                self.ins(I64Sub);
                self.word(x, false)?;
                self.seq([I64Eqz, I32Eqz, I64ExtendI32U, I64Sub])
            }
            Op::Binary(op @ (Binary::Add | Binary::Sub)) => {
                self.add128(x, a[1], matches!(op, Binary::Sub), None)?
            }
            Op::Binary(op @ (Binary::And | Binary::Or | Binary::Xor)) => {
                for hi in [false, true] {
                    self.word(x, hi)?;
                    self.word(a[1], hi)?;
                    self.ins(match op {
                        Binary::And => I64And,
                        Binary::Or => I64Or,
                        _ => I64Xor,
                    })
                }
            }
            Op::ICmp(q) => {
                use IntPredicate::*;
                let y = a[1];
                self.word(x, true)?;
                self.word(y, true)?;
                self.ins(I64Eq);
                self.word(x, false)?;
                self.word(y, false)?;
                self.ins(match q {
                    EQ | NE => I64Eq,
                    SLT | ULT => I64LtU,
                    SLE | ULE => I64LeU,
                    SGT | UGT => I64GtU,
                    SGE | UGE => I64GeU,
                });
                self.ins(I32And);
                if matches!(q, NE) {
                    self.ins(I32Eqz)
                } else if !matches!(q, EQ) {
                    self.word(x, true)?;
                    self.word(y, true)?;
                    self.ins(match q {
                        SGE | SGT => I64GtS,
                        SLE | SLT => I64LtS,
                        UGE | UGT => I64GtU,
                        _ => I64LtU,
                    });
                    self.ins(I32Or)
                }
            }
            _ => return Err(format!("unsupported i128 {:?}", n.op)),
        }
        Ok(())
    }
}
