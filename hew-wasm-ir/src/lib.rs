//! Indexed SSA for the wasm32 subset used by Hew's physical lowering.
//! A [`Context`] owns one [`Module`]. Handles borrow it and carry a dense index.
//! The shared physical lowering uses [`builder::Builder`] to record typed
//! instructions and arbitrary control flow. [`Module::emit`] lays out storage,
//! splits coroutines and writes a relocatable WASI module for a [`Runtime`].
pub mod builder;
mod emit;
pub mod types;
pub mod values;
pub use emit::Runtime;
use rustc_hash::FxHashMap as HashMap;
use std::{
    cell::{Cell, RefCell},
    ffi::CStr,
};
pub use types::*;
pub use values::*;
pub const TRIPLE: &str = "wasm32-wasip1";
pub mod context {
    pub use crate::Context;
}
pub mod basic_block {
    pub use crate::BasicBlock;
}
pub mod module {
    pub use crate::{Linkage, Module};
}
pub mod targets {
    pub use crate::{TargetData, TargetMachine};
}
pub mod attributes {
    pub use crate::{Attribute, AttributeLoc};
}
pub mod intrinsics {
    pub use crate::Intrinsic;
}

type Id = usize;
#[derive(Default)]
pub struct Context {
    ir: RefCell<Ir>,
    /// The physical operation being lowered or encoded. A refusal leaves its
    /// location here so the caller can resolve it against the source snapshot.
    pub site: Cell<Option<SourceSite>>,
}
#[derive(Clone, Copy, Debug)]
pub struct SourceSite {
    pub file: u32,
    pub offset: u32,
}

#[derive(Default)]
struct Ir {
    types: Vec<Layout>,
    intern: HashMap<Shape, Id>,
    nodes: Vec<Node>,
    /// Constants of one type and value are one node, so handles compare them.
    constants: HashMap<(Id, Constant, Vec<Id>), Id>,
    blocks: Vec<Block>,
    functions: Vec<Id>,
    globals: Vec<Id>,
    symbols: HashMap<String, Id>,
    ctors: Vec<Id>,
    error: Option<String>,
}
#[derive(Clone, Debug)]
struct Node {
    site: Option<SourceSite>,
    ty: Id,
    op: Op,
    args: Vec<Id>,
    align: u32,
    attrs: Vec<(AttributeLoc, Attribute)>,
    block: Option<Id>,
}
#[derive(Clone, Debug)]
struct Symbol {
    name: String,
    linkage: Linkage,
    blocks: Vec<Id>,
    intrinsic: Option<String>,
    params: Vec<Id>,
}
#[derive(Clone, Debug)]
enum Op {
    Function(Box<Symbol>),
    Global(String, Linkage),
    Param,
    Address(Id),
    Bits(u128),
    Bytes(Vec<u8>),
    Aggregate,
    Alloca(Id),
    Load,
    Store,
    Copy,
    Cas,
    Gep(u32, Vec<u32>),
    Extract(u32),
    Insert(u32),
    Unary(Unary),
    Binary(Binary),
    ICmp(IntPredicate),
    FCmp(FloatPredicate),
    Select,
    Call(Id),
    Indirect(Id),
    Phi(Vec<Id>),
    Br(Id),
    Cond(Id, Id),
    Switch(Id, Vec<(u128, Id)>),
    Return,
    Unreachable,
}
#[derive(PartialEq, Eq, Hash)]
enum Constant {
    Address(Id),
    Bits(u128),
    Bytes(Vec<u8>),
    Aggregate,
}
#[derive(Clone, Copy, Debug)]
enum Unary {
    Neg,
    Not,
    FNeg,
    Cast(bool),
    ToFloat(bool),
    BitCast,
}
#[derive(Clone, Copy, Debug)]
enum Binary {
    Add,
    Sub,
    Mul,
    DivS,
    DivU,
    RemS,
    RemU,
    And,
    Or,
    Xor,
    Shl,
    ShrS,
    ShrU,
    FAdd,
    FSub,
    FMul,
    FDiv,
    FRem,
}
#[derive(Clone, Copy, Debug)]
pub enum IntPredicate {
    EQ,
    NE,
    SGE,
    SGT,
    SLE,
    SLT,
    UGE,
    UGT,
    ULE,
    ULT,
}
#[derive(Clone, Copy, Debug)]
pub enum FloatPredicate {
    OEQ,
    OGE,
    OGT,
    OLE,
    OLT,
    ONE,
    ORD,
    UNE,
    UNO,
}
#[derive(Clone, Copy, Debug)]
pub enum AtomicOrdering {
    Acquire,
    Monotonic,
    Release,
}
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Linkage {
    External,
    Internal,
    Private,
    Appending,
}
#[derive(Default, Clone, Copy, Debug)]
pub struct AddressSpace(u32);
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum AttributeLoc {
    Function,
    Param(u32),
    Return,
}
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Attribute(u32, u64);
impl Attribute {
    pub fn get_named_enum_kind_id(s: &str) -> u32 {
        s.bytes()
            .fold(1u32, |v, b| v.wrapping_mul(31).wrapping_add(b.into()))
    }
    pub fn get_enum_kind_id(self) -> u32 {
        self.0
    }
    pub fn get_enum_value(self) -> u64 {
        self.1
    }
}
struct Block {
    func: Id,
    index: usize,
    inst: std::collections::VecDeque<Id>,
}
#[derive(Clone, Copy)]
pub struct Handle<'a> {
    ctx: &'a Context,
    id: Id,
}
impl<'a> Handle<'a> {
    fn new(ctx: &'a Context, id: Id) -> Self {
        Self { ctx, id }
    }
}
impl std::fmt::Debug for Handle<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "#{}", self.id)
    }
}
impl PartialEq for Handle<'_> {
    fn eq(&self, r: &Self) -> bool {
        self.id == r.id && std::ptr::eq(self.ctx, r.ctx)
    }
}
impl Eq for Handle<'_> {}
impl Context {
    pub fn create() -> Self {
        Self::default()
    }
    pub fn create_module(&self, _: &str) -> Module<'_> {
        Module(self)
    }
    pub fn create_builder(&self) -> builder::Builder<'_> {
        builder::Builder(self, Cell::new(None))
    }
    fn node(&self, ty: Id, op: Op, args: Vec<Id>) -> Handle<'_> {
        let mut ir = self.ir.borrow_mut();
        let n = ir.nodes.len();
        let constant = match &op {
            Op::Address(of) => Some(Constant::Address(*of)),
            Op::Bits(bits) => Some(Constant::Bits(*bits)),
            Op::Bytes(bytes) => Some(Constant::Bytes(bytes.clone())),
            Op::Aggregate => Some(Constant::Aggregate),
            _ => None,
        };
        if let Some(constant) = constant {
            let id = *ir
                .constants
                .entry((ty, constant, args.clone()))
                .or_insert(n);
            if id != n {
                return Handle::new(self, id);
            }
        }
        ir.nodes.push(Node {
            site: self.site.get(),
            ty,
            op,
            args,
            attrs: vec![],
            align: 0,
            block: None,
        });
        Handle::new(self, n)
    }
    fn refuse(&self, s: impl Into<String>) {
        self.ir.borrow_mut().error.get_or_insert_with(|| s.into());
    }
    pub fn create_enum_attribute(&self, k: u32, v: u64) -> Attribute {
        Attribute(k, v)
    }
    pub fn create_type_attribute(&self, k: u32, t: BasicTypeEnum) -> Attribute {
        Attribute(k, t.id() as u64)
    }
    pub fn append_basic_block(&self, f: FunctionValue, _: &str) -> BasicBlock<'_> {
        let mut ir = self.ir.borrow_mut();
        let id = ir.blocks.len();
        let func = f.0.id;
        let Op::Function(s) = &mut ir.nodes[func].op else {
            unreachable!()
        };
        let index = s.blocks.len();
        s.blocks.push(id);
        ir.blocks.push(Block {
            func,
            index,
            inst: Default::default(),
        });
        BasicBlock(Handle::new(self, id))
    }
    pub fn token_none(&self) -> Id {
        self.bool_type().const_zero().0.id
    }
}
pub struct Module<'a>(&'a Context);
impl<'a> Module<'a> {
    pub fn get_context(&self) -> &'a Context {
        self.0
    }
    pub fn get_triple(&self) -> Text {
        TargetMachine.get_triple()
    }
    pub fn get_data_layout(&self) -> Text {
        TargetData.get_data_layout()
    }
    pub fn set_triple(&self, t: &Text) {
        if t.0 != self.get_triple().0 {
            self.0.refuse("unsupported target triple")
        }
    }
    pub fn set_data_layout(&self, t: &Text) {
        if t.0 != self.get_data_layout().0 {
            self.0.refuse("unsupported data layout")
        }
    }
    pub fn add_function(
        &self,
        n: &str,
        ty: FunctionType<'a>,
        l: Option<Linkage>,
    ) -> FunctionValue<'a> {
        let params = ty
            .get_param_types()
            .iter()
            .map(|p| self.0.node(p.id(), Op::Param, vec![]).id)
            .collect();
        let v = self.0.node(
            ty.0.id,
            Op::Function(Box::new(Symbol {
                name: n.into(),
                linkage: l.unwrap_or(Linkage::External),
                blocks: vec![],
                intrinsic: None,
                params,
            })),
            vec![],
        );
        let mut ir = self.0.ir.borrow_mut();
        ir.functions.push(v.id);
        ir.symbols.insert(n.into(), v.id);
        FunctionValue(v)
    }
    pub fn add_global(
        &self,
        t: impl BasicType<'a>,
        _: Option<AddressSpace>,
        n: &str,
    ) -> GlobalValue<'a> {
        let v = self
            .0
            .node(t.id(), Op::Global(n.into(), Linkage::External), vec![]);
        let mut ir = self.0.ir.borrow_mut();
        ir.globals.push(v.id);
        ir.symbols.insert(n.into(), v.id);
        GlobalValue(v)
    }
    pub fn get_function(&self, n: &str) -> Option<FunctionValue<'a>> {
        let ir = self.0.ir.borrow();
        let i = *ir.symbols.get(n)?;
        matches!(ir.nodes[i].op, Op::Function(_)).then_some(FunctionValue(Handle::new(self.0, i)))
    }
    pub fn get_global(&self, n: &str) -> Option<GlobalValue<'a>> {
        let ir = self.0.ir.borrow();
        let i = *ir.symbols.get(n)?;
        matches!(ir.nodes[i].op, Op::Global(..)).then_some(GlobalValue(Handle::new(self.0, i)))
    }
    pub fn get_functions(&self) -> impl Iterator<Item = FunctionValue<'a>> {
        let c = self.0;
        c.ir.borrow()
            .functions
            .clone()
            .into_iter()
            .map(move |i| FunctionValue(Handle::new(c, i)))
    }
    pub fn register_ctor(&self, f: FunctionValue) {
        self.0.ir.borrow_mut().ctors.push(f.0.id);
    }
}

pub struct Intrinsic(String);
impl Intrinsic {
    pub fn find(n: &str) -> Option<Self> {
        // Intrinsic suffixes alone do not identify the operation.
        match n {
            "llvm.coro.id"
            | "llvm.coro.alloc"
            | "llvm.coro.begin"
            | "llvm.coro.size"
            | "llvm.coro.suspend"
            | "llvm.coro.end"
            | "llvm.coro.free"
            | "llvm.coro.resume"
            | "llvm.coro.destroy"
            | "llvm.stacksave"
            | "llvm.lifetime.start"
            | "llvm.lifetime.end"
            | "llvm.trap"
            | "llvm.smul.with.overflow"
            | "llvm.umul.with.overflow"
            | "llvm.sadd.with.overflow"
            | "llvm.uadd.with.overflow"
            | "llvm.ssub.with.overflow"
            | "llvm.usub.with.overflow"
            | "llvm.ssub.sat"
            | "llvm.usub.sat"
            | "llvm.sadd.sat"
            | "llvm.uadd.sat"
            | "llvm.ctpop"
            | "llvm.ctlz"
            | "llvm.cttz"
            | "llvm.fshl"
            | "llvm.fshr"
            | "llvm.bswap"
            | "llvm.bitreverse"
            | "llvm.fptosi.sat"
            | "llvm.fptoui.sat"
            | "llvm.minimumnum"
            | "llvm.maximumnum"
            | "llvm.copysign"
            | "llvm.fabs"
            | "llvm.sqrt"
            | "llvm.ceil"
            | "llvm.floor"
            | "llvm.trunc"
            | "llvm.powi"
            | "llvm.acos"
            | "llvm.asin"
            | "llvm.atan"
            | "llvm.atan2"
            | "llvm.cos"
            | "llvm.cosh"
            | "llvm.exp"
            | "llvm.exp2"
            | "llvm.fma"
            | "llvm.log"
            | "llvm.log2"
            | "llvm.log10"
            | "llvm.pow"
            | "llvm.round"
            | "llvm.sin"
            | "llvm.sinh"
            | "llvm.tan"
            | "llvm.tanh" => Some(Self(n.to_owned())),
            _ => None,
        }
    }
    pub fn get_declaration<'a>(
        &self,
        m: &Module<'a>,
        types: &[BasicTypeEnum<'a>],
    ) -> Option<FunctionValue<'a>> {
        let c = m.0;
        let name = format!("{}.{types:?}", self.0);
        if let Some(f) = m.get_function(&name) {
            return Some(f);
        }
        let ptr = c.ptr_type(AddressSpace::default()).into();
        let flag = c.bool_type().into();
        let ret = match self.0.as_str() {
            "llvm.coro.id" | "llvm.coro.alloc" => Some(flag),
            "llvm.coro.suspend" => Some(c.i8_type().into()),
            "llvm.coro.begin" | "llvm.coro.free" | "llvm.stacksave" => Some(ptr),
            "llvm.coro.end"
            | "llvm.coro.resume"
            | "llvm.coro.destroy"
            | "llvm.trap"
            | "llvm.lifetime.start"
            | "llvm.lifetime.end" => None,
            n if n.ends_with(".with.overflow") => {
                Some(c.struct_type(&[*types.first()?, flag], false).into())
            }
            _ => types.first().copied(),
        };
        let params = if self.0.starts_with("llvm.lifetime.") {
            vec![ptr]
        } else {
            vec![]
        };
        let t = ret.map_or_else(
            || c.void_type().fn_type(&params, false),
            |r| r.fn_type(&params, false),
        );
        let f = m.add_function(&name, t, None);
        if let Op::Function(s) = &mut c.ir.borrow_mut().nodes[f.0.id].op {
            s.intrinsic = Some(self.0.clone())
        }
        Some(f)
    }
}
