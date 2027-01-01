//! Dynamic WASI linker and wasm function planner.
use super::*;
use hew_cabi::wasm_side::{with_custom_section, RUNTIME_SECTION};
use std::borrow::Cow;
use wasm_encoder::{self as w, Encode, Instruction as I, ValType as W};
use W::{F32, F64, I32, I64};
mod arithmetic;
mod body;
mod control;
type EmitResult<T> = Result<T, String>;
type Signature = (Vec<W>, Vec<W>);
pub struct Runtime {
    identity: String,
    exports: HashMap<String, Signature>,
}
impl Runtime {
    pub fn parse(bytes: &[u8]) -> EmitResult<Self> {
        use wasmparser::{ExternalKind as K, Payload as P, TypeRef as T, ValType as V};
        fn val(v: &V) -> EmitResult<W> {
            match v {
                V::I32 => Ok(I32),
                V::I64 => Ok(I64),
                V::F32 => Ok(F32),
                V::F64 => Ok(F64),
                _ => Err(format!("unsupported runtime type {v}")),
            }
        }
        let mut identity = None;
        let mut types = vec![];
        let mut funcs = vec![];
        let mut exports = HashMap::default();
        let mut loader = HashMap::default();
        for item in wasmparser::Parser::new(0).parse_all(bytes) {
            match item.map_err(|e| e.to_string())? {
                P::TypeSection(r) => {
                    for t in r.into_iter_err_on_gc_types() {
                        types.push(t.map_err(|e| e.to_string())?)
                    }
                }
                P::ImportSection(r) => {
                    for x in r.into_imports() {
                        if let T::Func(i) = x.map_err(|e| e.to_string())?.ty {
                            funcs.push(i)
                        }
                    }
                }
                P::MemorySection(r) => {
                    for memory in r {
                        let memory = memory.map_err(|e| e.to_string())?;
                        if memory.shared {
                            return Err("unsupported shared memory (wasm threads)".into());
                        }
                        if memory.memory64 {
                            return Err("unsupported memory64 runtime".into());
                        }
                    }
                }
                P::FunctionSection(r) => {
                    for f in r {
                        funcs.push(f.map_err(|e| e.to_string())?)
                    }
                }
                P::ExportSection(r) => {
                    for x in r {
                        let e = x.map_err(|e| e.to_string())?;
                        loader.insert(e.name, e.kind);
                        if e.kind == K::Func {
                            let ty = funcs
                                .get(e.index as usize)
                                .and_then(|&i| types.get(i as usize))
                                .ok_or("bad runtime function index")?;
                            exports.insert(
                                e.name.to_owned(),
                                (
                                    ty.params().iter().map(val).collect::<EmitResult<_>>()?,
                                    ty.results().iter().map(val).collect::<EmitResult<_>>()?,
                                ),
                            );
                        }
                    }
                }
                P::CustomSection(s) if s.name() == RUNTIME_SECTION => {
                    if identity.is_some() || s.data().is_empty() {
                        return Err("duplicate or empty hew.runtime section".into());
                    }
                    identity = Some(
                        std::str::from_utf8(s.data())
                            .map_err(|e| e.to_string())?
                            .into(),
                    )
                }
                _ => {}
            }
        }
        let identity = identity.ok_or("missing hew.runtime build id")?;
        for (n, k) in [
            ("memory", K::Memory),
            ("__indirect_function_table", K::Table),
            ("__stack_pointer", K::Global),
            ("malloc", K::Func),
            ("free", K::Func),
            ("__wasm_call_ctors", K::Func),
        ] {
            if loader.get(n) != Some(&k) {
                return Err(format!("runtime lacks {n}"));
            }
        }
        Ok(Self { identity, exports })
    }
}
#[derive(Clone, Copy, Debug)]
struct Lane {
    kind: W,
    off: u32,
    bits: u32,
}
fn mem(offset: u32) -> w::MemArg {
    w::MemArg {
        offset: offset.into(),
        align: 0,
        memory_index: 0,
    }
}
impl Lane {
    fn load(self, base: u32) -> I<'static> {
        let a = mem(base + self.off);
        match self.kind {
            I32 if self.bits <= 8 => I::I32Load8U(a),
            I32 if self.bits == 16 => I::I32Load16U(a),
            I32 => I::I32Load(a),
            I64 => I::I64Load(a),
            F32 => I::F32Load(a),
            F64 => I::F64Load(a),
            _ => unreachable!(),
        }
    }
    fn store(self, base: u32) -> I<'static> {
        let a = mem(base + self.off);
        match self.kind {
            I32 if self.bits <= 8 => I::I32Store8(a),
            I32 if self.bits == 16 => I::I32Store16(a),
            I32 => I::I32Store(a),
            I64 => I::I64Store(a),
            F32 => I::F32Store(a),
            F64 => I::F64Store(a),
            _ => unreachable!(),
        }
    }
    fn constant(self, b: u128) -> I<'static> {
        match self.kind {
            I32 => I::I32Const(b as i32),
            I64 => I::I64Const(b as i64),
            F32 => I::F32Const(w::Ieee32::new(b as u32)),
            F64 => I::F64Const(w::Ieee64::new(b as u64)),
            _ => unreachable!(),
        }
    }
}
impl Ir {
    fn symbol(&self, id: Id) -> &Symbol {
        let Op::Function(s) = &self.nodes[id].op else {
            unreachable!()
        };
        s
    }
    fn intrinsic(&self, id: Id) -> Option<&str> {
        if let Op::Call(f) = self.nodes[id].op {
            self.symbol(f).intrinsic.as_deref()
        } else {
            None
        }
    }
    fn lanes(&self, t: Id, off: u32, out: &mut Vec<Lane>) -> EmitResult<()> {
        let l = &self.types[t];
        match &l.shape {
            Shape::Void => {}
            Shape::Struct(fields, _) => {
                for (&f, &o) in fields.iter().zip(&l.offsets) {
                    self.lanes(f, off + o, out)?
                }
            }
            Shape::Array(e, n) => {
                if *n > 65536 {
                    return Err(format!("unsupported aggregate with {n} elements"));
                }
                for i in 0..*n {
                    self.lanes(*e, off + i * self.types[*e].size, out)?
                }
            }
            Shape::Int(128) => {
                for i in [0, 8] {
                    out.push(Lane {
                        kind: I64,
                        bits: 64,
                        off: off + i,
                    })
                }
            }
            shape => {
                let (kind, bits) = match shape {
                    Shape::Int(n) => (if *n <= 32 { I32 } else { I64 }, *n),
                    Shape::Ptr => (I32, 32),
                    Shape::Float(32) => (F32, 32),
                    Shape::Float(64) => (F64, 64),
                    _ => return Err(format!("unsupported value {shape:?}")),
                };
                out.push(Lane { kind, bits, off })
            }
        }
        if out.len() > 50000 {
            return Err("aggregate exceeds wasm local limit".into());
        }
        Ok(())
    }
    fn sig(&self, t: Id) -> EmitResult<Signature> {
        let Shape::Fn(p, r) = &self.types[t].shape else {
            return Err("expected function type".into());
        };
        let (mut a, mut b) = (vec![], vec![]);
        for &i in p {
            self.lanes(i, 0, &mut a)?
        }
        self.lanes(*r, 0, &mut b)?;
        Ok((
            a.iter().map(|l| l.kind).collect(),
            b.iter().map(|l| l.kind).collect(),
        ))
    }
    fn field(&self, t: Id, i: u32) -> EmitResult<u32> {
        let l = &self.types[t];
        match l.shape {
            Shape::Struct(..) => l
                .offsets
                .get(i as usize)
                .copied()
                .ok_or_else(|| "invalid struct index".into()),
            Shape::Array(e, n) if i < n => Ok(i * self.types[e].size),
            _ => Err("invalid aggregate field".into()),
        }
    }
}
#[derive(Default)]
struct Types {
    section: w::TypeSection,
    ids: HashMap<Signature, u32>,
}
impl Types {
    fn add(&mut self, s: Signature) -> u32 {
        *self.ids.entry(s).or_insert_with_key(|(p, r)| {
            let id = self.section.len();
            self.section
                .ty()
                .function(p.iter().copied(), r.iter().copied());
            id
        })
    }
}
const SP: u32 = 0;
const DATA: u32 = 1;
const TABLE: u32 = 2;
#[derive(Default, Clone, Copy)]
struct ValueSlot {
    // One entry per SSA value. Symbols use the module index and relocation
    // offset. Instructions use the local number and optional frame offset.
    index: u32,
    offset: u32,
    local: u32,
    spill: Option<u32>,
    // A phi reads its operands on predecessor edges. Count every phi use
    // as crossing a block, even on a self-edge, to prevent early local reuse.
    cross: bool,
    uses: u32,
    promoted: bool,
    stacked: bool,
    live_across_suspend: bool,
}
struct ModulePlan<'a> {
    context: &'a Context,
    lanes: Vec<Vec<Lane>>,
    ir: &'a Ir,
    slots: Vec<ValueSlot>,
    types: Types,
    helpers: HashMap<String, u32>,
    callback: u32,
    max_locals: usize,
    /// The program runs on a stack that the host's probe cannot see.
    suspends: bool,
}
fn reserve(p: &mut u32, n: u32, align: u32) -> EmitResult<u32> {
    if align > 16 || !align.is_power_of_two() {
        return Err(format!("unsupported alignment {align}"));
    }
    let start = p.next_multiple_of(align);
    *p = start
        .checked_add(n)
        .filter(|&n| n < i32::MAX as u32)
        .ok_or("wasm32 layout overflow")?;
    Ok(start)
}
impl ModulePlan<'_> {
    fn init(&self, id: Id, off: u32, data: &mut [u8], fix: &mut w::Function) -> EmitResult<()> {
        let n = &self.ir.nodes[id];
        let l = &self.ir.types[n.ty];
        let slice = data
            .get_mut(off as usize..(off + l.size) as usize)
            .ok_or("invalid initializer")?;
        match &n.op {
            Op::Bytes(b) => slice.copy_from_slice(b),
            Op::Bits(0) => {}
            Op::Bits(v) => slice.copy_from_slice(&v.to_le_bytes()[..l.size as usize]),
            Op::Aggregate => {
                for (i, &a) in n.args.iter().enumerate() {
                    self.init(a, off + self.ir.field(n.ty, i as u32)?, data, fix)?
                }
            }
            Op::Address(s) => {
                // An active segment can copy constant bytes but cannot add
                // loader bases to embedded pointers. Patch those words before
                // any constructor can dereference them.
                let base = if matches!(self.ir.nodes[*s].op, Op::Function(_)) {
                    TABLE
                } else {
                    DATA
                };
                for i in [
                    I::GlobalGet(DATA),
                    I::GlobalGet(base),
                    I::I32Const(self.slots[*s].offset as i32),
                    I::I32Add,
                    I::I32Store(mem(off)),
                ] {
                    fix.instruction(&i);
                }
            }
            _ => return Err(format!("unsupported global initializer {:?}", n.op)),
        }
        Ok(())
    }
}
impl Module<'_> {
    pub fn emit(&self, runtime: &Runtime) -> EmitResult<Vec<u8>> {
        let ir = &*self.0.ir.borrow();
        if let Some(e) = &ir.error {
            return Err(e.clone());
        }
        let mut types = Types::default();
        let callback = types.add((vec![I32], vec![]));
        let mut p = ModulePlan {
            context: self.0,
            lanes: vec![vec![]; ir.types.len()],
            ir,
            slots: vec![ValueSlot::default(); ir.nodes.len()],
            types,
            helpers: HashMap::default(),
            callback,
            max_locals: 0,
            suspends: false,
        };
        let mut m = w::Module::new();
        let mut imports = w::ImportSection::new();
        let mut funcs = w::FunctionSection::new();
        let mut code = w::CodeSection::new();
        let mut exports = w::ExportSection::new();
        imports.import(
            "env",
            "memory",
            w::MemoryType {
                minimum: 0,
                maximum: None,
                memory64: false,
                shared: false,
                page_size_log2: None,
            },
        );
        imports.import(
            "env",
            "__indirect_function_table",
            w::TableType {
                element_type: w::RefType::FUNCREF,
                minimum: 0,
                maximum: None,
                table64: false,
                shared: false,
            },
        );
        for n in ["__stack_pointer", "__memory_base", "__table_base"] {
            imports.import(
                "env",
                n,
                w::GlobalType {
                    val_type: I32,
                    mutable: n == "__stack_pointer",
                    shared: false,
                },
            );
        }
        // Keep a source location for imports, preferring an authored call
        // over an earlier use by synthesized glue.
        let mut references = vec![None; ir.nodes.len()];
        let mut needs = std::collections::BTreeMap::new();
        for (id, n) in ir.nodes.iter().enumerate() {
            match n.op {
                Op::Call(f) | Op::Address(f) => {
                    let first = references[f].get_or_insert(id);
                    if ir.nodes[*first].site.is_none() && n.site.is_some() {
                        *first = id;
                    }
                }
                _ => {}
            }
            // Materialize a layout once for SSA operands. A global may be a
            // very large byte array that never becomes a wasm local.
            if (n.block.is_some() || matches!(n.op, Op::Param)) && p.lanes[n.ty].is_empty() {
                ir.lanes(n.ty, 0, &mut p.lanes[n.ty])?
            }
            if let Op::Indirect(t) = n.op {
                p.slots[id].index = p.types.add(ir.sig(t)?);
            }
            for &a in &n.args {
                let ty = ir.nodes[a].ty;
                if n.block.is_some() && p.lanes[ty].is_empty() {
                    ir.lanes(ty, 0, &mut p.lanes[ty])?;
                }
                p.slots[a].uses += 1;
                if ir.nodes[a].block != n.block || matches!(n.op, Op::Phi(_)) {
                    p.slots[a].cross = true
                }
            }
            if let Some(helper) = arithmetic::helper(ir, id) {
                let expected = arithmetic::helper_signature(&helper);
                if let Some(signature) = runtime.exports.get(&helper) {
                    if signature != &expected {
                        self.0.site.set(n.site);
                        return Err(format!(
                            "unsupported runtime signature for {helper}: {signature:?}"
                        ));
                    }
                }
                needs.entry(helper).or_insert(n.site);
            }
        }
        let mut count = 0;
        for &f in &ir.functions {
            let s = ir.symbol(f);
            if !s.blocks.is_empty() || s.intrinsic.is_some() {
                continue;
            }
            let Some(reference) = references[f] else {
                continue;
            };
            self.0.site.set(ir.nodes[reference].site);
            let sig = ir.sig(ir.nodes[f].ty)?;
            let want = runtime
                .exports
                .get(&s.name)
                .ok_or_else(|| format!("runtime does not export {}", s.name))?;
            if &sig != want {
                return Err(format!(
                    "unsupported ABI for {}: {sig:?}, runtime {want:?}",
                    s.name
                ));
            }
            imports.import("env", &s.name, w::EntityType::Function(p.types.add(sig)));
            p.slots[f].index = count;
            self.0.site.set(None);
            p.helpers.insert(s.name.clone(), count);
            count += 1;
        }
        for (name, site) in needs {
            if p.helpers.contains_key(&name) {
                continue;
            }
            self.0.site.set(site);
            let sig = runtime
                .exports
                .get(&name)
                .ok_or_else(|| format!("runtime does not export {name}"))?;
            imports.import(
                "env",
                &name,
                w::EntityType::Function(p.types.add(sig.clone())),
            );
            self.0.site.set(None);
            p.helpers.insert(name, count);
            count += 1;
        }
        p.suspends = p
            .helpers
            .keys()
            .any(|name| hew_cabi::wasm_side::uses_net(name));
        let mut definitions = vec![];
        let mut table = vec![];
        let mut entry = false;
        for &f in &ir.functions {
            let s = ir.symbol(f);
            if s.blocks.is_empty() {
                continue;
            }
            let coro = s
                .blocks
                .iter()
                .flat_map(|&b| &ir.blocks[b].inst)
                .any(|&i| ir.intrinsic(i) == Some("llvm.coro.begin"));
            let index = count + funcs.len();
            p.slots[f].index = index;
            let mut sig = ir.sig(ir.nodes[f].ty)?;
            funcs.function(p.types.add(sig.clone()));
            if s.name == "_start" {
                entry = true;
                exports.export("_start", w::ExportKind::Func, index);
            }
            let callback_base = if coro {
                if sig.1 != [I32] {
                    return Err(format!("unsupported coroutine result {}", s.name));
                }
                sig.0.extend([I32, I32]);
                funcs.function(p.types.add(sig));
                funcs.function(callback);
                funcs.function(callback);
                let slot = table.len() as u32;
                table.extend([index + 2, index + 3]);
                Some(slot)
            } else {
                None
            };
            definitions.push((f, callback_base));
        }
        if !entry {
            return Err("missing WASI entry point _start".into());
        }
        let mut seen = vec![false; ir.nodes.len()];
        for n in &ir.nodes {
            if let Op::Address(s) = n.op {
                if matches!(ir.nodes[s].op, Op::Function(_)) && !seen[s] {
                    seen[s] = true;
                    p.slots[s].offset = table.len() as u32;
                    table.push(p.slots[s].index)
                }
            }
        }
        let mut size = 0;
        let mut ctors = ir.ctors.clone();
        for &g in &ir.globals {
            let n = &ir.nodes[g];
            let Op::Global(name, _) = &n.op else {
                unreachable!()
            };
            if name == "llvm.global_ctors" {
                for &rec in &ir.nodes[n.args[0]].args {
                    let a = &ir.nodes[rec].args;
                    let Op::Address(f) = ir.nodes[a[1]].op else {
                        return Err("unsupported constructor".into());
                    };
                    ctors.push(f)
                }
                continue;
            }
            if name.starts_with("llvm.") {
                return Err(format!("unsupported global {name}"));
            }
            if n.args.is_empty() {
                return Err(format!("unresolved global {name}"));
            }
            let l = &ir.types[n.ty];
            p.slots[g].offset = reserve(&mut size, l.size, l.align.max(n.align))?;
        }
        if size > 64 * 1024 * 1024 {
            return Err("static data exceeds 64 MiB".into());
        }
        let mut data = vec![0; size as usize];
        // Resolve addresses after the loader supplies both bases and before
        // constructors run. No host-side GOT entries are needed.
        let mut fix = w::Function::new([]);
        for &g in &ir.globals {
            let n = &ir.nodes[g];
            if matches!(&n.op,Op::Global(name,_) if name=="llvm.global_ctors") {
                continue;
            }
            p.init(n.args[0], p.slots[g].offset, &mut data, &mut fix)?;
        }
        for (f, callback_base) in definitions {
            p.body(f, callback_base, &mut code)
                .map_err(|e| format!("{}: {e}", ir.symbol(f).name))?;
        }
        for f in ctors {
            if ir.sig(ir.nodes[f].ty)? != (vec![], vec![]) {
                return Err(format!("invalid constructor {}", ir.symbol(f).name));
            }
            fix.instruction(&I::Call(p.slots[f].index));
        }
        fix.instruction(&I::End);
        exports.export(
            "__wasm_call_ctors",
            w::ExportKind::Func,
            count + funcs.len(),
        );
        funcs.function(p.types.add((vec![], vec![])));
        code.function(&fix);
        // dylink.0 MEM_INFO uses byte counts and base-two alignment exponents.
        let mut header = vec![];
        for x in [size, 4, table.len() as u32, 0] {
            x.encode(&mut header)
        }
        let mut dylink = vec![1];
        header.len().encode(&mut dylink);
        dylink.extend(header);
        m.section(&w::CustomSection {
            name: "dylink.0".into(),
            data: dylink.into(),
        });
        m.section(&p.types.section)
            .section(&imports)
            .section(&funcs)
            .section(&exports);
        let mut elems = w::ElementSection::new();
        elems.active(
            None,
            &w::ConstExpr::global_get(TABLE),
            w::Elements::Functions(table.into()),
        );
        m.section(&elems).section(&code);
        let mut d = w::DataSection::new();
        d.active(0, &w::ConstExpr::global_get(DATA), data);
        m.section(&d);
        // Large bodies can use far more engine stack than their linear
        // marker suggests. Let a browser shorten its probe interval.
        m.section(&w::CustomSection {
            name: hew_cabi::wasm_side::STACK_SECTION.into(),
            data: (p.max_locals as u32).to_le_bytes().as_slice().into(),
        });
        Ok(with_custom_section(
            m.finish(),
            RUNTIME_SECTION,
            runtime.identity.as_bytes(),
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn runtime() -> Runtime {
        Runtime {
            identity: "test".into(),
            exports: HashMap::default(),
        }
    }

    #[test]
    fn refuses_unsupported_types_and_unresolved_imports() {
        let ctx = Context::create();
        assert!(ctx
            .custom_width_int_type(24.try_into().unwrap())
            .unwrap_err()
            .contains("i24"));
        let m = ctx.create_module("unresolved");
        let t = ctx.void_type().fn_type(&[], false);
        let entry = m.add_function("_start", t, None);
        let missing = m.add_function("missing_runtime_symbol", t, None);
        let b = ctx.create_builder();
        b.position_at_end(ctx.append_basic_block(entry, "entry"));
        b.build_call(missing, &[], "").unwrap();
        b.build_return(None).unwrap();
        assert!(m
            .emit(&runtime())
            .unwrap_err()
            .contains("missing_runtime_symbol"));
        assert!(Intrinsic::find("llvm.unknown.with.overflow").is_none());
    }

    #[test]
    fn back_edge_swaps_both_phi_values_before_the_next_iteration() {
        let ctx = Context::create();
        let module = ctx.create_module("swap");
        let f = module.add_function("_start", ctx.void_type().fn_type(&[], false), None);
        let b = ctx.create_builder();
        // Deliberately place the exit ahead of the loop in block order.
        let [entry, exit, header] =
            ["entry", "exit", "header"].map(|name| ctx.append_basic_block(f, name));
        let t = ctx.i64_type();
        let one = t.const_int(1, false);
        let two = t.const_int(2, false);
        b.position_at_end(entry);
        b.build_unconditional_branch(header).unwrap();
        b.position_at_end(header);
        let x = b.build_phi(t, "x").unwrap();
        let y = b.build_phi(t, "y").unwrap();
        let turn = b.build_phi(t, "turn").unwrap();
        let next = b
            .build_int_add(turn.as_basic_value().into_int_value(), one, "next")
            .unwrap();
        x.add_incoming(&[(&one, entry), (&y.as_basic_value(), header)]);
        y.add_incoming(&[(&two, entry), (&x.as_basic_value(), header)]);
        turn.add_incoming(&[(&t.const_zero(), entry), (&next, header)]);
        let again = b
            .build_int_compare(IntPredicate::ULT, next, t.const_int(4, false), "again")
            .unwrap();
        b.build_conditional_branch(again, header, exit).unwrap();
        b.position_at_end(exit);
        for (name, value) in [("x", x), ("y", y)] {
            let g = module.add_global(t, None, name);
            g.set_initializer(&t.const_zero());
            b.build_store(g.as_pointer_value(), value.as_basic_value())
                .unwrap();
        }
        b.build_return(None).unwrap();
        check_memory(&module, &[2, 1]);
        // A correct result from the fallback alone would miss a regression
        // in how the single-entry cycle is compiled.
        let mut saw_loop = false;
        for part in wasmparser::Parser::new(0).parse_all(&module.emit(&runtime()).unwrap()) {
            if let wasmparser::Payload::CodeSectionEntry(body) = part.unwrap() {
                for op in body.get_operators_reader().unwrap() {
                    match op.unwrap() {
                        wasmparser::Operator::Loop { .. } => saw_loop = true,
                        wasmparser::Operator::BrTable { .. } => {
                            panic!("dispatcher in a natural loop")
                        }
                        _ => {}
                    }
                }
            }
        }
        assert!(saw_loop);
    }

    #[test]
    fn entry_paths_through_interlocking_cycles_match_a_bounded_walk() {
        // Each pair gives the destinations on even and odd visits. Keep a
        // history in base eight so taking a wrong edge cannot pass unnoticed.
        let ctx = Context::create();
        let m = ctx.create_module("walk");
        let f = m.add_function("_start", ctx.void_type().fn_type(&[], false), None);
        let b = ctx.create_builder();
        let t = ctx.i64_type();
        let int = |x| t.const_int(x, false);
        b.position_at_end(ctx.append_basic_block(f, "entry"));
        let step = b.build_alloca(t, "step").unwrap();
        let trace = b.build_alloca(t, "trace").unwrap();
        let mut expected = vec![];
        // The fixed sequence covers disconnected blocks, self-edges and
        // a multi-entry cycle nested in a loop with a single entry.
        let mut rand = 12_345_u32;
        for _ in 0..100 {
            let mut graph = [[0usize; 2]; 5];
            for edge in graph.iter_mut().flatten() {
                rand = rand.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
                *edge = ((rand >> 16) % 5) as usize;
            }
            let blocks = graph.map(|_| ctx.append_basic_block(f, "step"));
            let exit = ctx.append_basic_block(f, "exit");
            b.build_store(step, int(0)).unwrap();
            b.build_store(trace, int(0)).unwrap();
            b.build_unconditional_branch(blocks[0]).unwrap();
            for (i, [even, odd]) in graph.iter().copied().enumerate() {
                b.position_at_end(blocks[i]);
                let old = b.build_load(t, trace, "trace").unwrap().into_int_value();
                let shifted = b.build_int_mul(old, int(8), "shift").unwrap();
                let updated = b.build_int_add(shifted, int(i as u64), "record").unwrap();
                b.build_store(trace, updated).unwrap();
                let count = b.build_load(t, step, "step").unwrap().into_int_value();
                let next = b.build_int_add(count, int(1), "next").unwrap();
                b.build_store(step, next).unwrap();
                let done = b
                    .build_int_compare(IntPredicate::EQ, next, int(20), "done")
                    .unwrap();
                let fork = ctx.append_basic_block(f, "fork");
                b.build_conditional_branch(done, exit, fork).unwrap();
                b.position_at_end(fork);
                let bit = b.build_and(count, int(1), "bit").unwrap();
                let test = b
                    .build_int_compare(IntPredicate::EQ, bit, int(0), "even")
                    .unwrap();
                b.build_conditional_branch(test, blocks[even], blocks[odd])
                    .unwrap();
            }
            b.position_at_end(exit);
            let result = m.add_global(t, None, &format!("trace{}", expected.len()));
            result.set_initializer(&int(0));
            b.build_store(
                result.as_pointer_value(),
                b.build_load(t, trace, "path").unwrap(),
            )
            .unwrap();
            let mut node = 0;
            let mut path = 0;
            for i in 0..20 {
                path = path * 8 + node as u64;
                node = graph[node][i % 2];
            }
            expected.push(path);
        }
        b.build_return(None).unwrap();
        check_memory(&m, &expected);
    }

    #[test]
    fn irreducible_loop_with_parallel_phi_moves_and_wide_add() {
        let ctx = Context::create();
        let m = ctx.create_module("cycle");
        let f = m.add_function("_start", ctx.void_type().fn_type(&[], false), None);
        let b = ctx.create_builder();
        let [entry, left, right, end] =
            ["entry", "left", "right", "end"].map(|s| ctx.append_basic_block(f, s));
        let t = ctx.i128_type();
        let one = t.const_int(1, false);
        let two = t.const_int(2, false);
        let zero = t.const_zero();
        b.position_at_end(entry);
        b.build_conditional_branch(ctx.bool_type().const_all_ones(), left, right)
            .unwrap();
        b.position_at_end(left);
        let x = b.build_phi(t, "x").unwrap();
        let y = b.build_phi(t, "y").unwrap();
        let count = b.build_phi(t, "count").unwrap();
        let xa = x.as_basic_value();
        let ya = y.as_basic_value();
        let n = count.as_basic_value().into_int_value();
        let again = b
            .build_int_compare(IntPredicate::ULT, n, one, "again")
            .unwrap();
        b.build_conditional_branch(again, right, end).unwrap();
        b.position_at_end(right);
        let a = b.build_phi(t, "a").unwrap();
        let d = b.build_phi(t, "d").unwrap();
        let c = b.build_phi(t, "c").unwrap();
        a.add_incoming(&[(&one, entry), (&ya, left)]);
        d.add_incoming(&[(&two, entry), (&xa, left)]);
        c.add_incoming(&[(&zero, entry), (&n, left)]);
        let next = b
            .build_int_add(c.as_basic_value().into_int_value(), one, "next")
            .unwrap();
        b.build_unconditional_branch(left).unwrap();
        x.add_incoming(&[(&one, entry), (&a.as_basic_value(), right)]);
        y.add_incoming(&[(&two, entry), (&d.as_basic_value(), right)]);
        count.add_incoming(&[(&zero, entry), (&next, right)]);
        b.position_at_end(end);
        let data = m.add_global(t, None, "result");
        data.set_initializer(&zero);
        b.build_store(data.as_pointer_value(), xa).unwrap();
        b.build_return(None).unwrap();
        // Both incoming values must be read before either assignment.
        check_memory(&m, &[2, 0]);
    }

    #[test]
    fn constructor_follows_relocated_pointers_and_checks_i128_carry() {
        let ctx = Context::create();
        let m = ctx.create_module("ctor");
        let sig = ctx.void_type().fn_type(&[], false);
        let add = m.add_function("add", sig, None);
        let init = m.add_function("init", sig, None);
        let main = m.add_function("_start", sig, None);
        let ptr = ctx.ptr_type(AddressSpace::default());
        let t = ctx.i128_type();
        let data = m.add_global(t, None, "data");
        data.set_initializer(&t.const_zero());
        let overflow = m.add_global(ctx.bool_type(), None, "overflow");
        overflow.set_initializer(&ctx.bool_type().const_zero());
        let address = m.add_global(ptr, None, "address");
        address.set_initializer(&data.as_pointer_value());
        let function = m.add_global(ptr, None, "function");
        function.set_initializer(&add.as_global_value().as_pointer_value());
        m.register_ctor(init);
        let b = ctx.create_builder();
        b.position_at_end(ctx.append_basic_block(init, "entry"));
        let callback = b.build_load(ptr, function.as_pointer_value(), "").unwrap();
        b.build_indirect_call(sig, callback.into_pointer_value(), &[], "")
            .unwrap();
        b.build_return(None).unwrap();
        b.position_at_end(ctx.append_basic_block(add, "entry"));
        let dest = b.build_load(ptr, address.as_pointer_value(), "").unwrap();
        let checked = Intrinsic::find("llvm.sadd.with.overflow")
            .unwrap()
            .get_declaration(&m, &[t.into()])
            .unwrap();
        let max = t.const_int_arbitrary_precision(&[u64::MAX, i64::MAX as u64]);
        let checked_sum = b
            .build_call(checked, &[max.into(), t.const_int(1, false).into()], "")
            .unwrap()
            .basic()
            .unwrap();
        b.build_store(
            dest.into_pointer_value(),
            b.build_extract_value(checked_sum, 0, "").unwrap(),
        )
        .unwrap();
        b.build_store(
            overflow.as_pointer_value(),
            b.build_extract_value(checked_sum, 1, "").unwrap(),
        )
        .unwrap();
        b.build_return(None).unwrap();
        b.position_at_end(ctx.append_basic_block(main, "entry"));
        b.build_return(None).unwrap();
        // i128::MIN followed by the overflow byte and the relocated data pointer.
        check_memory(&m, &[0, 1 << 63, 1 | (16 << 32)]);
    }

    #[test]
    fn checked_byte_sum_truncates_the_value_and_preserves_the_flag() {
        let ctx = Context::create();
        let m = ctx.create_module("checked");
        let main = m.add_function("_start", ctx.void_type().fn_type(&[], false), None);
        let b = ctx.create_builder();
        b.position_at_end(ctx.append_basic_block(main, "entry"));
        let byte = ctx.i8_type();
        let word = ctx.i64_type();
        let add = Intrinsic::find("llvm.uadd.with.overflow")
            .unwrap()
            .get_declaration(&m, &[byte.into()])
            .unwrap();
        let pair = b
            .build_call(
                add,
                &[
                    byte.const_all_ones().into(),
                    byte.const_int(2, false).into(),
                ],
                "",
            )
            .unwrap()
            .basic()
            .unwrap();
        let sum = b.build_extract_value(pair, 0, "").unwrap().into_int_value();
        let flag = b.build_extract_value(pair, 1, "").unwrap().into_int_value();
        let equal = b
            .build_int_compare(IntPredicate::EQ, sum, byte.const_int(1, false), "")
            .unwrap();
        let boolean = b.build_int_z_extend(equal, byte, "").unwrap();
        let signed = b.build_int_s_extend(flag, byte, "").unwrap();
        let low = b
            .build_int_truncate(word.const_int(256, false), byte, "")
            .unwrap();
        // Widen again so a stray high bit is observable even after the store.
        for (name, value) in [
            ("sum", sum),
            ("equal", boolean),
            ("mask", signed),
            ("low", low),
        ] {
            let data = m.add_global(word, None, name);
            data.set_initializer(&word.const_zero());
            let wide = b.build_int_z_extend(value, word, "").unwrap();
            b.build_store(data.as_pointer_value(), wide).unwrap();
        }
        b.build_return(None).unwrap();
        check_memory(&m, &[1, 1, 255, 0]);
    }

    #[test]
    fn signed_c_arguments_keep_their_narrow_bit_patterns() {
        let ctx = Context::create();
        let module = ctx.create_module("narrow");
        let start = module.add_function("_start", ctx.void_type().fn_type(&[], false), None);
        let byte = ctx.i8_type();
        let half = ctx.i16_type();
        let callback = module.add_function(
            "callback",
            ctx.void_type().fn_type(&[byte.into(), half.into()], false),
            None,
        );
        let builder = ctx.create_builder();
        builder.position_at_end(ctx.append_basic_block(start, "entry"));
        let call = builder
            .build_call(
                callback,
                &[byte.const_all_ones().into(), half.const_all_ones().into()],
                "",
            )
            .unwrap();
        let sign = ctx.create_enum_attribute(Attribute::get_named_enum_kind_id("signext"), 0);
        for i in 0..2 {
            call.add_attribute(AttributeLoc::Param(i), sign);
            callback.add_attribute(AttributeLoc::Param(i), sign);
        }
        builder.build_return(None).unwrap();
        builder.position_at_end(ctx.append_basic_block(callback, "entry"));
        for (arg, name) in callback.get_param_iter().zip(["byte", "half"]) {
            let result = module.add_global(ctx.i64_type(), None, name);
            result.set_initializer(&ctx.i64_type().const_zero());
            let wide = builder
                .build_int_z_extend(arg.into_int_value(), ctx.i64_type(), name)
                .unwrap();
            builder
                .build_store(result.as_pointer_value(), wide)
                .unwrap();
        }
        builder.build_return(None).unwrap();
        check_memory(&module, &[255, 65535]);
    }

    fn check_memory(module: &Module, words: &[u64]) {
        let bytes = module.emit(&runtime()).unwrap();
        wasmparser::Validator::new().validate_all(&bytes).unwrap();
        // Execution uses GNU timeout. Keep validation portable on other hosts.
        if !cfg!(target_os = "linux") {
            return;
        }
        let mut child = std::process::Command::new("timeout")
            .args([
                "-k",
                "10",
                "20",
                "node",
                "-e",
                r#"
            const memory = new WebAssembly.Memory({initial:1});
            const env = {memory, __memory_base:16, __table_base:2,
                __stack_pointer:new WebAssembly.Global({value:"i32",mutable:true},65536),
                __indirect_function_table:new WebAssembly.Table({initial:3,element:"anyfunc"})};
            const program=new WebAssembly.Module(require("node:fs").readFileSync(0));
            const {exports: guest}=new WebAssembly.Instance(program,{env});
            guest.__wasm_call_ctors();
            guest._start();
            const view = new DataView(memory.buffer);
            process.argv.slice(1).forEach((word, i) =>
              require("node:assert").strictEqual(view.getBigUint64(16+8*i,true), BigInt(word)));
            "#,
            ])
            .args(words.iter().map(u64::to_string))
            .stdin(std::process::Stdio::piped())
            .spawn()
            .unwrap();
        std::io::Write::write_all(&mut child.stdin.take().unwrap(), &bytes).unwrap();
        assert!(child.wait().unwrap().success());
    }
}
