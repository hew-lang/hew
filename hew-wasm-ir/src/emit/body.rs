//! Emit structured wasm from the control plan and transfer phis in parallel.
use super::control::{Control, Step};
use super::*;
use w::BlockType::Empty;
use I::*;

pub(super) struct FunctionBody<'a> {
    pub plan: &'a ModulePlan<'a>,
    pub function: w::Function,
    control: Control,
    pc: u32,
    pub base: u32,
    frame: u32,
    callback_base: Option<u32>,
    size: u32,
    stack: u32,
    pub tmp: u32,
    pub wide: u32,
    saves: Vec<Id>,
    entry: Id,
    edges: HashMap<(Id, Id), Vec<(Id, Id)>>,
}
impl ModulePlan<'_> {
    // An alloca is a mutable wasm local only when every use accesses the
    // exact scalar type. Any derived address, alias or partial write vetoes
    // promotion. In a coroutine also require a store in the same block before
    // each load, proving the old contents dead on every re-entry.
    fn plan_locals(&mut self, s: &Symbol, control: &Control, coroutine: bool) {
        let ir = self.ir;
        for &b in &s.blocks {
            for &v in &ir.blocks[b].inst {
                if let Op::Alloca(t) = ir.nodes[v].op {
                    self.slots[v].promoted = self.lanes[t].len() == 1
                        && matches!(
                            ir.types[t].shape,
                            Shape::Int(_) | Shape::Float(_) | Shape::Ptr
                        );
                }
            }
        }
        for &b in &s.blocks {
            for &v in &ir.blocks[b].inst {
                let n = &ir.nodes[v];
                let unused = self.slots[v].uses == 0;
                for (i, &x) in n.args.iter().enumerate() {
                    let value = &ir.nodes[x];
                    let slot = &mut self.slots[x];
                    if let Op::Alloca(t) = value.op {
                        if !slot.promoted {
                            continue;
                        }
                        let write = match n.op {
                            Op::Store if i == 0 && ir.nodes[n.args[1]].ty == t => true,
                            // The memcpy result aliases the destination.
                            Op::Copy
                                if i == 0
                                    && unused
                                    && matches!(ir.nodes[n.args[2]].op, Op::Bits(bytes) if bytes == u128::from(ir.types[t].size))
                                    && self.lanes[t][0].bits >= 8 =>
                            {
                                true
                            }
                            Op::Load if i == 0 && n.ty == t => false,
                            _ => {
                                slot.promoted = false;
                                continue;
                            }
                        };
                        // Allocas have no function index. Use it here as a
                        // one-based block number for the last direct store.
                        if write {
                            slot.index = b as u32 + 1;
                        } else if coroutine && slot.index != b as u32 + 1 {
                            slot.promoted = false;
                        }
                    } else if coroutine && slot.cross {
                        if let Some(def) = value.block {
                            let read = if let Op::Phi(pred) = &n.op {
                                pred[i]
                            } else {
                                b
                            };
                            slot.live_across_suspend |= control.segment[ir.blocks[def].index]
                                != control.segment[ir.blocks[read].index];
                        }
                    }
                }
            }
        }
        // Only fold an adjacent, single-use result when its consumer reads
        // that operand first and exactly once. No instruction is reordered.
        for &b in &s.blocks {
            let inst = &ir.blocks[b].inst;
            for (&v, &next) in inst.iter().zip(inst.iter().skip(1)) {
                let n = &ir.nodes[v];
                let consumer = &ir.nodes[next];
                if self.slots[v].cross
                    || self.slots[v].uses != 1
                    || self.lanes[n.ty].len() != 1
                    || matches!(n.op, Op::Phi(_) | Op::Alloca(_))
                    || ir.intrinsic(v) == Some("llvm.coro.begin")
                {
                    continue;
                }
                let first = match consumer.op {
                    Op::Cond(..) | Op::Return | Op::Gep(..) => true,
                    Op::ICmp(_)
                    | Op::Binary(_)
                    | Op::Unary(
                        Unary::Cast(_)
                        | Unary::ToFloat(_)
                        | Unary::FNeg
                        | Unary::Not
                        | Unary::BitCast,
                    ) => !matches!(ir.types[consumer.ty].shape, Shape::Int(128)),
                    Op::Load => self.lanes[consumer.ty].len() == 1,
                    Op::Store if self.slots[consumer.args[0]].promoted => {
                        self.slots[v].stacked = consumer.args[1] == v;
                        continue;
                    }
                    _ => false,
                };
                self.slots[v].stacked = first && consumer.args.first() == Some(&v);
            }
        }
    }

    pub(super) fn body(
        &mut self,
        id: Id,
        callback_base: Option<u32>,
        code: &mut w::CodeSection,
    ) -> EmitResult<()> {
        let ir = self.ir;
        let s = ir.symbol(id);
        let control = Control::new(ir, &s.blocks)?;
        self.plan_locals(s, &control, callback_base.is_some());
        let index = self.slots[id].index;
        let args = ir.sig(ir.nodes[id].ty)?.0;
        let frame = args.len() as u32;
        let mut params = 0;
        for &a in &s.params {
            self.slots[a].local = params;
            params += self.lanes[ir.nodes[a].ty].len() as u32
        }
        if callback_base.is_some() {
            // Ramp, shared body, then ABI callbacks. Re-entry supplies the frame and
            // the offset of the successor saved by the last suspend.
            let mut ramp = w::Function::new([]);
            for i in 0..params {
                ramp.instruction(&LocalGet(i));
            }
            ramp.instruction(&I32Const(0))
                .instruction(&I32Const(0))
                .instruction(&Call(index + 1))
                .instruction(&End);
            code.function(&ramp);
            params += 2;
        }
        let pc = params;
        let base = pc + 1;
        let tmp = pc + 2;
        let wide = pc + 5;
        // Reuse scalar locals at the last use inside a block. Cross-block values
        // have dedicated slots, so backedges and parallel phi moves need no fixups.
        let mut free: [Vec<u32>; 4] = Default::default();
        let class = |k| match k {
            I32 => 0,
            I64 => 1,
            F32 => 2,
            F64 => 3,
            _ => unreachable!(),
        };
        let mut locals = vec![I32, I32, I32, I32, I32, I64, I64, I64];
        // Reserve a shadow-stack marker for each segment that reads stacksave.
        let mut stack = if callback_base.is_some()
            && s.blocks
                .iter()
                .flat_map(|&b| &ir.blocks[b].inst)
                .any(|&i| ir.intrinsic(i) == Some("llvm.stacksave"))
        {
            16
        } else {
            0
        };
        if s.blocks
            .iter()
            .flat_map(|&b| &ir.blocks[b].inst)
            .any(|&i| arithmetic::uses_scratch(ir, i))
        {
            stack += 32;
        }
        // Switched-resume ABI, in wasm32 bytes. The runtime reads the
        // resume and destroy table indices at 0 and 4. The callbacks read
        // their saved successor block numbers at 8 and 12 respectively.
        let mut size = 16;
        let mut saves = vec![];
        let mut edges = HashMap::<_, Vec<_>>::default();
        for &v in s
            .params
            .iter()
            .chain(s.blocks.iter().flat_map(|&b| ir.blocks[b].inst.iter()))
        {
            let n = &ir.nodes[v];
            for &a in &n.args {
                let slot = &mut self.slots[a];
                slot.uses -= 1;
                let value = &ir.nodes[a];
                let fields = &self.lanes[value.ty];
                if slot.uses == 0
                    && !slot.cross
                    && value.block.is_some()
                    && !matches!(value.op, Op::Alloca(_))
                    && !slot.stacked
                    && fields.len() == 1
                {
                    free[class(fields[0].kind)].push(slot.local);
                }
            }
            let slot = &mut self.slots[v];
            if let Op::Alloca(t) = n.op {
                if slot.promoted {
                    slot.local = params + locals.len() as u32;
                    locals.push(self.lanes[t][0].kind);
                    continue;
                }
                let l = &ir.types[t];
                let heap = callback_base.is_some();
                slot.offset = reserve(
                    if heap { &mut size } else { &mut stack },
                    l.size.max(1),
                    l.align.max(n.align),
                )?;
                continue;
            }
            if let Op::Phi(pred) = &n.op {
                for (&b, &a) in pred.iter().zip(&n.args) {
                    edges.entry((b, n.block.unwrap())).or_default().push((v, a));
                }
            }
            if slot.stacked {
                continue;
            }
            if !matches!(n.op, Op::Param) {
                let fields = &self.lanes[n.ty];
                slot.local = if !slot.cross && fields.len() == 1 {
                    free[class(fields[0].kind)].pop().unwrap_or_else(|| {
                        locals.push(fields[0].kind);
                        params + locals.len() as u32 - 1
                    })
                } else {
                    let first = params + locals.len() as u32;
                    locals.extend(fields.iter().map(|l| l.kind));
                    first
                }
            }
            // Preserve invocation parameters and any SSA value whose uses
            // might be reached through a different coroutine invocation.
            if callback_base.is_some()
                && (slot.live_across_suspend || matches!(n.op, Op::Param))
                && ir.intrinsic(v) != Some("llvm.coro.begin")
            {
                let l = &ir.types[n.ty];
                slot.spill = Some(reserve(&mut size, l.size, l.align)?);
                saves.push(v);
            }
        }
        if locals.len() > 50000 {
            return Err("function exceeds wasm local limit".into());
        }
        self.max_locals = self.max_locals.max(params as usize + locals.len());
        if self.suspends {
            // Browsers give the separate stack about 1 MiB, as much as the
            // linear stack, and unoptimized code keeps each local in 8 bytes.
            // Charge a call's frames here so the entry check sees them.
            const FRAME: u32 = 96;
            let mut slots = params + locals.len() as u32;
            let mut frames = 1;
            if callback_base.is_some() {
                slots += params;
                frames += 1;
            }
            stack += slots * 8 + frames * FRAME;
        }
        if stack > 1024 * 1024 {
            return Err(format!(
                "frame of {stack} bytes exceeds the WASI shadow stack"
            ));
        }
        let mut b = FunctionBody {
            plan: self,
            control,
            function: w::Function::new_with_locals_types(locals),
            pc,
            base,
            frame,
            callback_base,
            size: size.next_multiple_of(16),
            stack: stack.next_multiple_of(16),
            tmp,
            wide,
            saves,
            entry: s.blocks[0],
            edges,
        };
        // C callers may sign-extend narrow arguments into their i32 lanes.
        // Restore the SSA invariant before a comparison, widening or frame save.
        for &param in &s.params {
            for (index, lane) in self.lanes[ir.nodes[param].ty].iter().enumerate() {
                if lane.bits < 32 {
                    let local = self.slots[param].local + index as u32;
                    b.seq([
                        LocalGet(local),
                        I32Const((1 << lane.bits) - 1),
                        I32And,
                        LocalSet(local),
                    ]);
                }
            }
        }
        if b.stack > 0 {
            b.seq([
                GlobalGet(SP),
                I32Const(b.stack as i32),
                I32Sub,
                LocalTee(base),
                GlobalSet(SP),
            ])
        }
        if callback_base.is_some() {
            b.seq([
                LocalGet(frame),
                If(Empty),
                LocalGet(frame),
                LocalGet(frame + 1),
                I32Add,
                I32Load(mem(0)),
                LocalSet(pc),
            ]);
            for &v in &b.saves {
                for (i, l) in self.lanes[ir.nodes[v].ty].iter().enumerate() {
                    b.function
                        .instruction(&LocalGet(frame))
                        .instruction(&l.load(self.slots[v].spill.unwrap()))
                        .instruction(&LocalSet(self.slots[v].local + i as u32));
                }
            }
            b.ins(End);
        }
        for step in std::mem::take(&mut b.control.steps) {
            let (block, depth) = match step {
                Step::Open {
                    repeat,
                    reset,
                    blocks,
                    table,
                } => {
                    if reset {
                        b.seq([I32Const(0), LocalSet(pc)])
                    }
                    if repeat {
                        b.ins(Loop(Empty))
                    }
                    for _ in 0..blocks {
                        b.ins(Block(Empty))
                    }
                    match table.as_slice() {
                        [] => {}
                        // Skip disconnected blocks ordered before the entry.
                        [entry] => b.ins(Br(*entry)),
                        _ => {
                            let entry = table[0];
                            b.seq([LocalGet(pc), BrTable(Cow::Owned(table), entry)]);
                        }
                    }
                    continue;
                }
                Step::End => {
                    b.ins(End);
                    continue;
                }
                Step::Body(block, depth) => (block, depth),
            };
            let inst = &ir.blocks[block].inst;
            let mut terminated = false;
            for (k, &v) in inst.iter().enumerate() {
                let n = &ir.nodes[v];
                if ir.intrinsic(v) == Some("llvm.coro.suspend") {
                    let Some(&sw) = inst.get(k + 1) else {
                        return Err("missing coro.suspend switch".into());
                    };
                    if k + 2 != inst.len() {
                        return Err("unsupported coro.suspend continuation".into());
                    }
                    b.suspend(v, sw, depth)?;
                    terminated = true;
                    break;
                }
                if terminated {
                    return Err("instruction after terminator".into());
                }
                terminated = matches!(
                    n.op,
                    Op::Return | Op::Unreachable | Op::Br(_) | Op::Cond(..) | Op::Switch(..)
                );
                b.instruction(v, n, block, depth)
                    .inspect_err(|_| self.context.site.set(n.site))?;
            }
            if !terminated {
                return Err(format!("unterminated block {block}"));
            }
        }
        b.seq([Unreachable, End]);
        code.function(&b.function);
        if callback_base.is_some() {
            for offset in [8, 12] {
                let mut f = w::Function::new([]);
                for &kind in &args {
                    f.instruction(
                        &Lane {
                            kind,
                            bits: 32,
                            off: 0,
                        }
                        .constant(0),
                    );
                }
                f.instruction(&LocalGet(0))
                    .instruction(&I32Const(offset))
                    .instruction(&Call(index + 1))
                    .instruction(&Drop)
                    .instruction(&End);
                code.function(&f);
            }
        }
        Ok(())
    }
}

impl FunctionBody<'_> {
    pub fn ins(&mut self, i: I<'static>) {
        self.function.instruction(&i);
    }
    pub fn seq<const N: usize>(&mut self, s: [I<'static>; N]) {
        for i in s {
            self.ins(i)
        }
    }
    pub fn node(&self, v: Id) -> &Node {
        &self.plan.ir.nodes[v]
    }
    pub fn bits(&self, v: Id) -> u32 {
        match self.plan.ir.types[self.node(v).ty].shape {
            Shape::Int(n) | Shape::Float(n) => n,
            Shape::Ptr => 32,
            _ => 0,
        }
    }
    pub fn get(&mut self, v: Id) -> EmitResult<()> {
        self.get_range(v, 0, u32::MAX)
    }
    pub(super) fn get_range(&mut self, v: Id, start: u32, len: u32) -> EmitResult<()> {
        let p = self.plan;
        let n = &p.ir.nodes[v];
        if p.slots[v].stacked {
            return Ok(());
        }
        let end = start.saturating_add(len);
        match &n.op {
            Op::Address(s) => self.seq([
                GlobalGet(if matches!(p.ir.nodes[*s].op, Op::Function(_)) {
                    TABLE
                } else {
                    DATA
                }),
                I32Const(p.slots[*s].offset as i32),
                I32Add,
            ]),
            Op::Alloca(_) => {
                if p.slots[v].promoted {
                    return Err("address of promoted alloca".into());
                }
                let base = if self.callback_base.is_some() {
                    self.frame
                } else {
                    self.base
                };
                self.seq([LocalGet(base), I32Const(p.slots[v].offset as i32), I32Add])
            }
            Op::Aggregate => {
                for (i, &a) in n.args.iter().enumerate() {
                    let off = p.ir.field(n.ty, i as u32)?;
                    let size = p.ir.types[p.ir.nodes[a].ty].size;
                    if off < end && off + size > start {
                        self.get_range(a, start.saturating_sub(off), end - off)?
                    }
                }
            }
            Op::Bits(x) => {
                for l in &p.lanes[n.ty] {
                    if (start..end).contains(&l.off) {
                        self.ins(l.constant(if l.off == 8 { *x >> 64 } else { *x }))
                    }
                }
            }
            Op::Bytes(b) => {
                for i in start..end.min(b.len() as u32) {
                    self.ins(I32Const(b[i as usize].into()))
                }
            }
            _ if p.ir.intrinsic(v) == Some("llvm.coro.begin") => self.ins(LocalGet(self.frame)),
            _ => {
                for (i, l) in p.lanes[n.ty].iter().enumerate() {
                    if (start..end).contains(&l.off) {
                        self.ins(LocalGet(p.slots[v].local + i as u32))
                    }
                }
            }
        }
        Ok(())
    }
    // A store or select walks the lanes in order. Index the local or
    // constant directly instead of scanning the aggregate for each field.
    fn lane(&mut self, v: Id, i: usize, l: Lane) -> EmitResult<()> {
        let n = &self.plan.ir.nodes[v];
        match n.op {
            Op::Bits(x) => self.ins(l.constant(if l.off == 8 { x >> 64 } else { x })),
            Op::Address(_) | Op::Alloca(_) | Op::Aggregate | Op::Bytes(_) => {
                return self.get_range(v, l.off, 1)
            }
            _ if self.plan.ir.intrinsic(v) == Some("llvm.coro.begin") => {
                self.ins(LocalGet(self.frame))
            }
            _ => self.ins(LocalGet(self.plan.slots[v].local + i as u32)),
        }
        Ok(())
    }
    fn save(&mut self, v: Id) {
        let p = self.plan;
        let Some(off) = p.slots[v].spill else { return };
        for (i, l) in p.lanes[p.ir.nodes[v].ty].iter().enumerate() {
            self.seq([
                LocalGet(self.frame),
                LocalGet(p.slots[v].local + i as u32),
                l.store(off),
            ])
        }
    }
    fn set(&mut self, v: Id) {
        let p = self.plan;
        let n = &p.ir.nodes[v];
        // Keep narrow integers zero-extended in i32 locals. Masking an
        // already normalized boolean between a comparison and a branch
        // forces the engine to materialize the flag in a register.
        for (i, l) in p.lanes[n.ty].iter().enumerate().rev() {
            let normalized = match n.op {
                Op::ICmp(_) | Op::FCmp(_) | Op::Extract(_) => true,
                Op::Load => l.bits >= 8,
                Op::Unary(Unary::Cast(false)) => self.bits(n.args[0]) < l.bits,
                // Only the flag is a comparison. The arithmetic result
                // still needs truncation, even when the operation overflowed.
                Op::Call(_) if i == 1 && l.bits == 1 => {
                    p.ir.intrinsic(v)
                        .is_some_and(|name| name.ends_with(".with.overflow"))
                }
                _ => false,
            };
            if l.bits < 32 && !normalized {
                self.seq([I32Const((1 << l.bits) - 1), I32And])
            }
            if !p.slots[v].stacked {
                self.ins(LocalSet(p.slots[v].local + i as u32))
            }
        }
        if p.slots[v].spill.is_some() && n.block != Some(self.entry) {
            self.ins(LocalGet(self.frame));
            self.ins(If(Empty));
            self.save(v);
            self.ins(End)
        }
    }
    fn transfer(&mut self, b: Id, d: Id) -> EmitResult<()> {
        if let Some(moves) = self.edges.get(&(b, d)).cloned() {
            for &(_, a) in &moves {
                self.get(a)?
            }
            for (v, _) in moves.into_iter().rev() {
                self.set(v)
            }
        }
        Ok(())
    }
    fn edge(&mut self, b: Id, d: Id, depth: u32) -> EmitResult<()> {
        self.transfer(b, d)?;
        let blocks = &self.plan.ir.blocks;
        let (b, d) = (blocks[b].index, blocks[d].index);
        if !self.control.next(b, d) {
            let (relative, case) = self.control.branch(b, d, depth)?;
            if let Some(pc) = case {
                self.seq([I32Const(pc as i32), LocalSet(self.pc)])
            }
            self.ins(Br(relative));
        }
        Ok(())
    }

    // A direct conditional branch consumes its condition on the stack. An
    // edge with phi copies or a dispatch index needs its own instruction arm.
    fn conditional(&mut self, b: Id, d: Id, depth: u32) -> EmitResult<()> {
        let blocks = &self.plan.ir.blocks;
        let (relative, case) = self
            .control
            .branch(blocks[b].index, blocks[d].index, depth)?;
        if case.is_none() && !self.edges.contains_key(&(b, d)) {
            self.ins(BrIf(relative));
        } else {
            self.ins(If(Empty));
            self.transfer(b, d)?;
            if let Some(pc) = case {
                self.seq([I32Const(pc as i32), LocalSet(self.pc)])
            }
            self.seq([Br(relative + 1), End]);
        }
        Ok(())
    }
    fn restore(&mut self) {
        if self.stack != 0 {
            self.seq([
                LocalGet(self.base),
                I32Const(self.stack as i32),
                I32Add,
                GlobalSet(SP),
            ])
        }
    }
    fn suspend(&mut self, v: Id, sw: Id, depth: u32) -> EmitResult<()> {
        let ir = self.plan.ir;
        let n = &ir.nodes[sw];
        let Op::Switch(exit, arms) = &n.op else {
            return Err("unsupported coro.suspend without switch".into());
        };
        if n.args != [v] || arms.len() != 2 || self.callback_base.is_none() {
            return Err("unsupported coro.suspend switch".into());
        }
        let frame = self.frame;
        for (arm, off) in [(0, 8), (1, 12)] {
            let &(_, dest) = arms
                .iter()
                .find(|a| a.0 == arm)
                .ok_or("unsupported coro.suspend case")?;
            if self.edges.contains_key(&(n.block.unwrap(), dest)) {
                return Err("unsupported phi on suspend edge".into());
            }
            self.seq([
                LocalGet(frame),
                I32Const(self.control.resume(ir.blocks[dest].index) as i32),
                I32Store(mem(off)),
            ]);
        }
        match ir.nodes[ir.nodes[v].args[1]].op {
            Op::Bits(1) => self.seq([LocalGet(frame), I32Const(0), I32Store(mem(0))]),
            Op::Bits(0) => {}
            _ => return Err("dynamic final suspend".into()),
        }
        // The initial suspend can immediately invoke resume. Follow the
        // default edge, which also owns the ramp's return of the handle.
        self.edge(n.block.unwrap(), *exit, depth)
    }
    fn begin(&mut self, storage: Id) -> EmitResult<()> {
        let frame = self.frame;
        let callback_base = self.callback_base.ok_or("coro.begin outside coroutine")?;
        self.get(storage)?;
        self.ins(LocalSet(frame));
        for i in 0..2 {
            self.seq([
                LocalGet(frame),
                GlobalGet(TABLE),
                I32Const((callback_base + i) as i32),
                I32Add,
                I32Store(mem(4 * i)),
            ])
        }
        for i in 0..self.saves.len() {
            let v = self.saves[i];
            let n = self.node(v);
            if n.block.is_none() || n.block == Some(self.entry) {
                self.save(v)
            }
        }
        Ok(())
    }
    fn instruction(&mut self, v: Id, n: &Node, b: Id, depth: u32) -> EmitResult<()> {
        let p = self.plan;
        let ir = p.ir;
        let a = &n.args;
        let lanes = &p.lanes[n.ty];
        match &n.op {
            Op::Phi(_) | Op::Alloca(_) => return Ok(()),
            Op::Load if p.slots[a[0]].promoted => self.ins(LocalGet(p.slots[a[0]].local)),
            Op::Store if p.slots[a[0]].promoted => {
                self.get(a[1])?;
                self.ins(LocalSet(p.slots[a[0]].local));
            }
            Op::Copy if p.slots[a[0]].promoted => {
                let Op::Alloca(t) = ir.nodes[a[0]].op else {
                    unreachable!()
                };
                self.get(a[1])?;
                self.seq([p.lanes[t][0].load(0), LocalSet(p.slots[a[0]].local)]);
                return Ok(());
            }
            Op::Load => {
                for l in lanes {
                    self.get(a[0])?;
                    self.ins(l.load(0))
                }
            }
            Op::Store => {
                let fields = &p.lanes[ir.nodes[a[1]].ty];
                for (i, &l) in fields.iter().enumerate() {
                    self.get(a[0])?;
                    self.lane(a[1], i, l)?;
                    self.ins(l.store(0))
                }
            }
            Op::Copy => {
                for &x in a {
                    self.get(x)?
                }
                if self.bits(a[2]) == 64 {
                    self.ins(I32WrapI64)
                }
                self.ins(MemoryCopy {
                    src_mem: 0,
                    dst_mem: 0,
                });
                self.get(a[0])?
            }
            Op::Cas => {
                if lanes.len() != 2 || lanes[0].kind != I32 {
                    return Err("unsupported compare-exchange width".into());
                }
                self.get(a[0])?;
                self.seq([lanes[0].load(0), LocalTee(self.tmp), LocalGet(self.tmp)]);
                self.get(a[1])?;
                self.seq([I32Eq, LocalTee(self.tmp + 1), If(Empty)]);
                self.get(a[0])?;
                self.get(a[2])?;
                self.seq([lanes[0].store(0), End, LocalGet(self.tmp + 1)])
            }
            Op::Gep(off, strides) => {
                self.get(a[0])?;
                if *off != 0 {
                    self.seq([I32Const(*off as i32), I32Add])
                }
                for (&x, &stride) in a[1..].iter().zip(strides) {
                    self.get(x)?;
                    if self.bits(x) == 64 {
                        self.ins(I32WrapI64)
                    } else {
                        self.sign(self.bits(x))
                    }
                    if stride != 1 {
                        self.seq([I32Const(stride as i32), I32Mul])
                    }
                    self.ins(I32Add)
                }
            }
            Op::Extract(i) => {
                self.get_range(a[0], ir.field(ir.nodes[a[0]].ty, *i)?, ir.types[n.ty].size)?
            }
            Op::Insert(i) => {
                let off = ir.field(n.ty, *i)?;
                let end = off + ir.types[ir.nodes[a[1]].ty].size;
                self.get_range(a[0], 0, off)?;
                self.get(a[1])?;
                self.get_range(a[0], end, u32::MAX)?
            }
            Op::Select => {
                for (i, &l) in lanes.iter().enumerate() {
                    self.lane(a[1], i, l)?;
                    self.lane(a[2], i, l)?;
                    self.get(a[0])?;
                    self.ins(Select)
                }
            }
            Op::Br(d) => return self.edge(b, *d, depth),
            Op::Cond(y, z) => {
                self.get(a[0])?;
                if self.control.next(ir.blocks[b].index, ir.blocks[*y].index) {
                    self.ins(I32Eqz);
                    self.conditional(b, *z, depth)?;
                    return self.edge(b, *y, depth);
                }
                self.conditional(b, *y, depth)?;
                return self.edge(b, *z, depth);
            }
            Op::Switch(d, arms) => {
                for &(x, d) in arms {
                    self.get(a[0])?;
                    match self.bits(a[0]) {
                        64 => self.seq([I64Const(x as i64), I64Eq]),
                        1..=32 => self.seq([I32Const(x as i32), I32Eq]),
                        _ => return Err("unsupported switch width".into()),
                    }
                    self.conditional(b, d, depth)?
                }
                return self.edge(b, *d, depth);
            }
            Op::Unreachable => self.ins(Unreachable),
            Op::Return => {
                for &x in a {
                    self.get(x)?
                }
                self.restore();
                self.ins(Return)
            }
            Op::Indirect(_) => {
                for &x in &a[1..] {
                    self.get(x)?
                }
                self.get(a[0])?;
                self.ins(CallIndirect {
                    type_index: p.slots[v].index,
                    table_index: 0,
                })
            }
            Op::Call(f) => match ir.intrinsic(v) {
                None => {
                    for (i, &x) in a.iter().enumerate() {
                        self.get(x)?;
                        if n.attrs.contains(&(
                            AttributeLoc::Param(i as u32),
                            Attribute(Attribute::get_named_enum_kind_id("signext"), 0),
                        )) {
                            self.sign(self.bits(x))
                        }
                    }
                    self.ins(Call(p.slots[*f].index))
                }
                Some("llvm.coro.id") => self.ins(I32Const(0)),
                Some("llvm.coro.alloc") => self.ins(I32Const(1)),
                Some("llvm.coro.size") => self.ins(I64Const(self.size.into())),
                Some("llvm.coro.begin") => return self.begin(a[1]),
                Some("llvm.coro.free") => self.get(a[1])?,
                Some("llvm.coro.end" | "llvm.lifetime.start" | "llvm.lifetime.end") => {}
                Some(name @ ("llvm.coro.resume" | "llvm.coro.destroy")) => {
                    self.get(a[0])?;
                    self.get(a[0])?;
                    self.seq([
                        I32Load(mem(if name.ends_with("resume") { 0 } else { 4 })),
                        CallIndirect {
                            type_index: p.callback,
                            table_index: 0,
                        },
                    ])
                }
                Some("llvm.stacksave") => self.ins(GlobalGet(SP)),
                Some("llvm.trap") => self.ins(Unreachable),
                Some(name) => self.intrinsic(v, name, a)?,
            },
            Op::Unary(_) | Op::Binary(_) | Op::ICmp(_) | Op::FCmp(_) => self.arithmetic(v, n)?,
            _ => return Err(format!("unsupported instruction {:?}", n.op)),
        }
        self.set(v);
        Ok(())
    }
}
