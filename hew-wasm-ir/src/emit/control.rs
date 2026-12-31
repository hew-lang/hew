//! Stackify a CFG without duplicating blocks. Each single-entry cycle becomes
//! a wasm loop. Only back edges into multi-entry cycles and coroutine callbacks
//! need a program counter. Forward branches exit enclosing wasm blocks.
use super::*;

#[derive(Default)]
struct Label {
    position: usize,
    forward: u32,
    backward: u32,
    case: Option<u32>,
    resume: u32,
}

pub(super) struct Control {
    labels: Vec<Label>,
    pub steps: Vec<Step>,
    pub segment: Vec<usize>,
}
pub(super) enum Step {
    Open {
        repeat: bool,
        reset: bool,
        blocks: usize,
        table: Vec<u32>,
    },
    End,
    Body(Id, u32),
}

#[derive(Default)]
struct Region {
    members: Vec<usize>,
    targets: Vec<usize>,
}

fn find(parent: &mut [usize], mut v: usize) -> usize {
    while parent[v] != v {
        parent[v] = parent[parent[v]];
        v = parent[v];
    }
    v
}

struct Forest {
    post: Vec<usize>,
    owner: Vec<usize>,
    cyclic: Vec<bool>,
    single_entry: Vec<bool>,
}

// Tarjan loop nesting. Activate an edge at the lowest common DFS ancestor
// of its endpoints. By then the header reaches both of them. A backward
// walk from the header therefore visits exactly its strongly connected
// component, with inner loops already contracted. Each predecessor list
// is drained once. Neither pass uses the native stack.
fn forest(succ: &[Vec<usize>], resume: &[bool]) -> Forest {
    let n = succ.len();
    let mut start = vec![n; n];
    let mut end = vec![0; n];
    let mut post = Vec::with_capacity(n);
    let mut activate = vec![vec![]; n];
    let mut parent: Vec<_> = (0..n).collect();
    let mut clock = 0;
    for root in 0..n {
        if start[root] != n {
            continue;
        }
        let mut stack = vec![(root, 0)];
        start[root] = clock;
        clock += 1;
        while let Some(&mut (v, ref mut index)) = stack.last_mut() {
            if let Some(&to) = succ[v].get(*index) {
                *index += 1;
                if start[to] == n {
                    activate[v].push((v, to));
                    start[to] = clock;
                    clock += 1;
                    stack.push((to, 0));
                } else {
                    let ancestor = find(&mut parent, to);
                    if end[ancestor] == 0 {
                        activate[ancestor].push((v, to));
                    }
                }
            } else {
                end[v] = clock;
                post.push(v);
                stack.pop();
                if let Some(&(p, _)) = stack.last() {
                    parent[v] = p
                }
            }
        }
    }
    // A predecessor outside a header's DFS subtree enters from outside
    // its component. A resume can enter independently of the ramp.
    let mut low = vec![n; n];
    let mut high = vec![0; n];
    for (v, successors) in succ.iter().enumerate() {
        for &to in successors {
            low[to] = low[to].min(start[v]);
            high[to] = high[to].max(start[v] + 1);
        }
    }
    let mut owner = vec![n; n];
    let mut cyclic = vec![false; n];
    let mut single_entry = vec![true; n];
    let mut pred = vec![vec![]; n];
    for &h in &post {
        parent[h] = h;
        for (v, to) in activate[h].drain(..) {
            let d = find(&mut parent, to);
            pred[d].push(v);
        }
        let mut pending = std::mem::take(&mut pred[h]);
        cyclic[h] = !pending.is_empty();
        if resume[h] {
            high[h] = n + 1;
        }
        while let Some(v) = pending.pop() {
            let group = find(&mut parent, v);
            if group == h {
                continue;
            }
            single_entry[h] &= low[group] >= start[h] && high[group] <= end[h];
            low[h] = low[h].min(low[group]);
            high[h] = high[h].max(high[group]);
            owner[group] = h;
            parent[group] = h;
            pending.append(&mut pred[group]);
        }
    }
    Forest {
        post,
        owner,
        cyclic,
        single_entry,
    }
}

impl Control {
    pub fn new(ir: &Ir, blocks: &[Id]) -> EmitResult<Self> {
        let n = blocks.len();
        let mut succ = vec![vec![]; n];
        let mut resume = vec![false; n];
        for (i, &b) in blocks.iter().enumerate() {
            let inst = &ir.blocks[b].inst;
            let last = inst.back().ok_or("empty basic block")?;
            let mut target = |d: Id| {
                let j = ir.blocks[d].index;
                if blocks.get(j) != Some(&d) {
                    return Err("branch outside function".to_string());
                }
                succ[i].push(j);
                Ok(j)
            };
            match &ir.nodes[*last].op {
                Op::Br(d) => {
                    target(*d)?;
                }
                Op::Cond(y, z) => {
                    target(*y)?;
                    target(*z)?;
                }
                Op::Switch(d, arms) => {
                    target(*d)?;
                    let suspend = inst
                        .iter()
                        .rev()
                        .nth(1)
                        .is_some_and(|&v| ir.intrinsic(v) == Some("llvm.coro.suspend"));
                    for &(_, dest) in arms {
                        let j = target(dest)?;
                        resume[j] |= suspend;
                    }
                }
                _ => {}
            }
        }
        Ok(Self::layout(&succ, &resume, blocks))
    }

    fn layout(succ: &[Vec<usize>], resume: &[bool], blocks: &[Id]) -> Self {
        let n = blocks.len();
        let Forest {
            post,
            owner,
            cyclic,
            single_entry,
        } = forest(succ, resume);
        // Reverse postorder orders siblings topologically. Keep each cycle
        // contiguous even when its exits interleave in the original order.
        let mut children = vec![vec![]; n + 1];
        for &v in &post {
            children[owner[v]].push(v)
        }
        let mut todo = std::mem::take(&mut children[n]);
        let mut regions: Vec<_> = (0..=n).map(|_| Region::default()).collect();
        let mut group = vec![n; n];
        let mut labels: Vec<_> = (0..n).map(|_| Label::default()).collect();
        let mut pos = 0;
        while let Some(v) = todo.pop() {
            todo.append(&mut children[v]);
            let outer = if owner[v] == n { n } else { group[owner[v]] };
            labels[v].position = pos;
            pos += 1;
            regions[outer].members.push(v);
            group[v] = outer;
            if v == 0 || resume[v] || cyclic[v] && !single_entry[v] {
                regions[outer].targets.push(v);
            }
            if cyclic[v] && single_entry[v] {
                regions[v].members.push(v);
                group[v] = v;
            }
        }

        // Record absolute label levels. A branch subtracts the level from
        // its current depth, including any temporary if around phi copies.
        enum Task {
            Open(usize),
            Member(usize, usize),
            End,
        }
        let mut tasks = vec![Task::Open(n)];
        let mut steps = Vec::new();
        let mut depth = 0;
        while let Some(task) = tasks.pop() {
            match task {
                Task::Open(g) => {
                    let region = &regions[g];
                    let dispatch = if g == n {
                        region.targets.len() > 1 || region.members[0] != 0
                    } else {
                        !region.targets.is_empty()
                    };
                    let repeat = g != n
                        || region
                            .targets
                            .iter()
                            .any(|&v| cyclic[v] && !single_entry[v]);
                    if repeat {
                        depth += 1;
                        tasks.push(Task::End);
                    }
                    let mut table = vec![];
                    if dispatch {
                        table.push(if g == n { 0 } else { g });
                        for &v in &region.targets {
                            if v != table[0] {
                                if g == n {
                                    labels[v].resume = table.len() as u32;
                                }
                                table.push(v);
                            }
                            if cyclic[v] && !single_entry[v] {
                                labels[v].backward = depth;
                                labels[v].case = Some(if v == table[0] {
                                    0
                                } else {
                                    table.len() as u32 - 1
                                });
                            }
                        }
                    }
                    if g != n {
                        labels[g].backward = depth;
                        if dispatch {
                            labels[g].case = Some(0)
                        }
                    }
                    for (i, &v) in region.members.iter().enumerate().rev() {
                        if i != 0 || dispatch {
                            depth += 1;
                            // External edges land before the loop and its pc
                            // reset. The dispatcher's own header is inside it.
                            if v != g {
                                labels[v].forward = depth;
                            }
                        }
                        tasks.push(Task::Member(g, v));
                        if i != 0 || dispatch {
                            tasks.push(Task::End)
                        }
                    }
                    let table = table
                        .into_iter()
                        .map(|v| if v == g { 0 } else { depth - labels[v].forward })
                        .collect();
                    steps.push(Step::Open {
                        repeat,
                        reset: g != n && dispatch,
                        blocks: region.members.len() - usize::from(!dispatch),
                        table,
                    });
                }
                Task::End => {
                    steps.push(Step::End);
                    depth -= 1;
                }
                Task::Member(g, v) => {
                    if group[v] == v && g != v {
                        tasks.push(Task::Open(v))
                    } else {
                        steps.push(Step::Body(blocks[v], depth))
                    }
                }
            }
        }
        let segment = Self::segments(succ, resume);
        Self {
            labels,
            steps,
            segment,
        }
    }
    fn segments(succ: &[Vec<usize>], resume: &[bool]) -> Vec<usize> {
        let n = succ.len();
        // Along a unique-predecessor edge, reaching the successor implies
        // executing the predecessor in this invocation. A callback is always
        // a new entry, including when its switch is the sole CFG predecessor.
        let mut segment: Vec<_> = (0..n).collect();
        if resume.contains(&true) {
            let mut incoming = vec![None; n];
            for (v, successors) in succ.iter().enumerate() {
                for &to in successors {
                    incoming[to] = Some(if incoming[to].is_some() { n } else { v });
                }
            }
            for (v, from) in incoming.into_iter().enumerate().skip(1) {
                if let Some(from) = from.filter(|&p| p != n && !resume[v]) {
                    let root = find(&mut segment, from);
                    segment[v] = root;
                }
            }
            for v in 0..n {
                segment[v] = find(&mut segment, v);
            }
        }
        segment
    }
    pub fn resume(&self, d: usize) -> u32 {
        self.labels[d].resume
    }
    pub fn next(&self, b: usize, d: usize) -> bool {
        self.labels[b].position + 1 == self.labels[d].position
    }
    pub fn branch(&self, b: usize, d: usize, depth: u32) -> EmitResult<(u32, Option<u32>)> {
        let label = &self.labels[d];
        let (level, case) = if label.position > self.labels[b].position {
            (label.forward, None)
        } else {
            (label.backward, label.case)
        };
        if level == 0 || level > depth {
            return Err(format!("invalid wasm branch from block {b} to {d}"));
        }
        Ok((depth - level, case))
    }
}
