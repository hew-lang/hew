//! Random orderings of larger trees, which have far too many to visit each.

use std::ops::Range;
use std::sync::atomic::AtomicU64;
use std::sync::Mutex;

use super::*;

/// A sequence that is the same in every run.
struct Dice(u64);

impl Dice {
    fn new(seed: u64) -> Self {
        Self((seed + 1).wrapping_mul(0x9E37_79B9_7F4A_7C15))
    }

    /// A number below `count`.
    fn roll(&mut self, count: usize) -> usize {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        usize::try_from(self.0 >> 33).expect("31 bits") % count
    }

    fn below(&mut self, count: u32) -> u32 {
        u32::try_from(self.roll(count as usize)).expect("a small number")
    }

    fn once_in(&mut self, count: usize) -> bool {
        self.roll(count) == 0
    }

    /// The next of `steps`. Taken evenly, what happens to the program would
    /// come before the restarts it is to disturb: it waits for `pace` more, and
    /// what ends the program for longer still.
    fn step(&mut self, steps: &[(String, bool, World)], pace: usize) -> usize {
        let inside = steps.iter().any(|(_, inside, _)| *inside);
        loop {
            let at = self.roll(steps.len());
            let (name, own, _) = &steps[at];
            let ends = name.starts_with("the program") && steps.len() > 1;
            if (*own || !inside || self.once_in(pace)) && (!ends || self.once_in(8)) {
                return at;
            }
        }
    }

    fn request(&mut self) -> Request {
        [Request::Stop, Request::Terminate][self.roll(2)]
    }

    fn shape(&mut self, depth: usize) -> Shape {
        let count = 1 + self.roll(if depth == 0 { 6 } else { 4 });
        let mut children: Vec<_> = (0..count).map(|_| self.child(depth)).collect();
        children.sort_by_key(|child| child.later);
        tree(STRATEGIES[self.roll(3)], self.roll(5) as u64, children)
    }

    fn child(&mut self, depth: usize) -> Child {
        let kind = KINDS[self.roll(3)];
        if depth < 2 && self.once_in(4) {
            let child = nested(kind, self.shape(depth + 1));
            return if self.once_in(3) {
                delayed(child)
            } else {
                child
            };
        }
        let child = actor(kind);
        match self.roll(6) {
            0 | 1 => delayed(child),
            2 => member(child),
            3 => member(delayed(child)),
            4 => later(child),
            _ => child,
        }
    }

    /// A tree small enough to visit every ordering of two crashes in it.
    fn small_shape(&mut self, depth: usize) -> Shape {
        let children = (0..=self.roll(3))
            .map(|_| {
                let kind = KINDS[self.roll(KINDS.len())];
                if depth < 2 && self.once_in(3) {
                    nested(kind, self.small_shape(depth + 1))
                } else if self.once_in(5) {
                    member(actor(kind))
                } else {
                    actor(kind)
                }
            })
            .collect();
        tree(STRATEGIES[self.roll(3)], self.roll(4) as u64, children)
    }

    /// Supervisors inside one another with few restarts to give: what one
    /// decides is often overtaken by another above it.
    fn deep_shape(&mut self, levels: usize) -> Shape {
        let mut children: Vec<_> = (0..=self.roll(3))
            .map(|_| {
                let child = actor(self.returning_kind());
                if self.once_in(2) {
                    delayed(child)
                } else {
                    child
                }
            })
            .collect();
        if levels > 0 {
            let kind = if self.once_in(3) {
                Temporary
            } else {
                self.returning_kind()
            };
            let child = nested(kind, self.deep_shape(levels - 1));
            let child = if self.once_in(5) {
                delayed(child)
            } else {
                child
            };
            children.insert(self.roll(children.len() + 1), child);
        }
        tree(STRATEGIES[self.roll(3)], self.roll(3) as u64, children)
    }

    fn returning_kind(&mut self) -> Kind {
        if self.once_in(6) {
            Transient
        } else {
            Permanent
        }
    }

    fn case(&mut self) -> Case {
        let (shape, budget, answers) = if self.once_in(3) {
            self.deep_case()
        } else {
            self.mixed_case()
        };
        Case {
            name: format!("{shape:?} with {budget:?}"),
            shape,
            budget,
            answers,
        }
    }

    /// Crashes and a stop or two in a deep tree. Anything else that could
    /// happen would take the steps that these orders need.
    fn deep_case(&mut self) -> (Shape, Budget, Vec<Answer>) {
        let levels = 1 + self.roll(3);
        let shape = self.deep_shape(levels);
        let budget = Budget {
            crashes: 3 + self.below(5),
            node_requests: vec![Request::Stop; 1 + self.roll(2)],
            windows: self.below(2),
            ..Budget::default()
        };
        (shape, budget, vec![Answer::Restart])
    }

    /// Anything that can happen, in a tree of any kind.
    fn mixed_case(&mut self) -> (Shape, Budget, Vec<Answer>) {
        let shape = self.shape(0);
        let answers = if self.once_in(3) {
            vec![Answer::Restart, Answer::GiveUp, Answer::Escalate]
        } else {
            vec![Answer::Restart]
        };
        let budget = Budget {
            crashes: 1 + self.below(6),
            failures: self.below(3),
            joins: self.below(4),
            role_requests: (0..self.roll(4)).map(|_| self.request()).collect(),
            node_requests: (0..self.roll(3)).map(|_| self.request()).collect(),
            program_end: self.once_in(8),
            cut: self.once_in(12),
            windows: self.below(2),
        };
        (shape, budget, answers)
    }
}

/// Take random steps until nothing can happen any more. The steps up to one
/// that fails a check, and why it does.
fn walk(seed: u64) -> Result<(), (String, Vec<String>)> {
    let mut dice = Dice::new(seed);
    let case = dice.case();
    let pace = 1 + dice.roll(6);
    let mut world = World::new(&case);
    let mut taken = vec![case.name.clone()];
    loop {
        let steps = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let steps = world.steps(&case);
            if !steps.iter().any(|(_, inside, _)| *inside) {
                LAST.set("nothing more".into());
                world.check_rest(&case);
            }
            steps
        }));
        let mut steps = steps.map_err(|why| {
            let why = why
                .downcast_ref::<String>()
                .cloned()
                .or_else(|| why.downcast_ref::<&str>().map(ToString::to_string))
                .unwrap_or_default();
            taken.push(LAST.with_borrow(Clone::clone));
            (why, std::mem::take(&mut taken))
        })?;
        if steps.is_empty() {
            return Ok(());
        }
        let (name, _, next) = steps.swap_remove(dice.step(&steps, pace));
        taken.push(name);
        world = next;
    }
}

/// The walks to take. `HEW_SUPERVISION_WALKS` names others, as `first..last`:
/// the nightly run takes new ones, and a failure names the one to repeat.
fn walks() -> Range<u64> {
    let Ok(named) = std::env::var("HEW_SUPERVISION_WALKS") else {
        return 0..5_000;
    };
    let ends = named.split_once("..");
    let ends = ends.and_then(|(first, last)| Some(first.parse().ok()?..last.parse().ok()?));
    ends.expect("HEW_SUPERVISION_WALKS is first..last")
}

#[test]
fn random_orderings_of_larger_trees() {
    let walks = walks();
    let next = AtomicU64::new(walks.start);
    let threads = std::thread::available_parallelism().map_or(1, |cores| cores.get().min(4));
    // The shortest ordering for each check that fails.
    let failed = Mutex::new(BTreeMap::new());
    std::thread::scope(|scope| {
        for _ in 0..threads {
            scope.spawn(|| loop {
                let seed = next.fetch_add(1, Ordering::Relaxed);
                if seed >= walks.end {
                    return;
                }
                if let Err((why, steps)) = walk(seed) {
                    let mut failed = failed.lock().unwrap();
                    let known = failed.entry(why).or_insert_with(|| (seed, steps.clone()));
                    if steps.len() < known.1.len() {
                        *known = (seed, steps);
                    }
                }
            });
        }
    });
    let failed = failed.into_inner().unwrap();
    let report: Vec<_> = failed
        .iter()
        .map(|(why, (seed, steps))| format!("{why}, walk {seed}:\n  {}", steps.join("\n  ")))
        .collect();
    assert!(report.is_empty(), "{}", report.join("\n\n"));
}

/// How many states to visit of one tree; larger ones are visited in part.
const STATES: usize = 400;

/// A child crashes, the tree is asked to stop, and another child crashes at
/// some moment while the stop waits. What the second crash counts as depends on
/// what the two crash hooks answer, and on no ordering.
#[test]
fn no_ordering_decides_a_crash_after_a_stop() {
    let mut held = 0;
    for seed in walks().take(200) {
        let mut dice = Dice::new(seed);
        let shape = dice.small_shape(0);
        let case = Case {
            name: format!("walk {seed}: {shape:?}"),
            shape,
            budget: Budget {
                crashes: 2,
                ..Budget::default()
            },
            answers: vec![Answer::Restart, Answer::GiveUp, Answer::Escalate],
        };
        let world = settled(&case, World::new(&case));
        let actors: Vec<_> = world.actors.keys().copied().collect();
        let (met, late) = (
            actors[dice.roll(actors.len())],
            actors[dice.roll(actors.len())],
        );
        if met == late {
            continue;
        }
        let crash = format!("actor {late} crashes");
        let mut world = take(&case, &world, &|name| {
            name == format!("actor {met} crashes")
        });
        let stop = Event::RequestNode {
            node: ROOT,
            request: Request::Stop,
        };
        world.event(&case, stop);
        world.disturbed = true;
        held += 1;
        let mut outcomes = BTreeMap::new();
        let mut seen = HashSet::new();
        let mut open = vec![world];
        while let Some(world) = open.pop().filter(|_| seen.len() < STATES) {
            let waits = world.raised.len() == 1
                && world.forest.nodes.get(&ROOT).is_some_and(|root| root.held)
                && world
                    .actors
                    .get(&late)
                    .is_some_and(|actor| actor.asked.is_none() && !world.is_ending(actor.node));
            let steps = world.steps(&case).into_iter();
            let steps: Vec<_> = steps
                .filter(|(name, own, _)| *own || waits && *name == crash)
                .collect();
            if !steps.iter().any(|(_, own, _)| *own) && world.raised.len() == 2 {
                let raised: Vec<_> = world.raised.values().collect();
                let answers = format!("{:?}, {:?}", raised[0].answer, raised[1].answer);
                let outcome = raised[1].outcome.expect("it settles");
                let before = *outcomes.entry(answers).or_insert(outcome);
                assert_eq!(before, outcome, "{}", case.name);
            }
            let next = steps.into_iter().map(|(_, _, next)| next);
            open.extend(next.filter(|next| seen.insert(key(next))));
        }
    }
    assert!(held > 0);
}
