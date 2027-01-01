//! What an event costs in a tree with many children. A set can hold many
//! thousands, so the work for one event must not grow with it.

use std::collections::VecDeque;

use super::*;

const ROOT: NodeId = NodeId(0);
const LEADER: RoleIx = RoleIx(0);
const ALWAYS: Returns = Returns {
    stopped: true,
    terminated: true,
    crashed: true,
};

/// A program whose actors do at once what they are told.
struct Program {
    forest: Forest,
    events: usize,
    next: u64,
    armed: Vec<(NodeId, ArmingId)>,
    building: VecDeque<Event>,
    ending: VecDeque<Event>,
}

impl Program {
    /// A supervisor with one child of its own, and a set of `members`.
    fn new(strategy: Strategy, returns: Returns, delays: bool, members: usize) -> Self {
        Self::with_budget(u64::MAX, strategy, returns, delays, members)
    }

    fn with_budget(
        intensity: u64,
        strategy: Strategy,
        returns: Returns,
        delays: bool,
        members: usize,
    ) -> Self {
        let mut program = Self {
            forest: Forest::default(),
            events: 0,
            next: 0,
            armed: Vec::new(),
            building: VecDeque::new(),
            ending: VecDeque::new(),
        };
        program.event(Event::Created {
            node: ROOT,
            parent: None,
            strategy,
            intensity,
            window: 60,
        });
        for at in 0..=members {
            let set = at > 0;
            let role = RoleIx(at as u64);
            program.event(Event::Declared {
                node: ROOT,
                role,
                declared: Declared {
                    returns: if set { returns } else { ALWAYS },
                    declaration: u32::from(set),
                    set,
                    start: u32::from(set),
                    backoff: (set && delays).then(|| Backoff::new(1, 1)),
                    background: false,
                },
            });
            let occupant = Occupant::Actor(program.id());
            program.event(Event::Installed {
                node: ROOT,
                role,
                occupant,
            });
        }
        program.event(Event::Started {
            node: ROOT,
            background_sets: false,
        });
        program
    }

    fn id(&mut self) -> u64 {
        self.next += 1;
        self.next
    }

    fn event(&mut self, event: Event) {
        self.events += 1;
        for command in self.forest.apply(event, 0) {
            match command {
                Command::EndActor {
                    node, role, actor, ..
                } => self.ending.push_back(Event::Ended {
                    node,
                    role,
                    occupant: Occupant::Actor(actor),
                    fault: None,
                    answer: Answer::Restart,
                }),
                Command::EndNode { node, .. } => {
                    let looks = LOOKS.get();
                    let roles: Vec<_> = self.forest.nodes[&node]
                        .roles
                        .walk()
                        .filter_map(|(role, slot)| Some((role, slot.occupant?)))
                        .collect();
                    LOOKS.set(looks);
                    for (role, occupant) in roles {
                        self.ending.push_back(Event::Ended {
                            node,
                            role,
                            occupant,
                            fault: None,
                            answer: Answer::Restart,
                        });
                    }
                }
                Command::Build {
                    recovery,
                    node,
                    role,
                } => {
                    let built = Built::Up(Occupant::Actor(self.id()));
                    self.building.push_back(Event::Built {
                        recovery,
                        node,
                        role,
                        built,
                    });
                }
                Command::Arm { node, arming, .. } => self.armed.push((node, arming)),
                _ => {}
            }
        }
    }

    fn settle(&mut self) {
        while let Some(event) = self
            .ending
            .pop_front()
            .or_else(|| self.building.pop_front())
        {
            self.event(event);
        }
    }

    fn occupant(&self, role: RoleIx) -> Occupant {
        self.forest.nodes[&ROOT]
            .roles
            .get(role)
            .unwrap()
            .occupant
            .unwrap()
    }

    /// `role` crashes; its end is still to come.
    fn crash(&mut self, role: RoleIx) {
        let occupant = self.occupant(role);
        let fault = FaultId::new(self.id());
        self.event(Event::Crashed {
            node: ROOT,
            role,
            occupant,
            fault,
        });
        self.ending.push_back(Event::Ended {
            node: ROOT,
            role,
            occupant,
            fault,
            answer: Answer::Restart,
        });
    }
}

type Scenario = (&'static str, fn(usize) -> Program, fn(&mut Program, usize));

fn member(at: usize) -> RoleIx {
    RoleIx(at as u64 + 1)
}

fn sets(members: usize) -> Program {
    Program::new(Strategy::OneForOne, ALWAYS, false, members)
}

const SCENARIOS: &[Scenario] = &[
    ("members start and stop", sets, |program, members| {
        for at in 0..members {
            assert!(!program.forest.has_members(ROOT, 1, members + 1));
            assert_eq!(program.forest.member_count(ROOT, 1), members);
            let role = member(members + at);
            let declared = Declared {
                returns: Returns::NEVER,
                declaration: 1,
                set: true,
                start: 1,
                backoff: None,
                background: false,
            };
            let actor = program.id();
            let joined = program.forest.admit(ROOT, role, declared, actor, 0);
            assert_eq!(joined, Admission::Joined);
            program.event(Event::RequestRole {
                node: ROOT,
                path: vec![role],
                request: Request::Stop,
            });
            program.settle();
            program.forest.retire(ROOT, role);
        }
    }),
    ("each member crashes in turn", sets, |program, members| {
        for at in 0..members {
            program.crash(member(at));
            program.settle();
        }
    }),
    ("every member crashes at once", sets, |program, members| {
        for at in 0..members {
            program.crash(member(at));
        }
        program.settle();
    }),
    (
        "every member crashes at once and waits out a delay",
        |members| Program::new(Strategy::OneForOne, ALWAYS, true, members),
        |program, members| {
            for at in 0..members {
                program.crash(member(at));
            }
            program.settle();
            for (node, arming) in std::mem::take(&mut program.armed) {
                program.event(Event::DelayElapsed { node, arming });
            }
            program.settle();
        },
    ),
    (
        "every member crashes and none has a restart left",
        |members| Program::with_budget(1, Strategy::OneForAll, ALWAYS, true, members),
        |program, members| {
            program.crash(LEADER);
            program.settle();
            for at in 0..members {
                program.crash(member(at));
            }
            program.settle();
        },
    ),
    (
        "a group restarts",
        |members| Program::new(Strategy::OneForAll, ALWAYS, false, members),
        |program, _| {
            program.crash(LEADER);
            program.settle();
        },
    ),
    (
        "a group restarts while its members crash",
        |members| Program::new(Strategy::OneForAll, ALWAYS, false, members),
        |program, members| {
            program.crash(LEADER);
            for at in 0..members {
                program.crash(member(at));
            }
            program.settle();
        },
    ),
    (
        "the rest of a group restarts without its members",
        |members| Program::new(Strategy::RestForOne, Returns::NEVER, false, members),
        |program, _| {
            program.crash(LEADER);
            program.settle();
        },
    ),
    ("every role is asked to stop", sets, |program, members| {
        for at in 0..members {
            program.event(Event::RequestRole {
                node: ROOT,
                path: vec![member(at)],
                request: Request::Stop,
            });
        }
        program.settle();
    }),
    (
        "every member crashes and is stopped during a slow construction",
        sets,
        |program, members| {
            program.crash(LEADER);
            let ended = program.ending.pop_front().unwrap();
            program.event(ended);
            let built = program.building.pop_front().unwrap();
            for at in 0..members {
                program.crash(member(at));
                let ended = program.ending.pop_front().unwrap();
                program.event(ended);
                program.event(Event::RequestRole {
                    node: ROOT,
                    path: vec![member(at)],
                    request: Request::Stop,
                });
            }
            program.event(built);
            program.settle();
        },
    ),
    ("the supervisor stops", sets, |program, _| {
        program.event(Event::RequestNode {
            node: ROOT,
            request: Request::Stop,
        });
        program.settle();
        program.event(Event::Released { node: ROOT });
    }),
];

/// The events of `run` with so many members, and the roles, crashes and
/// restarts looked at for them.
fn cost((_, start, run): &Scenario, members: usize) -> (usize, usize) {
    let mut program = start(members);
    program.events = 0;
    LOOKS.set(0);
    run(&mut program, members);
    (program.events, LOOKS.get())
}

#[test]
fn an_event_costs_the_same_however_many_children_there_are() {
    for scenario in SCENARIOS {
        let (few_events, few_looks) = cost(scenario, 100);
        let (events, looks) = cost(scenario, 1_000);
        // At most one more look for each event, on average.
        assert!(
            looks * few_events <= (few_looks + few_events) * events,
            "{}: {few_looks} looks for {few_events} events, then {looks} for {events}",
            scenario.0
        );
    }
}

/// Two restarts can take one role, so the role comes back with the last of them.
#[test]
fn a_role_in_two_restarts_returns_with_the_last() {
    let [first, second, third] = [0, 1, 2].map(RoleIx);
    let mut program = Program::with_budget(9, Strategy::RestForOne, ALWAYS, false, 0);
    for (role, place) in [(second, 1), (third, 2)] {
        let declared = Declared {
            returns: ALWAYS,
            declaration: place,
            set: false,
            start: place,
            backoff: None,
            background: false,
        };
        program.event(Event::Declared {
            node: ROOT,
            role,
            declared,
        });
        let occupant = Occupant::Actor(program.id());
        program.event(Event::Installed {
            node: ROOT,
            role,
            occupant,
        });
    }
    // The third is being built again when it, the second and the first fail.
    let end = |program: &mut Program| {
        let ended = program.ending.pop_front().unwrap();
        program.event(ended);
    };
    program.crash(third);
    end(&mut program);
    let built = program.building.pop_front().unwrap();
    program.crash(second);
    end(&mut program);
    program.crash(first);
    end(&mut program);
    assert_eq!(program.forest.recoveries.of(ROOT, third).count(), 3);
    program.event(built);
    let mut returned = Vec::new();
    while let Some(event) = program
        .ending
        .pop_front()
        .or_else(|| program.building.pop_front())
    {
        program.event(event);
        returned.push(program.forest.ruling(ROOT, third) == Ruling::Live);
    }
    let (last, before) = returned.split_last().unwrap();
    assert!(*last && !before.contains(&true), "{returned:?}");
}
