//! Tests for machine type checking: registration, exhaustiveness, and pattern matching.

use crate::common;
use hew_parser::ast::*;
use hew_parser::module::{Module, ModuleGraph, ModulePath};

use common::{isolated_checker, typecheck_isolated};
use hew_types::error::TypeErrorKind;
use hew_types::{Ty, TypeCheckOutput};

fn check_items(items: Vec<Spanned<Item>>) -> TypeCheckOutput {
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items,
        module_doc: None,
    };
    let mut checker = isolated_checker();
    checker.check_program(&program)
}

/// Build a simple machine declaration for testing.
fn make_machine(
    name: &str,
    states: Vec<MachineState>,
    events: Vec<MachineEvent>,
    transitions: Vec<MachineTransition>,
) -> MachineDecl {
    MachineDecl {
        wire: None,
        body_context: hew_parser::ast::SyntaxContext::ROOT,
        visibility: Visibility::Pub,
        name: Ident::new(name),
        type_params: vec![],
        const_params: vec![],
        where_clause: None,
        has_default: false,
        states,
        events,
        emits: vec![],
        transitions,
        composite_groups: vec![],
    }
}

fn unit_state(name: &str) -> MachineState {
    MachineState {
        is_final: false,
        name: Ident::new(name),
        fields: vec![],
        entry: None,
        exit: None,
        span: 0..0,
    }
}

fn state_with_fields(name: &str, fields: Vec<(&str, &str)>) -> MachineState {
    MachineState {
        is_final: false,
        name: Ident::new(name),
        fields: fields
            .into_iter()
            .map(|(fname, tname)| {
                (
                    Ident::new(fname),
                    (
                        TypeExpr::Named {
                            path: hew_parser::ast::Path::single(
                                hew_parser::ast::Ident::new(tname),
                                0..0,
                            ),
                            type_args: None,
                        },
                        0..0,
                    ),
                )
            })
            .collect(),
        entry: None,
        exit: None,
        span: 0..0,
    }
}

fn unit_event(name: &str) -> MachineEvent {
    MachineEvent {
        name: Ident::new(name),
        fields: vec![],
        span: 0..0,
    }
}

fn transition(event: &str, source: &str, target: &str) -> MachineTransition {
    // A fixed target requires that target variant on every normal path
    // (MACHINE-SPEC, "Rule selection and coverage"), so the body is the
    // dotted target constructor rather than the source value.
    MachineTransition {
        trigger: MachineTrigger::Event(Ident::new(event)),
        source_state: Ident::new(source),
        target_state: Ident::new(target),
        target_is_contextual: false,
        source_path: vec![],
        target_path: vec![],
        event_span: 0..0,
        source_spans: vec![],
        target_spans: vec![],
        event_bindings: vec![],
        guard: None,
        body: (
            Expr::ContextVariant(ContextVariantExpr {
                name: Ident::new(target),
                name_span: 0..0,
                record: None,
            }),
            0..0,
        ),
        body_form: MachineTransitionBodyForm::Block,
        reenter: false,
        history: false,
        span: 0..0,
    }
}

/// A transition into a payload state: the body constructs the target with
/// every named field initialized, as a fixed target requires.
fn payload_transition(
    event: &str,
    source: &str,
    target: &str,
    fields: &[&str],
) -> MachineTransition {
    let mut rule = transition(event, source, target);
    rule.body = (
        Expr::ContextVariant(ContextVariantExpr {
            name: Ident::new(target),
            name_span: 0..0,
            record: Some(Box::new(ContextVariantRecord {
                fields: fields
                    .iter()
                    .map(|field| {
                        (
                            Ident::new(field),
                            (
                                Expr::Literal(Literal::Integer {
                                    value: 0,
                                    radix: IntRadix::Decimal,
                                }),
                                0..0,
                            ),
                        )
                    })
                    .collect(),
                field_labels: Vec::new(),
                base: None,
            })),
        }),
        0..0,
    );
    rule
}

fn wildcard_transition(event: &str) -> MachineTransition {
    MachineTransition {
        trigger: MachineTrigger::Event(Ident::new(event)),
        source_state: Ident::new("_"),
        target_state: Ident::new("_"),
        target_is_contextual: false,
        source_path: vec![],
        target_path: vec![],
        event_span: 0..0,
        source_spans: vec![],
        target_spans: vec![],
        event_bindings: vec![],
        guard: None,
        body: (Expr::Ident(Ident::new("state")), 0..0),
        body_form: MachineTransitionBodyForm::Block,
        reenter: false,
        history: false,
        span: 0..0,
    }
}

// ── Test: well-formed machine type-checks OK ────────────────────────

#[test]
fn well_formed_machine_no_errors() {
    let md = make_machine(
        "Light",
        vec![unit_state("Off"), unit_state("On")],
        vec![unit_event("Toggle")],
        vec![
            transition("Toggle", "Off", "On"),
            transition("Toggle", "On", "Off"),
        ],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        output.errors.is_empty(),
        "expected no errors, got: {:?}",
        output.errors
    );
}

// ── Test: machine with wildcard covers all states ───────────────────

#[test]
fn wildcard_transition_covers_all_states() {
    let md = make_machine(
        "Light",
        vec![unit_state("Off"), unit_state("On")],
        vec![unit_event("Toggle"), unit_event("Dim")],
        vec![
            transition("Toggle", "Off", "On"),
            transition("Toggle", "On", "Off"),
            wildcard_transition("Dim"), // covers (Off, Dim) and (On, Dim)
        ],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        output.errors.is_empty(),
        "expected no errors, got: {:?}",
        output.errors
    );
}

// ── Test: missing transition produces error ─────────────────────────

#[test]
fn missing_transition_error() {
    let md = make_machine(
        "Light",
        vec![unit_state("Off"), unit_state("On")],
        vec![unit_event("Toggle"), unit_event("Dim")],
        vec![
            transition("Toggle", "Off", "On"),
            transition("Toggle", "On", "Off"),
            // Missing: (Off, Dim) and (On, Dim)
        ],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(!output.errors.is_empty(), "expected exhaustiveness errors");
    // Should have errors for both (Off, Dim) and (On, Dim)
    let messages: Vec<_> = output.errors.iter().map(|e| e.message.clone()).collect();
    assert!(
        messages
            .iter()
            .any(|m| m.contains("needs an unconditional fallback for `Off` / `Dim`")),
        "expected Dim coverage error, got: {messages:?}"
    );
}

// ── Test: machine registers type def ────────────────────────────────

#[test]
fn machine_registers_type_def() {
    let md = make_machine(
        "TcpState",
        vec![
            unit_state("Closed"),
            state_with_fields("Established", vec![("seq", "i64")]),
        ],
        vec![unit_event("Connect")],
        vec![
            payload_transition("Connect", "Closed", "Established", &["seq"]),
            wildcard_transition("Connect"), // wildcard fills Established->Connect
        ],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        output.errors.is_empty(),
        "expected no errors, got: {:?}",
        output.errors
    );

    // Machine should be registered as a type
    assert!(
        output.type_def_at_path("TcpState").is_some(),
        "machine type not registered"
    );
    let td = output.type_def_at_path("TcpState").unwrap();
    assert!(td.variants.contains_key("Closed"));
    assert!(td.variants.contains_key("Established"));

    let receiver = Ty::named_head(output.visible_type_head("TcpState").unwrap(), vec![]);
    for name in ["step", "state_name"] {
        assert!(
            output
                .dispatched_method_sig(&receiver, Symbol::intern(name))
                .is_some(),
            "{name} method not registered"
        );
    }
}

// ── Test: companion event enum is generated ─────────────────────────

#[test]
fn companion_event_enum_generated() {
    let md = make_machine(
        "Light",
        vec![unit_state("Off"), unit_state("On")],
        vec![unit_event("Toggle")],
        vec![
            transition("Toggle", "Off", "On"),
            transition("Toggle", "On", "Off"),
        ],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        output.type_def_at_path("Light.Event").is_some(),
        "companion event type not generated"
    );
    let event_td = output.type_def_at_path("Light.Event").unwrap();
    assert!(event_td.variants.contains_key("Toggle"));
}

// ── Test: state with fields registers struct variant ─────────────────

#[test]
fn state_fields_registered() {
    let md = make_machine(
        "Counter",
        vec![
            unit_state("Idle"),
            state_with_fields("Counting", vec![("value", "i64")]),
        ],
        vec![unit_event("Start"), unit_event("Stop")],
        vec![
            payload_transition("Start", "Idle", "Counting", &["value"]),
            transition("Stop", "Counting", "Idle"),
            wildcard_transition("Start"),
            wildcard_transition("Stop"),
        ],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        output.errors.is_empty(),
        "expected no errors, got: {:?}",
        output.errors
    );

    let td = output.type_def_at_path("Counter").unwrap();
    match &td.variants["Counting"] {
        hew_types::VariantDef::Struct(fields) => {
            assert_eq!(fields.len(), 1);
            assert_eq!(fields[0].0, "value");
        }
        other => panic!("expected Struct variant, got: {other:?}"),
    }
}

// ── Test: duplicate explicit transition produces error ───────────────

#[test]
fn duplicate_transition_error() {
    let md = make_machine(
        "Light",
        vec![unit_state("Off"), unit_state("On")],
        vec![unit_event("Toggle")],
        vec![
            transition("Toggle", "Off", "On"),
            transition("Toggle", "Off", "On"), // duplicate
            transition("Toggle", "On", "Off"),
        ],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        output.errors.iter().any(|e| e
            .message
            .contains("unreachable rule after the unconditional fallback for `Off` / `Toggle`")),
        "expected an unreachable-duplicate error, got: {:?}",
        output.errors
    );
}

// ── Test: unknown state name in transition ──────────────────────────

#[test]
fn unknown_state_name_error() {
    let md = make_machine(
        "Light",
        vec![unit_state("Off"), unit_state("On")],
        vec![unit_event("Toggle")],
        vec![
            transition("Toggle", "Off", "On"),
            transition("Toggle", "Onn", "Off"), // misspelled source
        ],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    let messages: Vec<_> = output.errors.iter().map(|e| e.message.clone()).collect();
    assert!(
        messages
            .iter()
            .any(|m| m.contains("references an undeclared state or input event")),
        "expected unknown state error, got: {messages:?}"
    );
}

// ── Test: unknown event name in transition ──────────────────────────

#[test]
fn unknown_event_name_error() {
    let md = make_machine(
        "Light",
        vec![unit_state("Off"), unit_state("On")],
        vec![unit_event("Toggle")],
        vec![
            transition("Toggle", "Off", "On"),
            transition("Toggl", "On", "Off"), // misspelled event
        ],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    let messages: Vec<_> = output.errors.iter().map(|e| e.message.clone()).collect();
    assert!(
        messages
            .iter()
            .any(|m| m.contains("references an undeclared state or input event")),
        "expected unknown event error, got: {messages:?}"
    );
}

// ── Test: duplicate wildcard transition ─────────────────────────────

#[test]
fn duplicate_wildcard_error() {
    let md = make_machine(
        "Light",
        vec![unit_state("Off"), unit_state("On")],
        vec![unit_event("Toggle")],
        vec![
            wildcard_transition("Toggle"),
            wildcard_transition("Toggle"), // duplicate wildcard
        ],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    let messages: Vec<_> = output.errors.iter().map(|e| e.message.clone()).collect();
    assert!(
        messages
            .iter()
            .any(|m| m.contains("unreachable rule after the unconditional fallback")),
        "expected an unreachable-duplicate error, got: {messages:?}"
    );
}

// ── Test: machine with no states ────────────────────────────────────

/// MACHINE-SPEC, "Declaration and use": a declaration requires at least one
/// state and one input event. A single-state machine is well formed.
#[test]
fn no_states_error() {
    let md = make_machine(
        "Broken",
        vec![],
        vec![unit_event("Ping")],
        vec![wildcard_transition("Ping")],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    let messages: Vec<_> = output.errors.iter().map(|e| e.message.clone()).collect();
    assert!(
        messages
            .iter()
            .any(|m| m.contains("must declare a state and an input event")),
        "expected missing-state error, got: {messages:?}"
    );
}

#[test]
fn single_state_machine_is_well_formed() {
    let md = make_machine(
        "Only",
        vec![unit_state("Idle")],
        vec![unit_event("Ping")],
        vec![transition("Ping", "Idle", "Idle")],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        output.errors.is_empty(),
        "single-state machine should type-check, got: {:?}",
        output.errors
    );
}

// ── Test: machine with 0 events ─────────────────────────────────────

#[test]
fn zero_events_error() {
    let md = make_machine(
        "Broken",
        vec![unit_state("A"), unit_state("B")],
        vec![],
        vec![],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    let messages: Vec<_> = output.errors.iter().map(|e| e.message.clone()).collect();
    assert!(
        messages
            .iter()
            .any(|m| m.contains("must declare a state and an input event")),
        "expected missing-event error, got: {messages:?}"
    );
}

// ── Test: valid machine still passes ────────────────────────────────

#[test]
fn valid_machine_all_checks_pass() {
    let md = make_machine(
        "Door",
        vec![unit_state("Open"), unit_state("Closed")],
        vec![unit_event("Push"), unit_event("Pull")],
        vec![
            transition("Push", "Open", "Closed"),
            transition("Push", "Closed", "Closed"),
            transition("Pull", "Closed", "Open"),
            transition("Pull", "Open", "Open"),
        ],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        output.errors.is_empty(),
        "expected no errors, got: {:?}",
        output.errors
    );
}

// ── Property-based: exhaustive 3×3 machine ─────────────────────────

#[test]
fn exhaustive_3x3_machine_ok() {
    let states = vec![unit_state("A"), unit_state("B"), unit_state("C")];
    let events = vec![unit_event("X"), unit_event("Y"), unit_event("Z")];
    let transitions = vec![
        transition("X", "A", "B"),
        transition("Y", "A", "C"),
        transition("Z", "A", "A"),
        transition("X", "B", "A"),
        transition("Y", "B", "B"),
        transition("Z", "B", "C"),
        transition("X", "C", "C"),
        transition("Y", "C", "A"),
        transition("Z", "C", "B"),
    ];
    let md = make_machine("M", states, events, transitions);
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        output.errors.is_empty(),
        "fully exhaustive 3×3 machine should have no errors: {:?}",
        output.errors
    );
}

// ── Property-based: removing any single transition causes error ─────

#[test]
fn property_removal_of_any_transition_causes_error() {
    let state_names = ["A", "B", "C"];
    let event_names = ["X", "Y"];
    let n_transitions = state_names.len() * event_names.len(); // 6

    let mut transitions = Vec::new();
    for s in &state_names {
        for e in &event_names {
            transitions.push((*e, *s));
        }
    }

    // Full machine should pass
    let full_trans: Vec<_> = transitions
        .iter()
        .map(|(e, s)| transition(e, s, "A"))
        .collect();
    let md = make_machine(
        "M",
        state_names.iter().map(|n| unit_state(n)).collect(),
        event_names.iter().map(|n| unit_event(n)).collect(),
        full_trans,
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        output.errors.is_empty(),
        "full machine should pass: {:?}",
        output.errors
    );

    // Removing any single transition should fail
    for i in 0..n_transitions {
        let mut reduced: Vec<_> = transitions
            .iter()
            .map(|(e, s)| transition(e, s, "A"))
            .collect();
        reduced.remove(i);
        let md = make_machine(
            "M",
            state_names.iter().map(|n| unit_state(n)).collect(),
            event_names.iter().map(|n| unit_event(n)).collect(),
            reduced,
        );
        let output = check_items(vec![(Item::Machine(md), 0..0)]);
        assert!(
            !output.errors.is_empty(),
            "removing transition {i} ({},{}) should cause an error",
            transitions[i].0,
            transitions[i].1
        );
    }
}

// ── Property-based: wildcard covers remaining states ────────────────

#[test]
fn wildcard_covers_remaining_3_state() {
    let md = make_machine(
        "M",
        vec![unit_state("A"), unit_state("B"), unit_state("C")],
        vec![unit_event("X"), unit_event("Y")],
        vec![
            transition("X", "A", "B"),
            wildcard_transition("X"), // covers B and C for event X
            wildcard_transition("Y"), // covers all 3 for event Y
        ],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        output.errors.is_empty(),
        "wildcards should cover remaining states: {:?}",
        output.errors
    );
}

// ── Property-based: missing single transition in 3×3 detected ───────

#[test]
fn missing_single_transition_detected_3x3() {
    // 3 states × 3 events = 9 transitions, remove the one for (B, Y)
    let md = make_machine(
        "M",
        vec![unit_state("A"), unit_state("B"), unit_state("C")],
        vec![unit_event("X"), unit_event("Y"), unit_event("Z")],
        vec![
            transition("X", "A", "B"),
            transition("Y", "A", "C"),
            transition("Z", "A", "A"),
            transition("X", "B", "A"),
            /* MISSING: Y,B */ transition("Z", "B", "C"),
            transition("X", "C", "C"),
            transition("Y", "C", "A"),
            transition("Z", "C", "B"),
        ],
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        !output.errors.is_empty(),
        "missing transition must be detected"
    );
    let msg = format!("{:?}", output.errors);
    assert!(
        msg.contains('B') && msg.contains('Y'),
        "error should mention state B and event Y: {msg}"
    );
}

// ── Property-based: transition count = states × events ──────────────

#[test]
fn transition_count_equals_states_times_events() {
    let state_names = ["S0", "S1", "S2", "S3"];
    let event_names = ["E0", "E1", "E2"];
    let expected = state_names.len() * event_names.len(); // 12

    let mut transitions = Vec::new();
    for s in &state_names {
        for e in &event_names {
            transitions.push(transition(e, s, "S0"));
        }
    }
    assert_eq!(transitions.len(), expected);

    let md = make_machine(
        "Big",
        state_names.iter().map(|n| unit_state(n)).collect(),
        event_names.iter().map(|n| unit_event(n)).collect(),
        transitions,
    );
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        output.errors.is_empty(),
        "4×3 fully exhaustive machine should pass: {:?}",
        output.errors
    );
}

// ── Test: generic machine preserves type params in TypeDef ──────────

fn make_generic_machine(name: &str, type_params: &[&str]) -> MachineDecl {
    MachineDecl {
        wire: None,
        body_context: hew_parser::ast::SyntaxContext::ROOT,
        visibility: Visibility::Pub,
        name: Ident::new(name),
        type_params: type_params
            .iter()
            .map(|n| TypeParam {
                name: Ident::new(n),
                span: 0..0,
                bounds: vec![],
            })
            .collect(),
        const_params: vec![],
        where_clause: None,
        has_default: false,
        states: vec![unit_state("Idle"), unit_state("Active")],
        events: vec![unit_event("Start"), unit_event("Stop")],
        emits: vec![],
        transitions: vec![
            transition("Start", "Idle", "Active"),
            transition("Stop", "Active", "Idle"),
            wildcard_transition("Start"),
            wildcard_transition("Stop"),
        ],
        composite_groups: vec![],
    }
}

#[test]
fn generic_machine_type_params_survive_registration() {
    let md = make_generic_machine("Worker", &["T"]);
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        output.errors.is_empty(),
        "generic machine should type-check without errors, got: {:?}",
        output.errors
    );
    let td = output
        .type_def_at_path("Worker")
        .expect("Worker should be registered as a type");
    assert_eq!(
        td.type_params
            .iter()
            .map(ToString::to_string)
            .collect::<Vec<_>>(),
        vec!["T".to_string()],
        "generic machine type param T must survive into TypeDef"
    );
}

#[test]
fn generic_machine_multi_params_survive_registration() {
    let md = make_generic_machine("Pipeline", &["In", "Out"]);
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        output.errors.is_empty(),
        "multi-param generic machine should type-check, got: {:?}",
        output.errors
    );
    let td = output
        .type_def_at_path("Pipeline")
        .expect("Pipeline should be registered as a type");
    assert_eq!(
        td.type_params
            .iter()
            .map(ToString::to_string)
            .collect::<Vec<_>>(),
        vec!["In".to_string(), "Out".to_string()],
        "multi-param generic machine type params must survive into TypeDef"
    );
}

#[test]
fn non_generic_machine_type_params_empty() {
    // Regression: non-generic machines must still register with empty type_params.
    let md = make_generic_machine("Light", &[]);
    let output = check_items(vec![(Item::Machine(md), 0..0)]);
    assert!(
        output.errors.is_empty(),
        "non-generic machine should type-check, got: {:?}",
        output.errors
    );
    let td = output
        .type_def_at_path("Light")
        .expect("Light should be registered as a type");
    assert!(
        td.type_params.is_empty(),
        "non-generic machine must have empty type_params, got: {:?}",
        td.type_params
    );
}

#[test]
fn machine_step_dispatch() {
    let output = typecheck_isolated(
        r#"machine Light {
    events {
        Toggle;
    }

    state Off;
    state On;
    on Toggle: Off => .On;
    on Toggle: On => .Off;
}

fn main() {
    var light: Light = Light.Off;
    let _report = light.step(Light.Event.Toggle).expect("machine step failed");
    let name: string = light.state_name();
    let _ = name;
}
"#,
    );

    assert!(
        output.errors.is_empty(),
        "machine step/state_name dispatch should type-check, got: {:?}",
        output.errors
    );
}

#[test]
fn machine_step_suppresses_unused_mut_warning() {
    let output = typecheck_isolated(
        r#"machine Light {
    events {
        Toggle;
    }

    state Off;
    state On;
    on Toggle: Off => .On;
    on Toggle: On => .Off;
}

fn main() {
    var light: Light = Light.Off;
    light.step(Light.Event.Toggle).expect("machine step failed");
}
"#,
    );

    assert!(
        output.errors.is_empty(),
        "machine .step() on var receiver should type-check, got: {:?}",
        output.errors
    );
    assert!(
        !output
            .warnings
            .iter()
            .any(|w| w.message.contains("never reassigned")),
        ".step() must mark its receiver as written so UnusedMut is not warned, got: {:?}",
        output.warnings
    );
}

#[test]
fn machine_step_on_let_receiver_is_rejected() {
    let output = typecheck_isolated(
        r#"machine Light {
    events {
        Toggle;
    }

    state Off;
    state On;
    on Toggle: Off => .On;
    on Toggle: On => .Off;
}

fn main() {
    let light: Light = Light.Off;
    light.step(Light.Event.Toggle).expect("machine step failed");
}
"#,
    );

    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == hew_types::error::TypeErrorKind::MutabilityError),
        "Expected MutabilityError for .step() on let-bound receiver, got errors: {:?}",
        output.errors
    );
}

#[test]
fn machine_state_pattern_match_uses_variant_infrastructure() {
    let output = typecheck_isolated(
        r"machine TcpState {
    events {
        Connect;
        Disconnect;
    }

    state Closed;
    state Established { seq: i64; }
    on Connect: Closed => .Established { seq: 1 }
    on Connect: Established => .Established { seq: state.seq }
    on Disconnect: Closed => .Closed;
    on Disconnect: Established => .Closed;
}

fn seq_or_zero(state: TcpState) -> i64 {
    match state {
        TcpState.Closed => 0,
        TcpState.Established { seq } => seq,
    }
}
",
    );

    assert!(
        output.errors.is_empty(),
        "machine state pattern match should type-check, got: {:?}",
        output.errors
    );
    let matched_variants: Vec<_> = output
        .pattern_resolutions
        .values()
        .filter_map(|resolution| resolution.variant_match.as_ref())
        .filter(|variant_match| variant_match.type_name == "TcpState")
        .map(|variant_match| variant_match.variant_name.as_str())
        .collect();
    assert!(
        matched_variants.contains(&"Closed") && matched_variants.contains(&"Established"),
        "expected machine state variants to resolve through enum-pattern metadata, got: {:?}",
        output.pattern_resolutions
    );
}

#[test]
fn generic_machine_threads_type_params_into_state_event_and_step() {
    let output = typecheck_isolated(
        r#"machine Lifecycle<T> {
    events {
        Load { value: T; }
        Reset;
    }

    state Empty;
    state Loaded { value: T; }
    on Load: Empty => .Loaded { value: event.value }
    on Load: Loaded => .Loaded { value: event.value }
    on Reset: Empty => .Empty;
    on Reset: Loaded => .Empty;
}

fn main() {
    var lifecycle: Lifecycle<i64> = Lifecycle.Loaded { value: 1 };
    lifecycle.step(Lifecycle.Event.Load { value: 2 }).expect("machine step failed");
    let value: i64 = match lifecycle {
        Lifecycle.Empty => 0,
        Lifecycle.Loaded { value } => value,
    };
    let _ = value;
}
"#,
    );

    assert!(
        output.errors.is_empty(),
        "generic machine state/event threading should type-check, got: {:?}",
        output.errors
    );

    let machine_td = output.type_def_at_path("Lifecycle").unwrap();
    assert_eq!(
        machine_td
            .type_params
            .iter()
            .map(ToString::to_string)
            .collect::<Vec<_>>(),
        vec!["T".to_string()]
    );
    match &machine_td.variants["Loaded"] {
        hew_types::VariantDef::Struct(fields) => {
            assert_eq!(
                fields,
                &vec![("value".to_string(), Ty::param(machine_td.type_params[0]),)]
            );
        }
        other => panic!("expected Loaded to be a struct variant, got: {other:?}"),
    }

    let event_td = output.type_def_at_path("Lifecycle.Event").unwrap();
    assert_eq!(
        event_td
            .type_params
            .iter()
            .map(ToString::to_string)
            .collect::<Vec<_>>(),
        vec!["T".to_string()]
    );
    match &event_td.variants["Load"] {
        hew_types::VariantDef::Struct(fields) => {
            assert_eq!(
                fields,
                &vec![("value".to_string(), Ty::param(event_td.type_params[0]),)]
            );
        }
        other => panic!("expected Load to be a struct variant, got: {other:?}"),
    }

    let parameter = Ty::param(machine_td.type_params[0]);
    let receiver = Ty::named_head(
        output.visible_type_head("Lifecycle").unwrap(),
        vec![parameter.clone()],
    );
    let step = output
        .dispatched_method_sig(&receiver, Symbol::intern("step"))
        .expect("checked machine step");
    assert_eq!(
        step.params
            .iter()
            .map(|parameter| parameter.ty.clone())
            .collect::<Vec<_>>(),
        vec![
            Ty::named_in(&output.defs, "Lifecycle.Event", vec![parameter]),
            Ty::I64
        ]
    );
    assert!(step.param_defaults[1].is_some());
}

#[test]
fn user_defined_type_does_not_inherit_machine_methods() {
    let output = typecheck_isolated(
        r"type Light {
    value: i64;
}

fn main() {
    let light: Light = Light { value: 1 };
    light.state_name();
}
",
    );

    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UndefinedMethod),
        "plain user-defined types must not inherit the machine method surface, got: {:?}",
        output.errors
    );
}

/// MACHINE-SPEC, "Declaration and use": state constructors and patterns follow
/// ordinary enum rules, and so does the generated input enum.
#[test]
fn machine_event_matches_outside_a_transition() {
    let output = typecheck_isolated(
        r"machine Light {
    events {
        Toggle;
    }

    state Off;
    state On;
    on Toggle: Off => .On;
    on Toggle: On => .Off;
}

fn main() {
    let event: Light.Event = Light.Event.Toggle;
    let _: i64 = match event {
        Light.Event.Toggle => 1,
    };
}
",
    );

    assert!(
        output.errors.is_empty(),
        "matching a machine's input enum outside a transition must type-check, got: {:?}",
        output.errors
    );
}

// ── Module-graph import-scope tests ─────────────────────────────────────────
//
// These tests exercise the `collect_types` non-root-module loop, which is the
// code path exercised when a machine is defined in a library module and then
// loaded as a dependency via the module graph. This is distinct from the
// `Import { resolved_items }` path.
//
// Regression for: imported machine state/event binding tables not populated
// when module is in the non-root loop of `collect_types`.

fn module_node_with_items(id: &str, items: Vec<Spanned<Item>>) -> Module {
    Module {
        id: ModulePath::new([id.to_string()]),
        items,
        imports: vec![],
        source_paths: Vec::new(),
        doc: None,
    }
}

/// Machine in a non-root module-graph node: after `collect_types`, the
/// machine's `TypeDef` and unit-state constructor `fn_sig` must be registered
/// so that transition bodies in the same module can reference bare state names.
#[test]
fn imported_machine_unit_state_constructor_resolves() {
    // Build a 2-state machine in a non-root module.
    let md = make_machine(
        "Traffic",
        vec![unit_state("Red"), unit_state("Green")],
        vec![unit_event("Change")],
        vec![
            transition("Change", "Red", "Green"),
            transition("Change", "Green", "Red"),
        ],
    );

    let mut graph = ModuleGraph::new(ModulePath::new(["root"]));
    graph
        .add_module(module_node_with_items(
            "lights",
            vec![(Item::Machine(md), 0..0)],
        ))
        .unwrap();
    graph
        .add_module(module_node_with_items("root", vec![]))
        .unwrap();
    graph.compute_topo_order().expect("no cycles");

    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: vec![],
        module_doc: None,
        module_graph: Some(graph),
    };
    let mut checker = isolated_checker();
    let output = checker.check_program(&program);

    assert!(
        output.errors.is_empty(),
        "machine in non-root module must type-check without errors, got: {:?}",
        output.errors
    );

    // State constructors must be registered in fn_sigs so that transition bodies
    // that reference bare state names can resolve them.
    let machine = output.defs.lookup_path("lights.Traffic").unwrap();
    let receiver = Ty::named_in(&output.defs, "lights.Traffic", vec![]);
    for state in ["Red", "Green"] {
        let constructor = output
            .defs
            .member_of_kind(
                machine,
                hew_parser::ast::Symbol::intern(state),
                hew_types::DeclarationKind::MachineState,
            )
            .unwrap();
        assert_eq!(
            output.fn_sigs[&constructor].return_type, receiver,
            "an imported state constructor must return the exact machine identity"
        );
    }

    // Machine TypeDef must be populated with state variants
    assert!(
        output.type_def_at_path("lights.Traffic").is_some(),
        "imported machine registration must preserve its exact source owner"
    );
    let td = output.type_def_at_path("lights.Traffic").unwrap();
    assert!(
        td.variants.contains_key("Red"),
        "state variant 'Red' must appear in Traffic TypeDef"
    );
    assert!(
        td.variants.contains_key("Green"),
        "state variant 'Green' must appear in Traffic TypeDef"
    );

    // Companion event enum must also be registered
    assert!(
        output.type_def_at_path("lights.Traffic.Event").is_some(),
        "imported event registration must preserve its exact source owner"
    );
    let step = output
        .dispatched_method_sig(&receiver, Symbol::intern("step"))
        .expect("checked machine step");
    assert_eq!(
        step.params
            .iter()
            .map(|parameter| parameter.ty.clone())
            .collect::<Vec<_>>(),
        vec![
            Ty::named_in(&output.defs, "lights.Traffic.Event", vec![]),
            Ty::I64
        ],
        "an imported step method must accept the exact companion event identity"
    );
    assert!(step.param_defaults[1].is_some());
}

/// Payload state constructors (struct variants) resolve in a non-root module.
/// Regression: `Running { handle: event.handle }` style bodies failed with
/// "undefined variable" when the machine wasn't registered in `collect_types`'
/// non-root loop.
#[test]
fn imported_machine_payload_state_struct_literal_resolves() {
    // Machine with a payload state — the struct-literal transition body
    // `Counting { value: 0 }` requires the variant to be registered.
    let md = make_machine(
        "Counter",
        vec![
            unit_state("Idle"),
            state_with_fields("Counting", vec![("value", "i64")]),
        ],
        vec![unit_event("Start"), unit_event("Stop")],
        vec![
            payload_transition("Start", "Idle", "Counting", &["value"]),
            transition("Stop", "Counting", "Idle"),
            wildcard_transition("Start"),
            wildcard_transition("Stop"),
        ],
    );

    let mut graph = ModuleGraph::new(ModulePath::new(["root"]));
    graph
        .add_module(module_node_with_items(
            "counters",
            vec![(Item::Machine(md), 0..0)],
        ))
        .unwrap();
    graph
        .add_module(module_node_with_items("root", vec![]))
        .unwrap();
    graph.compute_topo_order().expect("no cycles");

    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: vec![],
        module_doc: None,
        module_graph: Some(graph),
    };
    let mut checker = isolated_checker();
    let output = checker.check_program(&program);

    assert!(
        output.errors.is_empty(),
        "payload-state machine in non-root module must type-check without errors: {:?}",
        output.errors
    );

    let td = output
        .type_def_at_path("counters.Counter")
        .expect("Counter type must be registered in the non-root module path");
    match &td.variants["Counting"] {
        hew_types::VariantDef::Struct(fields) => {
            assert_eq!(fields.len(), 1);
            assert_eq!(fields[0].0, "value");
        }
        other => panic!("expected Struct variant for 'Counting', got: {other:?}"),
    }
}

/// `check_machine_exhaustiveness` is invoked for machines in non-root modules.
/// Without the fix, the machine was never registered and `check_item` was
/// still called with an unregistered machine — exhaustiveness errors may be
/// suppressed because state/event tables were empty.
#[test]
fn imported_machine_exhaustiveness_runs() {
    // Deliberately incomplete machine: (Off, Dim) and (On, Dim) are missing.
    let md = make_machine(
        "Lamp",
        vec![unit_state("Off"), unit_state("On")],
        vec![unit_event("Toggle"), unit_event("Dim")],
        vec![
            transition("Toggle", "Off", "On"),
            transition("Toggle", "On", "Off"),
            // Missing: (Off, Dim) and (On, Dim) — must be reported
        ],
    );

    let mut graph = ModuleGraph::new(ModulePath::new(["root"]));
    graph
        .add_module(module_node_with_items(
            "lighting",
            vec![(Item::Machine(md), 0..0)],
        ))
        .unwrap();
    graph
        .add_module(module_node_with_items("root", vec![]))
        .unwrap();
    graph.compute_topo_order().expect("no cycles");

    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: vec![],
        module_doc: None,
        module_graph: Some(graph),
    };
    let mut checker = isolated_checker();
    let output = checker.check_program(&program);

    assert!(
        !output.errors.is_empty(),
        "exhaustiveness check must run for machines in non-root modules"
    );
    let messages: Vec<_> = output.errors.iter().map(|e| e.message.clone()).collect();
    assert!(
        messages
            .iter()
            .any(|m| m.contains("needs an unconditional fallback for `Off` / `Dim`")),
        "expected the missing-Dim coverage error for the imported machine, got: {messages:?}"
    );
}

/// Generic machine in a non-root module: type params survive into `TypeDef`.
/// Mirrors the Lifecycle<T> shape from the S8 stdlib.
#[test]
fn imported_generic_machine_type_params_survive_registration() {
    let md = MachineDecl {
        wire: None,
        body_context: hew_parser::ast::SyntaxContext::ROOT,
        visibility: Visibility::Pub,
        name: Ident::new("Worker"),
        type_params: vec![TypeParam {
            name: Ident::new("T"),
            span: 0..0,
            bounds: vec![],
        }],
        const_params: vec![],
        where_clause: None,
        has_default: false,
        states: vec![unit_state("Idle"), unit_state("Active")],
        events: vec![unit_event("Start"), unit_event("Stop")],
        emits: vec![],
        transitions: vec![
            transition("Start", "Idle", "Active"),
            transition("Stop", "Active", "Idle"),
            wildcard_transition("Start"),
            wildcard_transition("Stop"),
        ],
        composite_groups: vec![],
    };

    let mut graph = ModuleGraph::new(ModulePath::new(["root"]));
    graph
        .add_module(module_node_with_items(
            "workers",
            vec![(Item::Machine(md), 0..0)],
        ))
        .unwrap();
    graph
        .add_module(module_node_with_items("root", vec![]))
        .unwrap();
    graph.compute_topo_order().expect("no cycles");

    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: vec![],
        module_doc: None,
        module_graph: Some(graph),
    };
    let mut checker = isolated_checker();
    let output = checker.check_program(&program);

    assert!(
        output.errors.is_empty(),
        "generic machine in non-root module must type-check without errors: {:?}",
        output.errors
    );

    let td = output
        .type_def_at_path("workers.Worker")
        .expect("generic machine 'Worker' must be registered via the non-root module path");
    assert_eq!(
        td.type_params
            .iter()
            .map(ToString::to_string)
            .collect::<Vec<_>>(),
        vec!["T".to_string()],
        "generic type param T must survive into TypeDef when registered via module graph"
    );
    let event_td = output
        .type_def_at_path("workers.Worker.Event")
        .expect("companion event enum 'WorkerEvent' must be registered");
    assert_eq!(
        event_td
            .type_params
            .iter()
            .map(ToString::to_string)
            .collect::<Vec<_>>(),
        vec!["T".to_string()],
        "companion event enum must carry the same type param T"
    );
}

/// Audit: two modules in the graph each define a different machine — no
/// cross-module collision in `fn_sigs` or `type_defs`.
#[test]
fn two_modules_with_different_machines_no_collision() {
    let md_a = make_machine(
        "Alpha",
        vec![unit_state("Off"), unit_state("On")],
        vec![unit_event("Toggle")],
        vec![
            transition("Toggle", "Off", "On"),
            transition("Toggle", "On", "Off"),
        ],
    );
    let md_b = make_machine(
        "Beta",
        vec![unit_state("Idle"), unit_state("Busy")],
        vec![unit_event("Run"), unit_event("Done")],
        vec![
            transition("Run", "Idle", "Busy"),
            transition("Done", "Busy", "Idle"),
            wildcard_transition("Run"),
            wildcard_transition("Done"),
        ],
    );

    let root_id = ModulePath::new(["root"]);
    let mut graph = ModuleGraph::new(root_id.clone());
    graph
        .add_module(module_node_with_items(
            "mod_a",
            vec![(Item::Machine(md_a), 0..0)],
        ))
        .unwrap();
    graph
        .add_module(module_node_with_items(
            "mod_b",
            vec![(Item::Machine(md_b), 0..0)],
        ))
        .unwrap();
    graph
        .add_module(module_node_with_items("root", vec![]))
        .unwrap();
    graph.compute_topo_order().expect("no cycles");

    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: vec![],
        module_doc: None,
        module_graph: Some(graph),
    };
    let mut checker = isolated_checker();
    let output = checker.check_program(&program);

    assert!(
        output.errors.is_empty(),
        "two machines in separate non-root modules must not collide: {:?}",
        output.errors
    );

    assert!(
        output.type_def_at_path("mod_a.Alpha").is_some(),
        "Alpha must be registered"
    );
    assert!(
        output.type_def_at_path("mod_b.Beta").is_some(),
        "Beta must be registered"
    );
    for (machine, state) in [("mod_a.Alpha", "Off"), ("mod_b.Beta", "Idle")] {
        let owner = output.defs.lookup_path(machine).unwrap();
        let constructor = output
            .defs
            .member_of_kind(
                owner,
                hew_parser::ast::Symbol::intern(state),
                hew_types::DeclarationKind::MachineState,
            )
            .unwrap();
        assert!(output.fn_sigs.contains_key(&constructor));
    }
}

/// Gate program: a machine declaring `<T: Resource>` parses and
/// type-checks cleanly. Bound enforcement is parsed-only at this layer;
/// downstream slices will validate bound resolution against trait
/// definitions.
#[test]
fn machine_with_trait_bound_parses_and_checks() {
    let source = r"trait Resource {
    fn close(self);
}

machine Lifecycle<T: Resource> {
    events {
        Start { handle: T; }
        Stop;
    }

    state Idle;
    state Active { handle: T; }

    on Start: Idle => .Active { handle: event.handle }
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}
";
    let output = typecheck_isolated(source);
    assert!(
        output.errors.is_empty(),
        "trait-bounded machine should type-check, got: {:?}",
        output.errors
    );
    let td = output
        .type_def_at_path("Lifecycle")
        .expect("Lifecycle should be registered as a type");
    assert_eq!(
        td.type_params
            .iter()
            .map(ToString::to_string)
            .collect::<Vec<_>>(),
        vec!["T".to_string()]
    );
}

/// Slice β positive gate: a use site `Lifecycle<File>` where `File: Resource`
/// satisfies the declared bound — must type-check without bound diagnostics.
#[test]
fn machine_generic_use_site_satisfies_bound() {
    let source = r"trait Resource {
    fn close(self);
}

type File {
    path: i64;
}

impl Resource for File {
    fn close(self) {}
}

machine Lifecycle<T: Resource> {
    events {
        Start { handle: T; }
        Stop;
    }

    state Idle;
    state Active { handle: T; }

    on Start: Idle => .Active { handle: event.handle }
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}

fn main() {
    let f = File { path: 7 };
    let m = Lifecycle.Active { handle: f };
}
";
    let output = typecheck_isolated(source);
    assert!(
        output.errors.is_empty(),
        "use-site satisfying bound must type-check, got: {:?}",
        output.errors
    );
}

/// Slice β negative gate: a use site `Lifecycle<Plain>` where `Plain` does
/// not implement `Resource` must produce a `BoundsNotSatisfied` diagnostic
/// naming the trait and the type-param.
#[test]
fn machine_generic_use_site_violates_bound_errors() {
    let source = r"trait Resource {
    fn close(self);
}

type Plain {
    x: i64;
}

machine Lifecycle<T: Resource> {
    events {
        Start { handle: T; }
        Stop;
    }

    state Idle;
    state Active { handle: T; }

    on Start: Idle => .Active { handle: event.handle }
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}

fn main() {
    let p = Plain { x: 1 };
    let m = Lifecycle.Active { handle: p };
}
";
    let output = typecheck_isolated(source);
    let bound_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.kind == TypeErrorKind::BoundsNotSatisfied)
        .collect();
    assert_eq!(
        bound_errors.len(),
        1,
        "use-site violating bound must produce exactly one BoundsNotSatisfied (dedup gate); got: {:?}",
        output.errors
    );
    let msg = &bound_errors[0].message;
    assert!(
        msg.contains("Plain") && msg.contains("Resource"),
        "diagnostic must name the offending type and the unmet trait, got: {msg}"
    );
}

/// Slice β negative gate: an unknown trait name in a machine generic bound
/// must produce an `UndefinedType` diagnostic at the machine declaration
/// site rather than silently passing through.
#[test]
fn machine_generic_unknown_trait_in_bound_errors() {
    let source = r"machine Lifecycle<T: NonExistentTrait> {
    events {
        Start { handle: T; }
        Stop;
    }

    state Idle;
    state Active { handle: T; }

    on Start: Idle => .Active { handle: event.handle }
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}
";
    let output = typecheck_isolated(source);
    let unknown_trait_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| {
            e.kind == TypeErrorKind::UndefinedType
                && e.message.contains("NonExistentTrait")
                && e.message.contains("unknown trait")
        })
        .collect();
    assert!(
        !unknown_trait_errors.is_empty(),
        "unknown trait in machine generic bound must produce UndefinedType, got: {:?}",
        output.errors
    );
}

// ── State entry/exit lifecycle block checks ──────────────────────────────────

/// A machine with well-typed entry/exit blocks must type-check without errors.
#[test]
fn machine_state_entry_exit_well_typed_no_errors() {
    let output = typecheck_isolated(
        r"machine Door {
    events {
        Push;
        Pull;
    }

    state Closed {
        entry {
            let _x: i64 = 1;
        }
        exit {
            let _y: i64 = 2;
        }
    }
    state Open;

    on Push: Closed => .Open;
    on Push: Open => .Open;
    on Pull: Open => .Closed;
    on Pull: Closed => .Closed;
}
",
    );
    assert!(
        output.errors.is_empty(),
        "machine with well-typed entry/exit blocks must type-check without errors, got: {:?}",
        output.errors
    );
}

/// A type error inside a state entry block must be reported.
#[test]
fn machine_state_entry_type_error_reported() {
    let output = typecheck_isolated(
        r"machine Door {
    events {
        Push;
        Pull;
    }

    state Closed {
        entry {
            // assigning a bool to an i64 — must be a type error
            let _x: i64 = true;
        }
    }
    state Open;

    on Push: Closed => .Open;
    on Push: Open => .Open;
    on Pull: Open => .Closed;
    on Pull: Closed => .Closed;
}
",
    );
    assert!(
        !output.errors.is_empty(),
        "type error inside state entry block must produce a diagnostic"
    );
}

/// A type error inside a state exit block must be reported.
#[test]
fn machine_state_exit_type_error_reported() {
    let output = typecheck_isolated(
        r"machine Door {
    events {
        Push;
        Pull;
    }

    state Open {
        exit {
            // assigning a bool to an i64 — must be a type error
            let _x: i64 = true;
        }
    }
    state Closed;

    on Push: Closed => .Open;
    on Push: Open => .Open;
    on Pull: Open => .Closed;
    on Pull: Closed => .Closed;
}
",
    );
    assert!(
        !output.errors.is_empty(),
        "type error inside state exit block must produce a diagnostic"
    );
}

/// MACHINE-SPEC, "Hooks and wildcard targets": a hook runs inside the rule
/// selected for one input, so the selected input's payload is in scope.
#[test]
fn machine_state_entry_reads_the_selected_input_payload() {
    let output = typecheck_isolated(
        r"machine Door {
    events {
        Push { force: i64; }
        Pull;
    }
    emits {
        Note { count: i64; }
    }

    state Open;
    state Closed {
        entry {
            emit Note { count: event.force };
        }
    }

    on Push: Open => .Closed;
    on Pull: Closed => .Open;
    default { state }
}
",
    );
    assert!(
        output.errors.is_empty(),
        "an entry hook must read the selected input's payload, got: {:?}",
        output.errors
    );
}

/// The same scope is fail-closed: a field the selected input does not declare
/// is refused rather than resolved against some other input.
#[test]
fn generic_machine_holds_handles_and_refuses_an_unstageable_payload() {
    // Purity restricts what a transition does, not the types state holds
    // (D530): an actor handle is an ordinary state payload. A direct
    // `#[resource]` argument has no independent value copy for the staged
    // step, so that instantiation is refused naming the machine, state, field
    // and type at the transition that takes the payload.
    let source = |argument: &str| {
        format!(
            "
        actor Worker {{
            let id: i64;

            receive fn ping() -> i64 {{
                return self.id;
            }}
        }}
        #[resource]
        type Conn {{ fd: i64; }}
        impl Conn {{ fn close(consume self) {{}} }}
        machine Slot<T> {{
            events {{ Put {{ value: T; }} Clear; }}
            state Empty;
            state Full {{ value: T; }}
            on Put: Empty => Full {{ value: event.value }}
            on Clear: Full => Empty;
            default {{ state }}
        }}
        fn main() {{
            var slot: Slot<{argument}> = .Empty;
        }}
        "
        )
    };
    let handle = typecheck_isolated(&source("Worker"));
    assert!(handle.errors.is_empty(), "{:#?}", handle.errors);

    let resource_source = source("Conn");
    let resource = typecheck_isolated(&resource_source);
    let refusal = resource
        .errors
        .iter()
        .find(|error| error.message.contains("no independent value copy"))
        .unwrap_or_else(|| panic!("expected a staging refusal: {:#?}", resource.errors));
    assert!(
        refusal
            .message
            .contains("machine `Slot<Conn>` state `Full` field `value` holds `Conn`"),
        "{}",
        refusal.message
    );
    assert_eq!(&resource_source[refusal.span.clone()], "Empty");
}

#[test]
fn generic_machine_instantiated_with_a_value_type_is_admitted() {
    // Negative control for the refusal above: the same machine at a pure
    // argument carries no diagnostic.
    let output = typecheck_isolated(
        r#"machine Slot<T> {
    events {
        Put { value: T; }
        Clear;
    }
    state Empty;
    state Full { value: T; }
    on Put: Empty => Full { value: event.value }
    on Clear: Full => Empty;
    default { state }
}

fn main() {
    var slot: Slot<i64> = .Empty;
    let _ = slot.step(.Put { value: 3 }).expect("machine step failed");
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "a generic machine at a value type must type-check: {:#?}",
        output.errors
    );
}

/// Releasing a `#[resource]` runs its authored `close`, so the purity proof
/// judges that `close` wherever a transition, one of its helpers or a concrete
/// instantiation's states and events can reach the resource. An effect-free
/// `close` keeps the machine pure.
#[test]
fn machine_release_proves_the_resource_close() {
    let source = |close: &str, rest: &str| {
        format!(
            "
        #[resource]
        type Tag {{ id: i64; }}
        impl Tag {{ fn close(consume self) {{ {close} }} }}
        {rest}
        "
        )
    };
    let helper = "fn weigh(n: i64) -> i64 {\n    let t = Tag { id: n };\n    t.id + 1\n}\n\nmachine Counter {\n    events {\n        Bump;\n    }\n    state Idle;\n    state Live { n: i64; }\n    on Bump: Idle => Live { n: weigh(1) }\n    on Bump: Live => Live reenter { n: state.n + 1 }\n    default { state }\n}\n\nfn main() {\n    var c: Counter = .Idle;\n    let _ = c.step(.Bump).expect(\"machine step failed\");\n}\n";
    let payload = "machine Link {\n    events {\n        Open { id: i64; }\n        Shut;\n    }\n    state Idle;\n    state Live { tag: Rc<Tag>; }\n    on Open { id }: Idle => Live { tag: Rc.new(Tag { id: id }) }\n    on Shut: Live => Idle;\n    default { state }\n}\n\nfn main() {\n    var l: Link = .Idle;\n    let _ = l.step(.Open { id: 1 }).expect(\"machine step failed\");\n}\n";
    let generic = "machine Slot<T> {\n    events {\n        Put { value: T; }\n        Clear;\n    }\n    state Empty;\n    state Full { value: T; }\n    on Put: Empty => Full { value: event.value }\n    on Clear: Full => Empty;\n    default { state }\n}\n\nfn main() {\n    var slot: Slot<Rc<Tag>> = .Empty;\n    let _ = slot.step(.Clear).expect(\"machine step failed\");\n}\n";
    for rest in [helper, payload, generic] {
        let refused = typecheck_isolated(&source("println(f\"close {self.id}\");", rest));
        assert!(
            refused.errors.iter().any(|error| error.message.contains(
                "not demonstrably pure: releasing `Tag` runs its `close`: `println(...)` is not admitted"
            ) || error.message.contains(
                "not demonstrably pure: call to `weigh`: releasing `Tag` runs its `close`: `println(...)` is not admitted"
            )),
            "{rest}: {:#?}",
            refused.errors
        );
        let accepted = typecheck_isolated(&source("", rest));
        assert!(accepted.errors.is_empty(), "{rest}: {:#?}", accepted.errors);
    }
}

/// Releasing a `#[linear]` value implicitly runs its `#[on(abandon)]` hook, so
/// the machine purity proof must inspect that hook wherever a transition, its
/// helpers, or a concrete instantiation's states and events can reach the
/// linear type. An effect-free `#[on(abandon)]` hook keeps the machine pure.
#[test]
fn machine_release_proves_the_linear_abandon_hook() {
    let source = |abandon: &str, rest: &str| {
        format!(
            "
        #[linear]
        type Ticket {{ id: i64; }}
        impl Ticket {{
            #[on(abandon)]
            fn discard(consume self) {{ {abandon} }}
            fn consume_ticket(consume self) -> i64 {{ self.id }}
        }}
        {rest}
        "
        )
    };
    let local_body = "machine Direct {\n    events {\n        Bump;\n    }\n    state Idle;\n    state Live { n: i64; }\n    on Bump: Idle => Live {\n        let t = Ticket { id: 7 };\n        .Live { n: t.consume_ticket() }\n    }\n    default { state }\n}\n\nfn main() {\n    var d: Direct = .Idle;\n    let _ = d.step(.Bump).expect(\"machine step failed\");\n}\n";
    let helper = "fn weigh(n: i64) -> i64 {\n    let t = Ticket { id: n };\n    t.consume_ticket() + 1\n}\n\nmachine Counter {\n    events {\n        Bump;\n    }\n    state Idle;\n    state Live { n: i64; }\n    on Bump: Idle => Live { n: weigh(1) }\n    on Bump: Live => Live reenter { n: state.n + 1 }\n    default { state }\n}\n\nfn main() {\n    var c: Counter = .Idle;\n    let _ = c.step(.Bump).expect(\"machine step failed\");\n}\n";
    let event_payload = "machine Inbox {\n    events {\n        Submit { ticket: Ticket; }\n    }\n    state Idle;\n    state Done { n: i64; }\n    on Submit { ticket }: Idle => Done { n: ticket.consume_ticket() }\n    default { state }\n}\n\nfn main() {\n    var box: Inbox = .Idle;\n    let _ = box.step(.Submit { ticket: Ticket { id: 3 } }).expect(\"machine step failed\");\n}\n";
    for rest in [local_body, helper, event_payload] {
        let refused = typecheck_isolated(&source("println(f\"abandon {self.id}\");", rest));
        assert!(
            refused.errors.iter().any(|error| {
                error.message.contains("not demonstrably pure:")
                    && error.message.contains(
                        "releasing `Ticket` runs its `#[on(abandon)]` hook: `println(...)` is not admitted",
                    )
            }),
            "{rest}: {:#?}",
            refused.errors
        );
        let accepted = typecheck_isolated(&source("", rest));
        assert!(accepted.errors.is_empty(), "{rest}: {:#?}", accepted.errors);
    }
}

#[test]
fn machine_transition_supervisor_spawn_refused_as_impure() {
    // Spawning a supervisor from a transition body is refused by machine
    // normalization, which runs before HIR. This replaces the HIR pre-pass
    // walker's `Item::Machine` arm: a machine that normalizes has no machine
    // item left to walk, and one that does not never reaches HIR.
    let output = typecheck_isolated(
        r"supervisor Root {
    strategy: one_for_one;
    child worker: Worker;
}

actor Worker {
    receive fn work() {}
}

machine M {
    events {
        Tick;
    }

    state Active;
    on Tick: Active => Active reenter {
        let s = spawn Root { value: 1 };
        .Active
    }
}

fn main() {}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("pure machine evaluator")),
        "a supervisor spawn in a transition body must be refused as impure: {:#?}",
        output.errors
    );
}

#[test]
fn machine_state_entry_supervisor_spawn_refused_as_impure() {
    // The same refusal from a state `entry` hook, the other user-expression
    // position the retired HIR walker covered.
    let output = typecheck_isolated(
        r"supervisor Root {
    strategy: one_for_one;
    child worker: Worker;
}

actor Worker {
    receive fn work() {}
}

machine M {
    events {
        Tick;
    }

    state Idle {
        entry {
            let s = spawn Root { value: 1 };
        }
    }
    on Tick: Idle => Idle reenter;
}

fn main() {}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("pure machine evaluator")),
        "a supervisor spawn in a state entry hook must be refused as impure: {:#?}",
        output.errors
    );
}

#[test]
fn machine_state_entry_unknown_input_field_errors() {
    let output = typecheck_isolated(
        r"machine Door {
    events {
        Push { force: i64; }
        Pull;
    }
    emits {
        Note { count: i64; }
    }

    state Open;
    state Closed {
        entry {
            emit Note { count: event.weight };
        }
    }

    on Push: Open => .Closed;
    on Pull: Closed => .Open;
    default { state }
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("has no field `weight`")),
        "an unknown input field in an entry hook must be refused, got: {:?}",
        output.errors
    );
}

/// `state` IS in scope inside entry/exit — reading it must not produce an error.
#[test]
fn machine_state_entry_state_binding_in_scope() {
    let output = typecheck_isolated(
        r"machine Door {
    events {
        Push;
        Pull;
    }

    state Closed {
        entry {
            // `state` is the machine value; discarding it must be fine
            let _s = state;
        }
    }
    state Open;

    on Push: Closed => .Open;
    on Push: Open => .Open;
    on Pull: Open => .Closed;
    on Pull: Closed => .Closed;
}
",
    );
    assert!(
        output.errors.is_empty(),
        "`state` must be in scope inside an entry block, got: {:?}",
        output.errors
    );
}

/// Payload state fields resolve in an entry block.
/// `state.seq` must type-check to `i64` when the state is `Established { seq: i64 }`.
#[test]
fn machine_state_entry_payload_field_resolves() {
    let output = typecheck_isolated(
        r"machine TcpState {
    events {
        Connect;
        Disconnect;
    }

    state Closed;
    state Established {
        seq: i64;
        entry {
            // `state.seq` must resolve - payload field on the current state
            let _n: i64 = state.seq;
        }
    }

    on Connect: Closed => .Established { seq: 0 }
    on Connect: Established => .Established { seq: state.seq }
    on Disconnect: Closed => .Closed;
    on Disconnect: Established => .Closed;
}
",
    );
    assert!(
        output.errors.is_empty(),
        "payload field `state.seq` must resolve inside a state entry block, got: {:?}",
        output.errors
    );
}

/// Payload state fields resolve in an exit block.
/// `state.seq` must type-check to `i64` when the state is `Established { seq: i64 }`.
#[test]
fn machine_state_exit_payload_field_resolves() {
    let output = typecheck_isolated(
        r"machine TcpState {
    events {
        Connect;
        Disconnect;
    }

    state Closed;
    state Established {
        seq: i64;
        exit {
            // `state.seq` must resolve - payload field on the current state
            let _n: i64 = state.seq;
        }
    }

    on Connect: Closed => .Established { seq: 0 }
    on Connect: Established => .Established { seq: state.seq }
    on Disconnect: Closed => .Closed;
    on Disconnect: Established => .Closed;
}
",
    );
    assert!(
        output.errors.is_empty(),
        "payload field `state.seq` must resolve inside a state exit block, got: {:?}",
        output.errors
    );
}

/// A field that does not exist on the payload state must be an error in entry.
#[test]
fn machine_state_entry_nonexistent_payload_field_errors() {
    let output = typecheck_isolated(
        r"machine TcpState {
    events {
        Connect;
        Disconnect;
    }

    state Closed;
    state Established {
        seq: i64;
        entry {
            let _n: i64 = state.no_such_field;
        }
    }

    on Connect: Closed => .Established { seq: 0 }
    on Connect: Established => .Established { seq: state.seq }
    on Disconnect: Closed => .Closed;
    on Disconnect: Established => .Closed;
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.message.contains("has no field `no_such_field`")),
        "accessing a nonexistent payload field in entry must be refused, got: {:?}",
        output.errors
    );
}

/// Transition guard expressions must still be type-checked (regression guard).
/// A guard with a type error must be reported.
#[test]
fn machine_transition_guard_type_error_reported() {
    let output = typecheck_isolated(
        r"machine Door {
    events {
        Push;
        Pull;
    }

    state Closed;
    state Open;

    // guard expects bool, but 42 is i64 — type error
    on Push: Closed => .Open when 42;
    on Push: Open => .Open;
    on Pull: Open => .Closed;
    on Pull: Closed => .Closed;
}
",
    );
    assert!(
        !output.errors.is_empty(),
        "type error in transition guard must produce a diagnostic"
    );
}

/// A type error inside a state entry block is reported like any other body
/// diagnostic. Normalization refuses a malformed machine before checking, so a
/// coverage gap and a hook type error are no longer reported together.
#[test]
fn machine_entry_block_type_error_reported() {
    let output = typecheck_isolated(
        r"machine Door {
    events {
        Push;
        Pull;
    }

    state Closed {
        entry {
            let _x: i64 = true;
        }
        // type error
        }
    state Open;

    on Push: Closed => .Open;
    on Push: Open => .Open;
    on Pull: Open => .Closed;
    on Pull: Closed => .Closed;
}
",
    );
    assert!(
        output.errors.iter().any(|e| matches!(
            e.kind,
            TypeErrorKind::Mismatch {
                ref expected,
                ref actual
            } if expected == "i64" && actual == "bool"
        )),
        "a type error inside a state entry block must be reported, got: {:?}",
        output.errors
    );
}

// ── where-clause bound acceptance ────────────────────────────────────

/// `machine M<T> where T: Resource` — checker accepts the where-clause
/// form, populates the `machine_type_param_bounds` side table from it,
/// and downstream bound-enforcement at struct-init treats the where
/// bound identically to an inline `<T: Resource>`.
#[test]
fn machine_where_clause_bound_resolves_and_enforces() {
    let source = r"trait Resource {
    fn close(self);
}

type File {
    path: i64;
}

impl Resource for File {
    fn close(self) {}
}

machine Holder<T> where T: Resource {
    events {
        Start { handle: T; }
        Stop;
    }

    state Idle;
    state Active { handle: T; }

    on Start: Idle => .Active { handle: event.handle }
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}

fn main() {
    let f = File { path: 7 };
    let m = Holder.Active { handle: f };
}
";
    let output = typecheck_isolated(source);
    assert!(
        output.errors.is_empty(),
        "where-clause bound satisfied at use site must type-check, got: {:?}",
        output.errors
    );
}

/// `machine M<T> where T: Resource` with use site supplying a type
/// that does NOT implement `Resource` must produce `BoundsNotSatisfied`.
/// Confirms the where-clause form reaches the same enforcement path
/// as inline bounds.
#[test]
fn machine_where_clause_bound_violation_errors() {
    let source = r"trait Resource {
    fn close(self);
}

type Plain {
    x: i64;
}

machine Holder<T> where T: Resource {
    events {
        Start { handle: T; }
        Stop;
    }

    state Idle;
    state Active { handle: T; }

    on Start: Idle => .Active { handle: event.handle }
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}

fn main() {
    let p = Plain { x: 1 };
    let m = Holder.Active { handle: p };
}
";
    let output = typecheck_isolated(source);
    let bound_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.kind == TypeErrorKind::BoundsNotSatisfied)
        .collect();
    assert_eq!(
        bound_errors.len(),
        1,
        "where-clause bound violated at use site must produce exactly one BoundsNotSatisfied (dedup gate); got: {:?}",
        output.errors
    );
}

/// `machine M<T> where Foo: Trait` where `Foo` is not declared in the
/// machine's type-param list is a closed user error — fail with
/// `UndefinedType` at the where-clause site rather than silently
/// ignoring the predicate.
#[test]
fn machine_where_clause_undeclared_param_errors() {
    let source = r"trait Resource {
    fn close(self);
}

machine Bogus where U: Resource {
    events {
        Start;
        Stop;
    }

    state Idle;
    state Active;

    on Start: Idle => .Active;
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}
";
    let output = typecheck_isolated(source);
    assert!(
        output.errors.iter().any(|error| {
            error.kind == TypeErrorKind::MachineDeclaration
                && error
                    .message
                    .contains("must name a declared type parameter")
        }),
        "a where-clause predicate on an undeclared name must fail closed, got: {:?}",
        output.errors
    );
}

/// `machine M<T: Resource> where T: Resource` — duplicate inline + where
/// bound on the same trait collapses to a single bound list. No
/// diagnostic emitted; the side table has exactly one entry for
/// `Resource`.
#[test]
fn machine_duplicate_inline_and_where_bound_dedups() {
    let source = r"trait Resource {
    fn close(self);
}

type File {
    path: i64;
}

impl Resource for File {
    fn close(self) {}
}

machine Twin<T: Resource> where T: Resource {
    events {
        Start { handle: T; }
        Stop;
    }

    state Idle;
    state Active { handle: T; }

    on Start: Idle => .Active { handle: event.handle }
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}

fn main() {
    let f = File { path: 7 };
    let m = Twin.Active { handle: f };
}
";
    let output = typecheck_isolated(source);
    assert!(
        output.errors.is_empty(),
        "dedup'd inline+where bound must type-check, got: {:?}",
        output.errors
    );
    // Internal bound-table dedup is not directly observable at the
    // checker layer (the table is a private side structure). What is
    // observable, and what this test pins, is the surface contract:
    // the program type-checks and bound enforcement at the use site
    // recognises the satisfied bound exactly once — no spurious
    // double diagnostic from the duplicated inline + where predicate.
}

// ── machine-instantiation bound enforcement: type-annotation path ────
//
// Annotations like `var x: Holder<Plain>` resolve through
// `resolve_type_expr`. The canonical helper fires at this seam so
// the annotation site itself rejects unsatisfied bounds — bound
// enforcement is no longer deferred until brace-init at the value
// position.

/// `var x: Holder<File>` with `File: Resource` accepts cleanly.
#[test]
fn machine_type_annotation_bound_satisfied_typechecks() {
    let source = r"trait Resource {
    fn close(self);
}

type File {
    path: i64;
}

impl Resource for File {
    fn close(self) {}
}

machine Holder<T: Resource> {
    events {
        Start { handle: T; }
        Stop;
    }

    state Idle;
    state Active { handle: T; }

    on Start: Idle => .Active { handle: event.handle }
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}

fn use_holder(h: Holder<File>) -> Holder<File> {
    h
}
";
    let output = typecheck_isolated(source);
    assert!(
        output.errors.is_empty(),
        "machine annotation `Holder<File>` with File: Resource must type-check, got: {:?}",
        output.errors
    );
}

/// `var x: Holder<Plain>` with `Plain` not implementing `Resource`
/// emits `BoundsNotSatisfied` at the annotation site even when no
/// brace-init occurs in the same function — the canonical helper
/// fires at type-annotation resolution.
#[test]
fn machine_type_annotation_bound_violation_errors_at_annotation_site() {
    let source = r"trait Resource {
    fn close(self);
}

type Plain {
    x: i64;
}

machine Holder<T: Resource> {
    events {
        Start { handle: T; }
        Stop;
    }

    state Idle;
    state Active { handle: T; }

    on Start: Idle => .Active { handle: event.handle }
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}

fn use_holder(h: Holder<Plain>) {}
";
    let output = typecheck_isolated(source);
    let bound_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.kind == TypeErrorKind::BoundsNotSatisfied)
        .collect();
    // Exact-count assertion: one annotation site (`h: Holder<Plain>`)
    // → exactly one BoundsNotSatisfied diagnostic. Asserting a
    // precise count rather than "at least one" demonstrates the
    // helper dedup gate is on (no duplicate emission from
    // signature-registration + body-resolution sweeps over the same
    // span).
    assert_eq!(
        bound_errors.len(),
        1,
        "annotation `Holder<Plain>` must emit exactly 1 BoundsNotSatisfied at the parameter annotation site, got: {:?}",
        output.errors
    );
}

/// Annotation in `let` binding form (`let h: Holder<Plain> = …`) also
/// routes through `resolve_type_expr` — the bound violation surfaces
/// regardless of whether the annotation occupies a parameter or local
/// binding slot.
#[test]
fn machine_let_annotation_bound_violation_errors() {
    let source = r"trait Resource {
    fn close(self);
}

type Plain {
    x: i64;
}

machine Holder<T: Resource> {
    events {
        Start { handle: T; }
        Stop;
    }

    state Idle;
    state Active { handle: T; }

    on Start: Idle => .Active { handle: event.handle }
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}

fn main() {
    let p = Plain { x: 1 };
    let h: Holder<Plain> = .Active { handle: p };
}
";
    let output = typecheck_isolated(source);
    let bound_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.kind == TypeErrorKind::BoundsNotSatisfied)
        .collect();
    assert_eq!(
        bound_errors.len(),
        1,
        "let annotation `Holder<Plain>` must emit exactly 1 BoundsNotSatisfied at the binding site, got: {:?}",
        output.errors
    );
}

/// A non-machine generic name (e.g. a generic record type) routed
/// through the same `resolve_type_expr` annotation seam must NOT
/// emit a spurious `BoundsNotSatisfied` diagnostic — the canonical
/// helper's first action is to look up the name in the machine
/// bounds table, which returns `None` for non-machine carriers and
/// short-circuits cleanly.
#[test]
fn non_machine_annotation_does_not_trigger_machine_bound_check() {
    let source = r"type Box<T> {
    value: T;
}

fn use_box(b: Box<i64>) -> Box<i64> {
    b
}
";
    let output = typecheck_isolated(source);
    assert!(
        output.errors.is_empty(),
        "non-machine generic annotation must not trigger machine bound enforcement, got: {:?}",
        output.errors
    );
}

// ── machine-instantiation bound enforcement: ctor coercion-arm path ──
//
// Constructor forms where the expected type pins the machine
// instantiation (`var m: Holder<Plain> = Holder::Active { … }`) route
// through the enum-variant coercion arm in `check_against`. The
// canonical helper fires alongside `record_concrete_record_init_type_args`
// at that site so the bound is enforced from the expected-type pin,
// not just from inferred-T at the synthesis path.

/// Negative: coercion-arm ctor with expected machine type whose
/// substitution violates the declared bound must emit
/// `BoundsNotSatisfied`. Pins Path-3 wiring.
#[test]
fn machine_ctor_coercion_arm_bound_violation_errors() {
    let source = r"trait Resource {
    fn close(self);
}

type Plain {
    x: i64;
}

machine Holder<T: Resource> {
    events {
        Start { handle: T; }
        Stop;
    }

    state Idle;
    state Active { handle: T; }

    on Start: Idle => .Active { handle: event.handle }
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}

fn build() -> Holder<Plain> {
    let p = Plain { x: 1 };
    .Active { handle: p }
}
";
    let output = typecheck_isolated(source);
    let bound_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.kind == TypeErrorKind::BoundsNotSatisfied)
        .collect();
    assert_eq!(
        bound_errors.len(),
        1,
        "ctor coercion arm with expected `Holder<Plain>` must emit exactly one BoundsNotSatisfied (dedup gate); got: {:?}",
        output.errors
    );
}

// =====================================================================
// Nested-position bound enforcement (F2 fix).
//
// `resolve_type_expr` must enforce machine-trait bounds on every
// nested `Ty::Named` inside an annotation, not only the outermost
// type. The recursive walker visits Tuple, Array/Slice/Pointer/Task,
// Function/Closure params+ret+captures, TraitObject trait-args +
// assoc-bindings, and Named's own `args`. Dedup of identical
// `(machine_name, type_args)` pairs within a single annotation is
// covered by the multi-occurrence test below.
// =====================================================================

/// `Option<Holder<Plain>>` — generic-wrapper nesting. The
/// outermost `Ty::Named` is `Option`, which is not a machine, so
/// the original single-level check at `resolve_type_expr` missed
/// the inner `Holder<Plain>`. The recursive walker must descend
/// into `Option`'s type-arg and enforce on the inner
/// instantiation.
#[test]
fn machine_nested_in_generic_wrapper_enforces_bound() {
    let source = r"trait Resource {
    fn close(self);
}

type Plain {
    x: i64;
}

machine Holder<T: Resource> {
    events {
        Start { handle: T; }
        Stop;
    }

    state Idle;
    state Active { handle: T; }

    on Start: Idle => .Active { handle: event.handle }
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}

fn takes(opt: Option<Holder<Plain>>) -> i64 {
    0
}
";
    let output = typecheck_isolated(source);
    let bound_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.kind == TypeErrorKind::BoundsNotSatisfied)
        .collect();
    assert_eq!(
        bound_errors.len(),
        1,
        "nested `Holder<Plain>` inside `Option<…>` must emit exactly 1 BoundsNotSatisfied, got: {:?}",
        output.errors
    );
}

/// `(Holder<Plain>, i64)` — tuple nesting. The outer resolved
/// type is a `Ty::Tuple`, which the original single-level check
/// never inspected. The walker must descend into each tuple
/// element.
#[test]
fn machine_nested_in_tuple_enforces_bound() {
    let source = r"trait Resource {
    fn close(self);
}

type Plain {
    x: i64;
}

machine Holder<T: Resource> {
    events {
        Start { handle: T; }
        Stop;
    }

    state Idle;
    state Active { handle: T; }

    on Start: Idle => .Active { handle: event.handle }
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}

fn takes(pair: (Holder<Plain>, i64)) -> i64 {
    0
}
";
    let output = typecheck_isolated(source);
    let bound_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.kind == TypeErrorKind::BoundsNotSatisfied)
        .collect();
    assert_eq!(
        bound_errors.len(),
        1,
        "nested `Holder<Plain>` inside tuple must emit exactly 1 BoundsNotSatisfied, got: {:?}",
        output.errors
    );
}

/// `fn(Holder<Plain>) -> i64` — function-type nesting. The outer
/// resolved type is `Ty::Function`, whose params + ret were not
/// reachable from the original outer `Ty::Named` check.
#[test]
fn machine_nested_in_function_type_enforces_bound() {
    let source = r"trait Resource {
    fn close(self);
}

type Plain {
    x: i64;
}

machine Holder<T: Resource> {
    events {
        Start { handle: T; }
        Stop;
    }

    state Idle;
    state Active { handle: T; }

    on Start: Idle => .Active { handle: event.handle }
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}

fn takes_fn(f: fn(Holder<Plain>) -> i64) -> i64 {
    0
}
";
    let output = typecheck_isolated(source);
    let bound_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.kind == TypeErrorKind::BoundsNotSatisfied)
        .collect();
    assert_eq!(
        bound_errors.len(),
        1,
        "nested `Holder<Plain>` inside `fn(…) -> …` must emit exactly 1 BoundsNotSatisfied, got: {:?}",
        output.errors
    );
}

/// Multi-resolution surface — the same `Holder<Plain>` appears
/// twice in a single tuple annotation. Both occurrences resolve
/// to identical `(machine_name="Holder", args=[Plain])` and would
/// otherwise emit two duplicate diagnostics keyed on the same
/// outer annotation span. The walker's per-annotation
/// `(name, args)` dedup must collapse them to exactly one
/// diagnostic.
#[test]
fn machine_multi_resolution_in_one_annotation_dedups() {
    let source = r"trait Resource {
    fn close(self);
}

type Plain {
    x: i64;
}

machine Holder<T: Resource> {
    events {
        Start { handle: T; }
        Stop;
    }

    state Idle;
    state Active { handle: T; }

    on Start: Idle => .Active { handle: event.handle }
    on Stop: Active => .Idle;
    on Start: _ => _ {
        state
    }
    on Stop: _ => _ {
        state
    }
}

fn takes(pair: (Holder<Plain>, Holder<Plain>)) -> i64 {
    0
}
";
    let output = typecheck_isolated(source);
    let bound_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.kind == TypeErrorKind::BoundsNotSatisfied)
        .collect();
    assert_eq!(
        bound_errors.len(),
        1,
        "two occurrences of `Holder<Plain>` within one annotation must dedup to exactly 1 BoundsNotSatisfied, got: {:?}",
        output.errors
    );
}

// ── Const parameters and depth-1 composite states ───────────────────────

/// HEW-SPEC-2026 §3.11.2: a const parameter's declared default is its value,
/// named in guards like an ordinary immutable binding.
#[test]
fn machine_const_param_is_named_in_a_guard() {
    let output = typecheck_isolated(
        r#"machine Retry<const MAX: usize = 3> {
    events {
        Fail;
    }

    state Trying { attempts: usize; }
    state Exhausted;

    on Fail: Trying => Trying when state.attempts + 1 < MAX { attempts: state.attempts + 1 }
    on Fail: Trying => Exhausted;
    on Fail: Exhausted => Exhausted reenter;
}

fn main() {
    var retry: Retry = .Trying { attempts: 0 };
    let _ = retry.step(.Fail).expect("machine step failed");
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "a const parameter named in a guard should check cleanly, got: {:?}",
        output.errors
    );
}

/// A const parameter is a fixed machine-wide value, so a body binding of the
/// same name is refused rather than silently shading it.
#[test]
fn machine_const_param_shadowing_is_refused() {
    let output = typecheck_isolated(
        r"machine Retry<const MAX: usize = 3> {
    events {
        Fail;
    }

    state Trying { attempts: usize; }

    on Fail: Trying => Trying reenter {
        let MAX = 9;
        Trying { attempts: state.attempts + MAX }
    }
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("`MAX` is a const parameter")),
        "expected the const-parameter shadowing refusal, got: {:?}",
        output.errors
    );
}

/// Negative control for the refusal above: a body binding whose name is not a
/// const parameter is ordinary and checks cleanly.
#[test]
fn machine_body_binding_beside_a_const_param_is_admitted() {
    let output = typecheck_isolated(
        r"machine Retry<const MAX: usize = 3> {
    events {
        Fail;
    }

    state Trying { attempts: usize; }

    on Fail: Trying => Trying reenter {
        let step = MAX - 2;
        Trying { attempts: state.attempts + step }
    }
}
",
    );
    assert!(
        output.errors.is_empty(),
        "a body binding that is not a const parameter should check cleanly, got: {:?}",
        output.errors
    );
}

/// No type annotation spells a const argument, so a parameter without a
/// default has no value and is refused at the declaration.
#[test]
fn machine_const_param_without_a_default_is_refused() {
    let output = typecheck_isolated(
        r"machine Retry<const MAX: usize> {
    events {
        Fail;
    }

    state Trying;

    on Fail: Trying => Trying reenter;
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("needs a default value")),
        "expected the missing-default refusal, got: {:?}",
        output.errors
    );
}

/// A transition targeting a composite by name enters its `initial` substate.
/// Without that resolution the target names no declared state and the machine
/// is refused.
#[test]
fn machine_composite_target_enters_the_initial_substate() {
    let output = typecheck_isolated(
        r#"machine Session {
    events {
        Open;
        Authed;
    }

    state Closed;

    state Live {
        initial state Authing;
        state Active;
    }

    on Open: Closed => Live;
    on Authed: Authing => Active;

    default { state }
}

fn main() {
    var session: Session = .Closed;
    let _ = session.step(.Open).expect("machine step failed");
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "targeting a composite by name should enter its initial substate, got: {:?}",
        output.errors
    );
}

/// A composite's parent rule applies from every substate. Without the D1
/// expansion, `Active` and `Draining` have no rule for `Close` and the
/// coverage check refuses the machine.
#[test]
fn machine_composite_parent_rule_covers_every_substate() {
    let output = typecheck_isolated(
        r"machine Session {
    events {
        Close;
    }

    state Closed;

    state Live {
        initial state Authing;
        state Active;
        state Draining;

        on Close: _ => Closed;
    }

    on Close: Closed => Closed reenter;
}
",
    );
    assert!(
        output.errors.is_empty(),
        "a composite parent rule should cover every substate, got: {:?}",
        output.errors
    );
}

/// A substate's own rule beats the composite's for the same event, including
/// when it is written after the composite block. Expanding the parent rule
/// onto that substate too would leave two unconditional rules for one
/// state/event pair and the machine would be refused as unreachable.
#[test]
fn machine_substate_rule_after_the_block_beats_the_parent_rule() {
    let output = typecheck_isolated(
        r"machine Session {
    events {
        Close;
    }

    state Closed;
    state Kicked;

    state Live {
        initial state Authing;
        state Draining;

        on Close: _ => Closed;
    }

    on Close: Draining => Kicked;
    on Close: Closed => Closed reenter;
    on Close: Kicked => Kicked reenter;
}
",
    );
    assert!(
        output.errors.is_empty(),
        "a substate rule written after the composite block should beat the \
         parent rule, got: {:?}",
        output.errors
    );
}

/// A guarded substate rule does not establish coverage, so the composite's
/// parent rule stays behind it as the unconditional fallback.
#[test]
fn machine_guarded_substate_rule_keeps_the_parent_rule_as_its_fallback() {
    let output = typecheck_isolated(
        r"machine Session {
    events {
        Close;
    }

    state Closed;
    state Kicked;

    state Live {
        initial state Authing { hostile: bool; }
        state Draining { hostile: bool; }

        on Close: _ => Closed;
    }

    on Close: Draining => Kicked when state.hostile;
    on Close: Closed => Closed reenter;
    on Close: Kicked => Kicked reenter;
}
",
    );
    assert!(
        output.errors.is_empty(),
        "a guarded substate rule should fall back to the parent rule, got: {:?}",
        output.errors
    );
}

/// Negative control for the fallback above: with no parent rule to fall back
/// to, the same guarded substate rule leaves the pair uncovered.
#[test]
fn machine_guarded_substate_rule_alone_is_not_coverage() {
    let output = typecheck_isolated(
        r"machine Session {
    events {
        Close;
    }

    state Closed;
    state Kicked;

    state Live {
        initial state Authing { hostile: bool; }
        state Draining { hostile: bool; }
    }

    on Close: Draining => Kicked when state.hostile;
    on Close: Authing => Closed;
    on Close: Closed => Closed reenter;
    on Close: Kicked => Kicked reenter;
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("needs an unconditional fallback")),
        "a guarded substate rule with no parent rule must leave the pair \
         uncovered, got: {:?}",
        output.errors
    );
}

/// A rule written inside the composite block with a concrete member source is
/// that member's own rule, not a parent rule to expand onto every member.
#[test]
fn machine_concrete_source_rule_inside_the_block_belongs_to_that_substate() {
    let output = typecheck_isolated(
        r#"machine Session {
    events {
        Close;
    }

    state Closed;
    state Kicked;

    state Live {
        initial state Authing;
        state Draining;

        on Close: Draining => Kicked;
        on Close: _ => Closed;
    }

    on Close: Closed => Closed reenter;
    on Close: Kicked => Kicked reenter;
}

fn main() {
    var session: Session = .Closed;
    let _ = session.step(.Close).expect("machine step failed");
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "a concrete-source rule inside the block should belong to that \
         substate alone, got: {:?}",
        output.errors
    );
}

/// Initial descent and scoped fallback are checked through nested compounds.
#[test]
fn machine_nested_composites_resolve_initial_descent() {
    let source = r"machine Deep {
        events { Go; }
        state Idle;
        state Outer {
            initial state Inner {
                initial state Waiting;
                state Done;
                on Go: _ => Idle;
            }
        }
        on Go: Idle => Outer;
        on Go: Outer.Inner.Waiting => Outer.Inner.Done when true;
    }";
    let output = typecheck_isolated(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let invalid = typecheck_isolated(&source.replace("Outer.Inner.Waiting", "Outer.Waiting"));
    assert!(
        invalid
            .errors
            .iter()
            .any(|error| error.message.contains("does not name")),
        "{:?}",
        invalid.errors
    );
}

/// A body-less transition (`on E: Src => Tgt;`) whose target is a bare
/// (non-`.`-prefixed) state name must resolve against the machine's own
/// `state` declarations and type-check cleanly. Regression for #3264: the
/// desugared body — a bare `Expr::Ident(Tgt)` checked against the
/// machine's own type — was wrongly routed through the general bare-variant
/// fallback and rejected with `E_BARE_VARIANT_EXPR`, even though
/// HEW-SPEC-2026 §3.11.3 states plainly that state names in target position
/// are not enum variants.
#[test]
fn machine_bare_transition_target_resolves_to_declared_state() {
    let output = typecheck_isolated(
        r#"machine Light {
    events {
        Go;
    }

    state Idle;
    state Running;

    on Go: Idle => Running;

    default { state }
}

fn main() {
    var light: Light = .Idle;
    light.step(.Go).expect("machine step failed");
    let _ = light.state_name();
}
"#,
    );

    assert!(
        output.errors.is_empty(),
        "bare transition target naming a declared state should type-check \
         with no diagnostic, got: {:?}",
        output.errors
    );
}

/// A fielded state is named bare inside its machine's expression bodies.
/// Outside it a bare state or event literal is refused: the fix-it is
/// contextual where the expected type selects the machine or its events, and
/// machine-qualified elsewhere.
#[test]
fn machine_bare_state_literal_outside_its_machine_is_refused() {
    let output = typecheck_isolated(
        r"machine Gauge {
    events {
        Read { value: i64; }
    }
    emits {
        Peak { value: i64; }
    }

    state Watching { peak: i64; }

    on Read: Watching => Watching when event.value > state.peak {
        emit Peak { value: event.value };
        Watching { peak: event.value }
    }
    default { state }
}

fn main() {
    let g: Gauge = Watching { peak: 0 };
    let h = Watching { peak: 1 };
    var m: Gauge = .Watching { peak: 2 };
    let _ = m.step(Read { value: 3 });
    let _ = (g, h);
}
",
    );
    let fixes: Vec<_> = output
        .errors
        .iter()
        .map(|error| {
            let fix = error
                .fixes
                .first()
                .map(|fix| fix.edits[0].new_text.as_str());
            (&error.kind, fix.unwrap_or(error.message.as_str()))
        })
        .collect();
    assert_eq!(
        fixes,
        [
            (&TypeErrorKind::BareVariantExpr, ".Watching"),
            (&TypeErrorKind::BareVariantExpr, "Gauge.Watching"),
            (&TypeErrorKind::BareVariantExpr, ".Read"),
        ],
        "{:?}",
        output.errors
    );
}

/// Negative control for the fix above: a transition target that does NOT
/// name any of the machine's declared states must still be rejected — but
/// with an "unknown state" diagnostic, not `E_BARE_VARIANT_EXPR`. Proves the
/// fix narrows the machine-state carve-out to actual state names rather than
/// silencing the checker for every bare identifier in transition-target
/// position.
#[test]
fn machine_bare_transition_target_unknown_state_is_rejected() {
    let output = typecheck_isolated(
        r#"machine Light {
    events {
        Go;
    }

    state Idle;
    state Running;

    on Go: Idle => Bogus;

    default { state }
}

fn main() {
    var light: Light = .Idle;
    light.step(.Go).expect("machine step failed");
    let _ = light.state_name();
}
"#,
    );

    assert!(
        !output.errors.is_empty(),
        "a transition target that names no declared state must be rejected"
    );
    assert!(
        output
            .errors
            .iter()
            .all(|e| e.kind != TypeErrorKind::BareVariantExpr),
        "an unknown transition target must not be reported as \
         E_BARE_VARIANT_EXPR, got: {:?}",
        output.errors
    );
}
