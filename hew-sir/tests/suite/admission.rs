//! Source forms admitted into SIR through existing ownership operations:
//! discarded consumed values, module constants and value clones.

use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_sir::{
    lower_module, verify_module, BindingTarget, PlaceBase, ReleaseDisposition, SemFunction,
    SemOpKind, SirLoweringStatus,
};
use hew_types::{module_registry::ModuleRegistry, Checker};

fn lower_source(source: &str) -> hew_sir::LoweredModule {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:#?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
    let facts = checker.check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "type errors: {:#?}", facts.errors);
    let hir = lower_program_host_target(&parsed.program, &facts, &ResolutionCtx);
    assert!(
        hir.diagnostics.is_empty(),
        "HIR errors: {:#?}",
        hir.diagnostics
    );
    lower_module(&hir.module, &facts)
}

fn verified_main(lowered: &hew_sir::LoweredModule) -> &SemFunction {
    assert!(
        matches!(
            lowered.statuses.iter().find(|status| status.name == "main"),
            Some(status) if matches!(status.status, SirLoweringStatus::Lowered)
        ),
        "main must lower: {:#?}",
        lowered.statuses
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "source must produce verified SIR: {:#?}",
        verify_module(&lowered.module)
    );
    lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "main")
        .expect("main has a body")
}

fn count_ops(function: &SemFunction, matches: impl Fn(&SemOpKind) -> bool) -> usize {
    function
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .filter(|op| matches(&op.kind))
        .count()
}

#[test]
fn generic_resource_release_requires_its_exact_consuming_close_instance() {
    let lowered = lower_source(
        r#"
        #[resource]
        type Wrapper<T> { payload: T; }
        impl<T> Wrapper<T> { fn close(consume self) {} }
        fn main() {
            let number = Wrapper<i64> { payload: 7 };
            let text = Wrapper<string> { payload: "owned" };
        }
        "#,
    );
    verified_main(&lowered);
    let resources: Vec<_> = lowered
        .module
        .resources
        .iter()
        .filter_map(|(ty, release)| match release {
            hew_sir::ResourceRelease::RecordClose { close, .. } => Some((ty.clone(), *close)),
            _ => None,
        })
        .collect();
    assert_eq!(resources.len(), 2);
    let module = hew_sir::check_module(&lowered.module).expect("generic close bodies verify");
    for (ty, close) in &resources {
        let function = lowered
            .module
            .functions
            .iter()
            .find(|function| function.callable == *close)
            .expect("the exact generic close has a body");
        let receiver = &function.params[0];
        assert_eq!(&receiver.ty, ty);
        let BindingTarget::Place(seat) = function.bindings[0].target else {
            panic!("the consuming receiver lives in a local place");
        };
        let lifetimes = module.function(*close).unwrap().place_lifetimes();
        for source in [PlaceBase::Value(receiver.value), PlaceBase::Place(seat)] {
            assert_eq!(
                lifetimes.release_disposition(source),
                ReleaseDisposition::Members,
                "the receiver of the exact close instance for {ty:?} releases its members"
            );
        }
    }
    for mutation in 0..3 {
        let mut module = lowered.module.clone();
        match mutation {
            0 => {
                module.resources.remove(&resources[0].0);
            }
            1 => {
                let hew_sir::ResourceRelease::RecordClose { close, .. } =
                    module.resources.get_mut(&resources[0].0).unwrap()
                else {
                    unreachable!()
                };
                *close = resources[1].1;
            }
            _ => {
                let close = resources[0].1;
                module.callables[close.0 as usize].signature.params[0].passing =
                    hew_sir::SemParamPassing::Borrow;
            }
        }
        assert!(verify_module(&module).iter().any(|diagnostic| matches!(
            diagnostic.kind,
            hew_sir::SirDiagnosticKind::InvalidResourceType { .. }
        )));
    }
}

#[test]
fn opaque_close_must_discharge_the_receiver_on_normal_and_fault_exits() {
    for (body, discharges) in [
        ("unsafe { hew_proto_msg_free(self) };", true),
        (
            "unsafe { hew_proto_msg_free(self) }; let _fresh = unsafe { hew_proto_msg_new() };",
            true,
        ),
        (
            "let fresh = unsafe { hew_proto_msg_new() }; unsafe { hew_proto_msg_free(fresh) };",
            false,
        ),
        (
            "let free_it = true; if free_it { unsafe { hew_proto_msg_free(self) }; }",
            false,
        ),
        (
            "let owned = self; let first = true;
             if first { unsafe { hew_proto_msg_free(owned) }; }
             else { unsafe { hew_proto_msg_free(owned) }; }",
            true,
        ),
        (
            "let safe = true; if safe { panic(\"fault first\"); }
             unsafe { hew_proto_msg_free(self) };",
            false,
        ),
        (
            "unsafe { hew_proto_msg_free(self) }; panic(\"fault after\");",
            true,
        ),
        (
            "let _guard = { let moved = Guard { id: 7 }; moved };
             unsafe { hew_proto_msg_free(self) };",
            true,
        ),
        ("let _wrapped = (self, 1);", false),
        ("let _wrapped = [self];", false),
        ("let _wrapped: Option<Handle> = .Some(self);", false),
        (
            "let _dropper = move || { unsafe { hew_proto_msg_free(self) }; };",
            false,
        ),
        (
            "let pair = (self, 1); let (owned, _) = pair;
             unsafe { hew_proto_msg_free(owned) };",
            true,
        ),
        (
            "let _empty: Option<Handle> = .None; unsafe { hew_proto_msg_free(self) };",
            true,
        ),
    ] {
        let lowered = lower_source(&format!(
            r#"
            extern "C" {{
                fn hew_proto_msg_new() -> Handle;
                fn hew_proto_msg_free(consume handle: Handle);
            }}
            #[resource]
            #[opaque]
            type Handle {{}}
            #[resource]
            type Guard {{ id: i64; }}
            impl Guard {{ fn close(consume self) {{}} }}
            impl Handle {{ fn close(consume self) {{ {body} }} }}
            fn main() {{ let _handle = unsafe {{ hew_proto_msg_new() }}; }}
            "#,
        ));
        let diagnostics = verify_module(&lowered.module);
        if discharges {
            assert!(diagnostics.is_empty(), "{body}: {diagnostics:?}");
        } else {
            assert!(
                diagnostics.iter().any(|diagnostic| matches!(
                    &diagnostic.kind,
                    hew_sir::SirDiagnosticKind::InvalidOperation { reason, .. }
                        if reason.contains("opaque close cleanup")
                )),
                "{body}: {diagnostics:?}"
            );
        }
    }
}

#[test]
fn a_discarded_consumed_value_is_released_where_it_is_dropped() {
    let lowered = lower_source(
        r#"
        fn make() -> string {
            "made"
        }

        fn main() {
            let _ = make();
        }
        "#,
    );
    let main = verified_main(&lowered);
    assert_eq!(
        count_ops(main, |kind| matches!(kind, SemOpKind::DestroyValue { .. })),
        1,
        "the discarded string is destroyed exactly once"
    );
}

#[test]
fn a_module_constant_reads_as_its_folded_literal() {
    let lowered = lower_source(
        r"
        const LIMIT: i64 = 5;

        fn main() -> i64 {
            LIMIT
        }
        ",
    );
    let main = verified_main(&lowered);
    assert_eq!(
        count_ops(main, |kind| matches!(kind, SemOpKind::ConstInteger(5))),
        1
    );
}

#[test]
fn record_and_vector_clones_are_semantic_copies() {
    let lowered = lower_source(
        r#"type Point {
    x: i64;
    name: string;
}

fn keep(point: Point) {}

fn keep_all(values: Vec<i64>) {}

fn main() {
    let point = Point { x: 1, name: "n" };
    let copy = point.clone();
    var values: Vec<i64> = Vec.new();
    let snapshot = values.clone();
    keep(point);
    keep(copy);
    keep_all(values);
    keep_all(snapshot);
}
"#,
    );
    let main = verified_main(&lowered);
    assert_eq!(
        count_ops(main, |kind| matches!(kind, SemOpKind::CopyValue { .. })),
        2
    );
}
