use hew_hir::{lower_program, HirDiagnosticKind, HirItem, ResolutionCtx, TargetArch};
use hew_parser::{
    ast::Program,
    module::{Module, ModuleGraph, ModulePath},
};
use hew_types::{module_registry::ModuleRegistry, Checker};

fn check_and_lower(source: &str) -> hew_hir::LowerOutput {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:#?}",
        parsed.errors
    );
    let checked = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);
    assert!(
        checked.errors.is_empty(),
        "type errors: {:#?}",
        checked.errors
    );
    lower_program(
        &parsed.program,
        &checked,
        &ResolutionCtx,
        TargetArch::host(),
    )
}

#[test]
fn source_and_child_artifacts_carry_checker_declaration_ids() {
    let output = check_and_lower(
        r#"type Holder<T> {
    value: T;
}

impl Holder<i64> {
    fn get(self) -> i64 {
        self.value
    }
}

extern "C" {
    fn raw_identity(value: i64) -> i64;
}

actor Counter {
    init() {}
    receive fn ping() {}
    fn status() -> i64 {
        0
    }
}

supervisor App {
    child counter: Counter;
}

machine Toggle {
    events {
        Flip;
    }
    state Off;
    state On;
    on Flip: Off => .On;
    on Flip: On => .Off;
}

fn ordinary<T>(value: T) -> T {
    value
}
"#,
    );
    assert!(
        output.diagnostics.is_empty(),
        "HIR diagnostics: {:#?}",
        output.diagnostics
    );

    let mut saw_impl = false;
    for item in &output.module.items {
        match item {
            HirItem::Function(function) if function.name == "ordinary" => {
                assert_eq!(output.module.defs.path(function.declaration), "ordinary");
            }
            HirItem::ExternFn(function) if function.name == "raw_identity" => {
                assert_eq!(
                    output.module.defs.path(function.declaration),
                    "raw_identity"
                );
            }
            HirItem::TypeDecl(declaration) if declaration.name == "Holder" => {
                assert_eq!(output.module.defs.path(declaration.declaration), "Holder");
            }
            HirItem::Impl(implementation) if implementation.self_type_name == "Holder" => {
                saw_impl = true;
                let method = implementation.method_ids[0]
                    .as_ref()
                    .expect("language-declared impl method has an exact DefId");
                assert!(output
                    .module
                    .defs
                    .path(*method)
                    .contains("::<impl inherent for Holder<i64>>::get"));
            }
            HirItem::Actor(actor) if actor.name == "Counter" => {
                assert_eq!(output.module.defs.path(actor.declaration), "Counter");
                assert_eq!(
                    output
                        .module
                        .defs
                        .path(actor.init.as_ref().unwrap().declaration),
                    "Counter::<init>"
                );
                assert_eq!(
                    output
                        .module
                        .defs
                        .path(actor.receive_handlers[0].declaration),
                    "Counter::ping"
                );
                assert_eq!(
                    output.module.defs.path(actor.methods[0].declaration),
                    "Counter::status"
                );
            }
            HirItem::Supervisor(supervisor) if supervisor.name == "App" => {
                assert_eq!(output.module.defs.path(supervisor.declaration), "App");
                assert_eq!(
                    output.module.defs.path(supervisor.bootstrap_declaration),
                    "App::<bootstrap>"
                );
            }
            _ => {}
        }
    }
    assert!(saw_impl, "impl metadata must survive lowering");
}

#[test]
fn desynchronised_identity_emits_no_source_artifact() {
    let parsed = hew_parser::parse("fn stable() {}");
    assert!(parsed.errors.is_empty());
    let checked = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);

    let mut desynchronised = parsed.program.clone();
    desynchronised.items[0].1 = 1000..1010;
    let desynchronised_output = lower_program(
        &desynchronised,
        &checked,
        &ResolutionCtx,
        TargetArch::host(),
    );
    assert!(!desynchronised_output
        .module
        .items
        .iter()
        .any(|item| matches!(item, HirItem::Function(function) if function.name == "stable")));
    assert!(desynchronised_output
        .diagnostics
        .iter()
        .any(|diagnostic| matches!(
            diagnostic.kind,
            HirDiagnosticKind::CheckerBoundaryViolation { .. }
        )));
}

/// A directory module assembles its peer files, so a peer's declarations
/// publish under the ASSEMBLING module - the spelling the checker keys them by
/// and the one a caller writes (`pkg.peer_value()`). The peer file keeps its
/// own identity as the occurrence axis, which is what lets two peers with
/// items at equal spans stay distinguishable, but that identity is not a
/// namespace of its own.
#[test]
fn directory_peer_declarations_publish_under_the_assembling_module() {
    let parsed = hew_parser::parse("pub fn peer_value() -> i64 { 7 }");
    assert!(parsed.errors.is_empty());
    let root = ModulePath::root();
    let package = ModulePath::new(["pkg"]);
    let primary = std::path::PathBuf::from("/nonexistent/pkg/pkg.hew");
    let peer = std::path::PathBuf::from("/nonexistent/pkg/peer.hew");
    let mut graph = ModuleGraph::new(root.clone());
    graph
        .add_module(Module {
            id: package.clone(),
            items: parsed.program.items.into(),
            imports: Vec::new(),
            source_paths: vec![primary, peer.clone()],
            doc: None,
        })
        .unwrap();
    graph
        .add_module(Module {
            id: root.clone(),
            items: Vec::new().into(),
            imports: Vec::new(),
            source_paths: Vec::new(),
            doc: None,
        })
        .unwrap();
    graph.topo_order = vec![package, root];
    graph.item_sources.insert("pkg".to_string(), vec![peer]);
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: Some(graph),
        items: Vec::new(),
        module_doc: None,
    };

    let checked = Checker::new(ModuleRegistry::new(vec![])).check_program(&program);
    assert!(
        checked.errors.is_empty(),
        "type errors: {:#?}",
        checked.errors
    );
    let output = lower_program(&program, &checked, &ResolutionCtx, TargetArch::host());
    assert!(
        output.diagnostics.is_empty(),
        "HIR diagnostics: {:#?}",
        output.diagnostics
    );
    let function = output
        .module
        .items
        .iter()
        .find_map(|item| match item {
            HirItem::Function(function) if function.name.ends_with("peer_value") => Some(function),
            _ => None,
        })
        .expect("peer function lowers");
    assert_eq!(
        output.module.defs.path(function.declaration),
        "pkg.peer_value"
    );
    assert_eq!(
        checked
            .defs
            .lookup_path("pkg.peer_value")
            .expect("the assembled spelling resolves"),
        function.declaration,
        "HIR carries the identity the checker published, not a re-render"
    );
}
