//! Encoding runtime transfers use the ordinary owner and Local protocols.

use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_parser::{
    ast::Item,
    module::{Module, ModuleGraph, ModulePath},
};
use hew_sir::{BoundaryDecision, SemOpKind, SemTerminator, SirLoweringStatus};
use hew_types::{module_registry::ModuleRegistry, Checker, EncodingOp, RuntimeCallFamily};

fn lower_encoding(body: &str) -> hew_sir::SemModule {
    let source = format!(
        r#"
        #[opaque] pub type Value {{}}
        extern "C" {{
            fn hew_data_array_new() -> Value;
            fn hew_data_array_push(parent: Value, consume child: Value);
            fn hew_data_free(consume value: Value);
        }}
        pub fn probe() -> i64 {{ {body} }}
    "#
    );
    let parsed = hew_parser::parse(&source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let mut imported =
        hew_parser::parse("import std.encoding.value; fn main() -> i64 { value.probe() }");
    assert!(imported.errors.is_empty(), "{:?}", imported.errors);
    let Item::Import(import) = &mut imported.program.items[0].0 else {
        panic!("encoding import fixture")
    };
    import.resolved_items = Some(parsed.program.items.clone().into());
    import.resolved_source_paths = vec![std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .unwrap()
        .join("std/encoding/value/value.hew")];
    let source_paths = import.resolved_source_paths.clone();
    let root = ModulePath::root();
    let encoding = ModulePath::new(["std", "encoding", "value"]);
    let mut graph = ModuleGraph::new(root.clone());
    graph
        .add_module(Module {
            id: encoding.clone(),
            items: parsed.program.items.into(),
            imports: vec![],
            source_paths,
            doc: None,
        })
        .unwrap();
    graph
        .add_module(Module {
            id: root.clone(),
            items: imported.program.items.clone().into(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .unwrap();
    graph.topo_order = vec![encoding, root];
    let mut program = imported.program;
    program.module_graph = Some(graph);
    // The import names the checkout's shipped source, so the checkout is the
    // std root this check is given.
    let repo_root = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .unwrap()
        .to_path_buf();
    let checked = Checker::new(ModuleRegistry::new(vec![repo_root])).check_program(&program);
    assert!(checked.errors.is_empty(), "{:?}", checked.errors);
    let hir = lower_program_host_target(&program, &checked, &ResolutionCtx);
    assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
    let lowered = hew_sir::lower_module(&hir.module, &checked);
    assert!(
        lowered
            .callable_statuses
            .iter()
            .all(|(_, status)| !matches!(status, SirLoweringStatus::Failed { .. })),
        "{:?}",
        lowered.callable_statuses
    );
    hew_sir::check_module(&lowered.module).unwrap();
    lowered.module
}

#[test]
fn insertion_transfers_both_owners_and_free_consumes_an_immutable_binding() {
    let module = lower_encoding(
        r"
            var parent = unsafe { hew_data_array_new() };
            let child = unsafe { hew_data_array_new() };
            unsafe { hew_data_array_push(parent, child); }
            let disposable = unsafe { hew_data_array_new() };
            unsafe { hew_data_free(disposable); }
            0
        ",
    );
    let main = module
        .functions
        .iter()
        .find(|function| function.name.ends_with("probe"))
        .unwrap();
    let mut transfers = Vec::new();
    for block in &main.blocks {
        if let SemTerminator::RtCall {
            family: RuntimeCallFamily::Encoding(op @ (EncodingOp::ArrayPush | EncodingOp::Free)),
            args,
            ..
        } = &block.terminator
        {
            assert!(args
                .iter()
                .all(|arg| arg.decision == BoundaryDecision::Move));
            transfers.push((*op, args.len()));
        }
    }
    assert_eq!(
        transfers,
        [(EncodingOp::ArrayPush, 2), (EncodingOp::Free, 1)]
    );
    assert!(main
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .any(|op| matches!(op.kind, SemOpKind::StoreInit { .. })));
}
