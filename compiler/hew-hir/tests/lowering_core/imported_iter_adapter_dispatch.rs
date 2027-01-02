//! Imported `std::iter` adapters must retain their exact `Iterator::next`
//! impl registrations. The checker selects a body for a concrete cursor and
//! HIR projects that declaration to its emitted symbol.

use crate::support;
use hew_hir::dispatch::build_direct_call_symbol_index;
use hew_parser::{
    ast::{Item, Program},
    module::{Module, ModuleGraph, ModulePath},
};
use hew_types::{
    type_facts::SelectedTraitMethod, BuiltinType, NominalId, ResolvedTy, TypeCheckOutput, TypeHead,
};

const ADAPTERS: &[&str] = &["Map", "Filter", "Take", "Skip"];

fn std_iter_output(root_body: &str) -> (TypeCheckOutput, hew_hir::LowerOutput) {
    let iter = support::checker_pipeline::parse_source(include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../std/iter.hew"
    )));
    let iter_items: Vec<_> = iter
        .program
        .items
        .iter()
        .filter(|(item, _)| !matches!(item, Item::Import(_)))
        .cloned()
        .collect();
    let mut root =
        support::checker_pipeline::parse_source(&format!("import std.iter;\n{root_body}"));
    for (item, _) in &mut root.program.items {
        if let Item::Import(import) = item {
            import.resolved_items = Some(iter_items.clone().into());
        }
    }

    let iter_id = ModulePath::new(["std", "iter"]);
    let root_id = ModulePath::root();
    let mut graph = ModuleGraph::new(root_id.clone());
    graph
        .add_module(Module {
            id: iter_id.clone(),
            items: iter_items.into(),
            imports: Vec::new(),
            source_paths: Vec::new(),
            doc: None,
        })
        .expect("add std.iter module");
    graph
        .add_module(Module {
            id: root_id.clone(),
            items: root.program.items.clone().into(),
            imports: Vec::new(),
            source_paths: Vec::new(),
            doc: None,
        })
        .expect("add root module");
    graph.topo_order = vec![iter_id, root_id];
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: root.program.items,
        module_graph: Some(graph),
        ..root.program
    };
    let mut checker =
        hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(vec![]));
    let output = checker.check_program(&program);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let lowered = hew_hir::lower_program_host_target(&program, &output, &hew_hir::ResolutionCtx);
    assert!(lowered.diagnostics.is_empty(), "{:?}", lowered.diagnostics);
    (output, lowered)
}

fn named_receiver(output: &TypeCheckOutput, path: &str, args: Vec<ResolvedTy>) -> ResolvedTy {
    let nominal = NominalId::of_declaration(output.defs.lookup_path(path).expect("receiver type"));
    ResolvedTy::named_head(TypeHead::of_declaration(&output.defs, nominal), args)
}

fn selected_next(output: &TypeCheckOutput, receiver: &ResolvedTy) -> SelectedTraitMethod {
    let iterator = output
        .defs
        .lookup_path("std.builtins.Iterator")
        .expect("Iterator trait");
    let next = output
        .defs
        .lookup_path("std.builtins.Iterator::next")
        .expect("Iterator::next slot");
    output
        .type_fact_context
        .select_trait_method(iterator, next, receiver, &[])
        .unwrap_or_else(|| panic!("expected Iterator::next implementation for {receiver:?}"))
}

fn vec_iter() -> ResolvedTy {
    ResolvedTy::named_builtin(BuiltinType::VecIter, vec![ResolvedTy::I64])
}

#[test]
fn imported_iter_adapter_next_impls_are_registered_by_exact_owner() {
    let (checked, lowered) = std_iter_output("fn main() -> i64 { 0 }");
    let symbols = build_direct_call_symbol_index(&lowered.module.items);
    for adapter in ADAPTERS {
        let path = format!("std.iter.{adapter}");
        let mut args = vec![vec_iter(), ResolvedTy::I64];
        if *adapter == "Map" {
            args.push(ResolvedTy::Bool);
        }
        let receiver = named_receiver(&checked, &path, args.clone());
        let selected = selected_next(&checked, &receiver);
        assert_eq!(selected.impl_arguments, args);
        assert_eq!(symbols[&selected.declaration], format!("{path}::next"));
    }
}

#[test]
fn compiler_iterator_impls_retain_their_typed_receiver_identities() {
    let (checked, lowered) = std_iter_output("fn main() -> i64 { 0 }");
    let symbols = build_direct_call_symbol_index(&lowered.module.items);
    for (receiver, owner, args) in [
        (vec_iter(), "VecIter", vec![ResolvedTy::I64]),
        (
            named_receiver(&checked, "std.builtins.HashSetIter", vec![ResolvedTy::I64]),
            "HashSetIter",
            vec![ResolvedTy::I64],
        ),
        (
            ResolvedTy::named_builtin(
                BuiltinType::HashMapIter,
                vec![ResolvedTy::I64, ResolvedTy::Bool],
            ),
            "HashMapIter",
            vec![ResolvedTy::I64, ResolvedTy::Bool],
        ),
        (
            ResolvedTy::Generator {
                yields: Box::new(ResolvedTy::I64),
                returns: Box::new(ResolvedTy::Unit),
                producers: Vec::new(),
            },
            "Generator",
            vec![ResolvedTy::I64, ResolvedTy::Unit],
        ),
    ] {
        let selection = selected_next(&checked, &receiver);
        assert_eq!(selection.impl_arguments, args);
        assert!(symbols[&selection.declaration].ends_with(&format!("{owner}::next")));
    }
}

#[test]
fn user_hashmap_iter_shadow_cannot_capture_the_std_cursor_impl() {
    let (checked, lowered) = std_iter_output(
        r"type HashMapIter<T> {
    value: Option<T>;
}

impl<T> Iterator for HashMapIter<T> {
    type Item = T;
    fn next(var self) -> Option<T> {
        .None
    }
}

fn main() -> i64 {
    0
}
",
    );
    let symbols = build_direct_call_symbol_index(&lowered.module.items);
    let std_cursor = ResolvedTy::named_builtin(
        BuiltinType::HashMapIter,
        vec![ResolvedTy::I64, ResolvedTy::Bool],
    );
    let user_cursor = named_receiver(&checked, "HashMapIter", vec![ResolvedTy::I64]);
    let builtin = selected_next(&checked, &std_cursor);
    let user = selected_next(&checked, &user_cursor);

    assert_ne!(builtin.declaration, user.declaration);
    assert_ne!(symbols[&builtin.declaration], symbols[&user.declaration]);
}

#[test]
fn user_map_shadow_does_not_capture_imported_iter_map_dispatch() {
    let (checked, lowered) = std_iter_output(
        r"type Map<T> {
    value: Option<T>;
}

impl<T> Iterator for Map<T> {
    type Item = T;
    fn next(var self) -> Option<T> {
        .None
    }
}

fn main() -> i64 {
    0
}
",
    );
    let symbols = build_direct_call_symbol_index(&lowered.module.items);
    let std_map = named_receiver(
        &checked,
        "std.iter.Map",
        vec![vec_iter(), ResolvedTy::I64, ResolvedTy::Bool],
    );
    let local_map = named_receiver(&checked, "Map", vec![ResolvedTy::I64]);
    let imported = selected_next(&checked, &std_map);
    let local = selected_next(&checked, &local_map);

    assert_ne!(imported.declaration, local.declaration);
    assert_ne!(symbols[&imported.declaration], symbols[&local.declaration]);
}
