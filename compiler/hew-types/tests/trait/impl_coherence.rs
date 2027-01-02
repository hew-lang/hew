use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::path::PathBuf;

use hew_parser::ast::{Item, Program, Span, Spanned};
use hew_parser::module::{Module, ModuleGraph, ModulePath};
use hew_types::error::{TypeError, TypeErrorKind};
use hew_types::{DeclarationKind, DeclarationOccurrence, TypeCheckOutput};

use crate::common;

fn assert_clean(source: &str) -> TypeCheckOutput {
    let output = common::typecheck_isolated(source);
    assert!(output.errors.is_empty(), "{source}\n{:#?}", output.errors);
    output
}

fn only_error(output: &TypeCheckOutput) -> &TypeError {
    assert_eq!(output.errors.len(), 1, "{:#?}", output.errors);
    let error = &output.errors[0];
    assert!(
        !error.message.contains("internal compiler error"),
        "{error:?}"
    );
    error
}

fn impl_spans(program: &Program) -> Vec<Span> {
    program
        .items
        .iter()
        .filter(|(item, _)| matches!(item, Item::Impl(_)))
        .map(|(_, span)| span.clone())
        .collect()
}

fn assert_conflict(source: &str) {
    let (program, output) = common::parse_and_typecheck_isolated(source);
    let spans = impl_spans(&program);
    assert_eq!(spans.len(), 2);
    let error = only_error(&output);
    assert!(
        matches!(error.kind, TypeErrorKind::ConflictingTraitImpl { .. }),
        "{error:?}"
    );
    assert_eq!(error.span, spans[1]);
    assert_eq!(
        error.notes,
        vec![(
            spans[0].clone(),
            "previous implementation here".to_string(),
            None
        )]
    );
}

#[test]
fn identical_duplicate_impls_are_rejected() {
    assert_conflict(
        "type R {}\n\
         impl Display for R { fn fmt(self) -> string { \"r\" } }\n\
         impl Display for R { fn fmt(self) -> string { \"r\" } }\n\
         fn main() {}",
    );
}

#[test]
fn explicit_display_impls_override_prelude_without_losing_identity() {
    for receiver in ["string", "NodeId", "Location"] {
        let (program, output) = common::parse_and_typecheck_isolated(&format!(
            "impl Display for {receiver} {{ fn fmt(self) -> string {{ \"override\" }} }}\n\
             fn accepts_display<T: Display>(value: T) {{}}\n\
             fn check(value: {receiver}) {{ accepts_display(value); println(f\"{{value}}\"); }}"
        ));
        assert!(output.errors.is_empty(), "{receiver}: {:#?}", output.errors);
        let Item::Impl(block) = &program.items[0].0 else {
            panic!("fixture has an impl");
        };
        let occurrence = DeclarationOccurrence::new(
            output.defs.root_module(),
            &block.methods[0].fn_span,
            DeclarationKind::ImplMethod,
            0,
        );
        assert!(
            output.defs.declaration(occurrence).is_some(),
            "{receiver} override must own its exact method occurrence"
        );
    }
}

#[test]
fn a_prelude_override_does_not_allow_a_second_source_impl() {
    for receiver in ["string", "NodeId", "Location"] {
        assert_conflict(&format!(
            "impl Display for {receiver} {{ fn fmt(self) -> string {{ \"first\" }} }}\n\
             impl Display for {receiver} {{ fn fmt(self) -> string {{ \"second\" }} }}\n\
             fn main() {{}}"
        ));
    }
}

#[test]
fn imported_prelude_revisits_keep_the_override_provenance() {
    let source = "import std.builtins;\n\
                  impl Display for string { fn fmt(self) -> string { \"override\" } }\n\
                  fn main() { println(f\"{\"value\"}\"); builtins.to_string(1); }";
    let output = common::typecheck(source);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let start = source.find("builtins.to_string(1)").unwrap();
    let site =
        hew_types::check::SpanKey::in_module(&(start..start + "builtins.to_string(1)".len()), 0);
    assert!(
        matches!(
            output.method_call_rewrites.get(&site),
            Some(hew_types::MethodCallRewrite::RewriteModuleQualifiedToFunction {
                target: hew_types::check::CallTarget::Builtin { endpoint }, ..
            }) if endpoint == "to_string"
        ),
        "{:?}",
        output.method_call_rewrites.get(&site)
    );
}

#[test]
fn imported_builtin_endpoint_does_not_replace_a_source_shadow() {
    let source = "import std.builtins;\n\
                  fn to_string(value: i64) -> string { \"source\" }\n\
                  fn main() { to_string(1); }";
    let output = common::typecheck(source);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let start = source.rfind("to_string(1)").unwrap();
    let site = hew_types::check::SpanKey::in_module(&(start..start + "to_string(1)".len()), 0);
    assert!(matches!(
        output.direct_call_targets.get(&site),
        Some(hew_types::check::CallTarget::User(declaration))
            if output.defs.module(*declaration) == output.defs.root_module()
    ));
}

#[test]
fn canonical_io_lazy_registration_completes_impl_identities() {
    let module_id = ModulePath::new(["std", "io"]);
    let root_id = ModulePath::root();
    let source = "extern \"C\" { fn hew_stdin_read_line() -> bytes; }\n\
                  pub fn read() -> bytes { unsafe { hew_stdin_read_line() } }";
    let mut graph = ModuleGraph::new(root_id.clone());
    graph
        .add_module(Module {
            id: module_id.clone(),
            items: common::parse_program(source).items.into(),
            imports: vec![],
            source_paths: vec![common::repo_root().join("std/io.hew")],
            doc: None,
        })
        .expect("canonical io fixture");
    graph.topo_order = vec![module_id, root_id];
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: vec![],
        module_graph: Some(graph),
        module_doc: None,
    };
    let output = common::isolated_checker().check_program(&program);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let module = output
        .defs
        .module_for_path("std.io")
        .expect("canonical io identity");
    let embedded = common::parse_program(include_str!("../../../../std/io.hew"));
    // The receiver impls (`impl bytes`) register lazily; io's own types and
    // their trait impls register when a program imports the module.
    let receiver_impls = |(item, _): &&(Item, Span)| matches!(item, Item::Impl(block) if block.trait_bound.is_none());
    let spans: Vec<Span> = embedded
        .items
        .iter()
        .filter(receiver_impls)
        .map(|(_, span)| span.clone())
        .collect();
    assert!(!spans.is_empty(), "io supplies embedded receiver impls");
    for span in spans {
        let occurrence =
            DeclarationOccurrence::new(Some(module), &span, DeclarationKind::ImplBlock, 0);
        assert!(
            output.defs.declaration(occurrence).is_some(),
            "lazy io registration must inventory its actual source impl"
        );
    }
    for (item, _) in embedded.items.iter().filter(receiver_impls) {
        let Item::Impl(block) = item else { continue };
        for method in &block.methods {
            let occurrence = DeclarationOccurrence::new(
                Some(module),
                &method.fn_span,
                DeclarationKind::ImplMethod,
                0,
            );
            assert!(
                output.defs.declaration(occurrence).is_some(),
                "lazy io method must keep its exact source identity"
            );
        }
    }
}

#[test]
fn same_head_with_different_bodies_is_rejected_for_nominal_and_builtin_receivers() {
    for receiver in ["R", "i64", "Vec<i64>"] {
        assert_conflict(&format!(
            "trait Label {{ fn label(self) -> i64; }}\n\
             type R {{}}\n\
             impl Label for {receiver} {{ fn label(self) -> i64 {{ 1 }} }}\n\
             impl Label for {receiver} {{ fn label(self) -> i64 {{ 2 }} }}\n\
             fn main() {{}}"
        ));
    }
}

#[test]
fn empty_and_associated_type_only_impls_are_rejected() {
    for receiver in ["R", "Vec<i64>"] {
        for (trait_body, first, second) in [
            ("", "", ""),
            (
                "type Output;",
                "type Output = i64;",
                "type Output = string;",
            ),
        ] {
            assert_conflict(&format!(
                "trait Label {{ {trait_body} }}\n\
                 type R {{}}\n\
                 impl Label for {receiver} {{ {first} }}\n\
                 impl Label for {receiver} {{ {second} }}\n\
                 fn main() {{}}"
            ));
        }
    }
}

#[test]
fn alpha_renamed_impl_binders_conflict_positionally() {
    for second_binders in [("T", "U"), ("X", "Y")] {
        let (left, right) = second_binders;
        assert_conflict(&format!(
            "trait Label<A> {{ fn label(self) -> i64; }}\n\
             type Pair<A, B> {{ a: A; b: B; }}\n\
             impl<T, U> Label<U> for Pair<T, U> {{ fn label(self) -> i64 {{ 1 }} }}\n\
             impl<{left}, {right}> Label<{right}> for Pair<{left}, {right}> {{ fn label(self) -> i64 {{ 2 }} }}\n\
             fn main() {{}}"
        ));
    }
}

#[test]
fn duplicate_methods_have_normal_definition_diagnostics() {
    for source in [
        "type R {} impl R { fn f(self) -> i64 { 1 } fn f(self) -> i64 { 2 } }",
        "type R {} impl R { fn f(self) -> i64 { 1 } } impl R { fn f(self) -> i64 { 2 } }",
        "type R {} impl Display for R { fn fmt(self) -> string { \"a\" } fn fmt(self) -> string { \"b\" } }",
        "type Box<T> { value: T; } impl<T> Box<T> { fn f(self) -> i64 { 1 } } impl<U> Box<U> { fn f(self) -> i64 { 2 } }",
    ] {
        let (program, output) = common::parse_and_typecheck_isolated(source);
        let methods: Vec<_> = program.items.iter().filter_map(|(item, _)| {
            let Item::Impl(block) = item else { return None };
            Some(block.methods.iter().map(|method| method.fn_span.clone()))
        }).flatten().collect();
        let error = only_error(&output);
        assert_eq!(error.kind, TypeErrorKind::DuplicateDefinition);
        assert_eq!(error.span, methods[1]);
        assert_eq!(error.notes, vec![(methods[0].clone(), "previous definition here".to_string(), None)]);
    }
}

#[test]
fn distinct_receiver_trait_and_trait_argument_heads_remain_valid() {
    assert_clean(
        "trait Label { fn label(self) -> i64; }\n\
         trait Other { fn label(self) -> i64; }\n\
         type R {} type S {}\n\
         impl Label for R { fn label(self) -> i64 { 1 } }\n\
         impl Label for S { fn label(self) -> i64 { 2 } }\n\
         impl Other for R { fn label(self) -> i64 { 3 } }\n\
         impl R { fn label(self) -> i64 { 4 } }\n\
         impl From<i64> for R { fn from(value: i64) -> R { R {} } }\n\
         impl From<string> for R { fn from(value: string) -> R { R {} } }\n\
         fn main() {}",
    );
    assert_conflict(
        "trait Label<A> { fn label(self) -> i64; }\n\
         type Pair<A, B> { a: A; b: B; }\n\
         impl<T, U> Label<T> for Pair<T, U> { fn label(self) -> i64 { 1 } }\n\
         impl<X, Y> Label<Y> for Pair<X, Y> { fn label(self) -> i64 { 2 } }\n\
         fn main() {}",
    );
}

#[test]
fn disjoint_inherent_methods_remain_valid_and_overlapping_trait_heads_conflict() {
    assert_clean(
        "trait Label { fn label(self) -> i64; }\n\
         type Box<T> { value: T; }\n\
         impl<T> Label for Box<T> { fn label(self) -> i64 { 1 } }\n\
         impl<T> Box<T> { fn first(self) -> i64 { 3 } }\n\
         impl<U> Box<U> { fn second(self) -> i64 { 4 } }\n\
         fn main() {\n\
             println(Box { value: 1 }.label());\n\
             println(Box { value: \"text\" }.label());\n\
         }",
    );
    assert_conflict(
        "trait Label { fn label(self) -> i64; }\n\
         type Box<T> { value: T; }\n\
         impl<T> Label for Box<T> { fn label(self) -> i64 { 1 } }\n\
         impl Label for Box<i64> { fn label(self) -> i64 { 2 } }\n\
         fn main() {}",
    );
}

fn resolve_imports(program: &mut Program, resolved: &HashMap<String, Vec<Spanned<Item>>>) {
    for (item, _) in &mut program.items {
        let Item::Import(import) = item else { continue };
        let name = import.path.to_string();
        let items = resolved
            .get(&name)
            .expect("fixture import is topologically available");
        let path = PathBuf::from(format!("impl-coherence/{name}.hew"));
        import.resolved_items = Some(items.clone().into());
        import.resolved_item_source_paths = vec![path.clone(); items.len()];
        import.resolved_source_paths = vec![path];
    }
}

fn module_program(root_source: &str, sources: &[(&str, &str)]) -> Program {
    let root_id = ModulePath::root();
    let mut graph = ModuleGraph::new(root_id.clone());
    let mut resolved = HashMap::default();
    for &(name, source) in sources {
        let mut program = common::parse_program(source);
        resolve_imports(&mut program, &resolved);
        let id = ModulePath::new([name]);
        let path = PathBuf::from(format!("impl-coherence/{name}.hew"));
        graph
            .item_sources
            .insert(name.to_string(), vec![path.clone(); program.items.len()]);
        resolved.insert(name.to_string(), program.items.clone());
        graph
            .add_module(Module {
                id: id.clone(),
                items: program.items.into(),
                imports: vec![],
                source_paths: vec![path],
                doc: None,
            })
            .expect("fixture module");
        graph.topo_order.push(id);
    }
    graph
        .add_module(Module {
            id: root_id.clone(),
            items: vec![].into(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .expect("fixture root");
    graph.topo_order.push(root_id);
    let mut root = common::parse_program(root_source);
    resolve_imports(&mut root, &resolved);
    root.module_graph = Some(graph);
    root
}

#[test]
fn cross_module_conflict_preserves_both_source_locations() {
    let implementation =
        "import common;\nimpl Display for common.R { fn fmt(self) -> string { \"r\" } }";
    let span = impl_spans(&common::parse_program(implementation))[0].clone();
    let program = module_program(
        "import left; import right; fn main() {}",
        &[
            ("common", "pub type R {}"),
            ("left", implementation),
            ("right", implementation),
        ],
    );
    let output = common::isolated_checker().check_program(&program);
    let error = only_error(&output);
    assert!(matches!(
        error.kind,
        TypeErrorKind::ConflictingTraitImpl { .. }
    ));
    assert_eq!(error.span, span);
    assert!(error
        .source_module
        .as_deref()
        .is_some_and(|path| path.ends_with("right.hew")));
    assert_eq!(error.notes.len(), 1);
    assert_eq!(error.notes[0].0, span);
    assert_eq!(error.notes[0].1, "previous implementation here");
    assert!(error.notes[0]
        .2
        .as_deref()
        .is_some_and(|path| path.ends_with("left.hew")));
}

#[test]
fn repeated_registration_of_one_physical_impl_is_idempotent() {
    let program = module_program(
        "import lib as first; import lib as second;\n\
         fn main() { let a = first.R {}; let b = second.R {}; println(f\"{a}\"); println(f\"{b}\"); }",
        &[("lib", "pub type R {} impl Display for R { fn fmt(self) -> string { \"r\" } }")],
    );
    let output = common::isolated_checker().check_program(&program);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let declarations: HashSet<_> = output
        .fn_sigs
        .iter()
        .filter(|(declaration, signature)| {
            signature.impl_method.is_some()
                && output.defs.module(**declaration) == output.defs.module_for_path("lib")
        })
        .map(|(declaration, _)| declaration)
        .collect();
    assert_eq!(declarations.len(), 1);
}

#[test]
fn same_named_traits_from_distinct_modules_remain_distinct() {
    let program = module_program(
        "import left; import right;\n\
         type R {}\n\
         impl left.Label for R { fn label(self) -> i64 { 1 } }\n\
         impl right.Label for R { fn label(self) -> i64 { 2 } }\n\
         fn main() {}",
        &[
            ("left", "pub trait Label { fn label(self) -> i64; }"),
            ("right", "pub trait Label { fn label(self) -> i64; }"),
        ],
    );
    let output = common::isolated_checker().check_program(&program);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

fn assert_shifted_receiver_identities(
    output: &TypeCheckOutput,
    leaf: &str,
    items: &[Spanned<Item>],
    embedded_source: &str,
) {
    let module_path = format!("std.{leaf}");
    let module = output
        .defs
        .module_for_path(&module_path)
        .expect("canonical stdlib module identity");
    let impl_spans: Vec<Span> = items
        .iter()
        .filter_map(|(item, span)| matches!(item, Item::Impl(_)).then_some(span.clone()))
        .collect();
    assert!(!impl_spans.is_empty(), "{module_path} must declare impls");
    for span in &impl_spans {
        let occurrence =
            DeclarationOccurrence::new(Some(module), span, DeclarationKind::ImplBlock, 0);
        assert!(
            output.defs.declaration(occurrence).is_some(),
            "{module_path} shifted impl span {span:?} must be recorded as canonical identity"
        );
    }
    for (item, _) in items {
        let Item::Impl(block) = item else { continue };
        for method in &block.methods {
            let occurrence = DeclarationOccurrence::new(
                Some(module),
                &method.fn_span,
                DeclarationKind::ImplMethod,
                0,
            );
            assert!(
                output.defs.declaration(occurrence).is_some(),
                "{module_path} shifted impl method `{}` must keep its canonical identity",
                method.name
            );
        }
    }
    let embedded = common::parse_program(embedded_source);
    for (item, span) in &embedded.items {
        if matches!(item, Item::Impl(_)) && !impl_spans.contains(span) {
            let stale =
                DeclarationOccurrence::new(Some(module), span, DeclarationKind::ImplBlock, 0);
            assert!(
                output.defs.declaration(stale).is_none(),
                "{module_path} must not mint stale embedded impl span {span:?}"
            );
        }
    }
}

#[test]
fn shifted_canonical_stdlib_receiver_modules_do_not_conflict_with_embedded_seeds() {
    const PREFIX: &str = "// shifted on-disk HEW_STD receiver module\n";
    let sources = [
        (
            "builtins",
            "std/builtins.hew",
            include_str!("../../../../std/builtins.hew"),
        ),
        (
            "string",
            "std/string.hew",
            include_str!("../../../../std/string.hew"),
        ),
        ("io", "std/io.hew", include_str!("../../../../std/io.hew")),
        (
            "option",
            "std/option.hew",
            include_str!("../../../../std/option.hew"),
        ),
        (
            "result",
            "std/result.hew",
            include_str!("../../../../std/result.hew"),
        ),
    ];
    let root_id = ModulePath::root();
    let mut graph = ModuleGraph::new(root_id.clone());
    let mut topo_order = Vec::new();
    let mut shifted_sources = Vec::new();

    for (leaf, rel_path, embedded_source) in sources {
        let shifted = format!("{PREFIX}{embedded_source}");
        let parsed = common::parse_program(&shifted);
        let module_id = ModulePath::new(["std", leaf]);
        graph
            .add_module(Module {
                id: module_id.clone(),
                items: parsed.items.clone().into(),
                imports: vec![],
                source_paths: vec![common::repo_root().join(rel_path)],
                doc: None,
            })
            .expect("shifted canonical stdlib module");
        topo_order.push(module_id);
        shifted_sources.push((leaf, parsed.items, embedded_source));
    }

    let root_source = "fn main() {\n\
        let s: string = \"42\";\n\
        let _len = s.len();\n\
        let _parsed = s.to_int().expect(\"parse\");\n\
        let _opt = Option.Some(_parsed).expect(\"some\");\n\
        let _res: Result<i64, string> = Result.Ok(_opt);\n\
        let _val = _res.expect(\"ok\");\n\
        let _b: bytes = b\"hi\";\n\
        let _blen = _b.len();\n\
    }";
    let root_parsed = common::parse_program(root_source);
    graph
        .add_module(Module {
            id: root_id.clone(),
            items: root_parsed.items.clone().into(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .expect("root module");
    topo_order.push(root_id);
    graph.topo_order = topo_order;

    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: root_parsed.items,
        module_graph: Some(graph),
        module_doc: None,
    };
    let output = common::checker().check_program(&program);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);

    // Each receiver module's impl blocks and methods must keep their shifted
    // on-disk spans, without minting duplicate embedded-span occurrences.
    for (leaf, items, embedded_source) in shifted_sources.iter().skip(1) {
        assert_shifted_receiver_identities(&output, leaf, items, embedded_source);
    }
}

#[test]
fn emptied_canonical_stdlib_receiver_module_does_not_resurrect_embedded_impls() {
    let root_id = ModulePath::root();
    let option_id = ModulePath::new(["std", "option"]);
    let mut graph = ModuleGraph::new(root_id.clone());
    graph
        .add_module(Module {
            id: option_id.clone(),
            items: vec![].into(),
            imports: vec![],
            source_paths: vec![common::repo_root().join("std/option.hew")],
            doc: None,
        })
        .expect("empty canonical std.option");
    let root_parsed = common::parse_program("fn main() { let _ = Option.Some(1).is_some(); }");
    graph
        .add_module(Module {
            id: root_id.clone(),
            items: root_parsed.items.clone().into(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .expect("root module");
    graph.topo_order = vec![option_id, root_id];
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: root_parsed.items,
        module_graph: Some(graph),
        module_doc: None,
    };
    let output = common::checker().check_program(&program);
    assert!(
        output
            .errors
            .iter()
            .any(|err| matches!(err.kind, TypeErrorKind::UndefinedMethod)),
        "an intentionally emptied canonical std.option must not resurrect embedded methods: {:#?}",
        output.errors
    );
}

#[test]
fn directory_canonical_stdlib_receiver_module_preserves_peer_identities() {
    struct TempDirGuard(PathBuf);
    impl Drop for TempDirGuard {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    let root_dir =
        std::env::temp_dir().join(format!("hew-types-dir-receiver-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&root_dir);
    let dir = TempDirGuard(root_dir);
    let option_dir = dir.0.join("std").join("option");
    std::fs::create_dir_all(&option_dir).expect("create std/option directory");
    std::fs::write(
        dir.0.join("std").join("builtins.hew"),
        include_str!("../../../../std/builtins.hew"),
    )
    .expect("write builtins marker");
    let entry_path = option_dir.join("option.hew");
    let peer_path = option_dir.join("peer.hew");
    let shifted = format!(
        "// peer-owned Option impls\n{}",
        include_str!("../../../../std/option.hew")
    );
    std::fs::write(&entry_path, "// declaration-free entry\n").expect("write entry");
    std::fs::write(&peer_path, &shifted).expect("write peer");

    let root_id = ModulePath::root();
    let option_id = ModulePath::new(["std", "option"]);
    let peer_parsed = common::parse_program(&shifted);
    let item_count = peer_parsed.items.len();

    let mut graph = ModuleGraph::new(root_id.clone());
    graph.item_sources.insert(
        "std.option".to_string(),
        vec![peer_path.clone(); item_count],
    );
    graph
        .add_module(Module {
            id: option_id.clone(),
            items: peer_parsed.items.clone().into(),
            imports: vec![],
            source_paths: vec![entry_path.clone(), peer_path.clone()],
            doc: None,
        })
        .expect("directory canonical std.option");
    let root_parsed = common::parse_program("fn main() { let _ = Option.Some(1).is_some(); }");
    graph
        .add_module(Module {
            id: root_id.clone(),
            items: root_parsed.items.clone().into(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .expect("root module");
    graph.topo_order = vec![option_id, root_id];
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: root_parsed.items,
        module_graph: Some(graph),
        module_doc: None,
    };
    let output = common::checker_with_roots(vec![dir.0.clone()]).check_program(&program);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);

    let entry_module = output
        .defs
        .module_for_source(&entry_path)
        .expect("entry file module");
    let peer_module = output
        .defs
        .module_for_source(&peer_path)
        .expect("peer file module");
    let (_, impl_span) = peer_parsed
        .items
        .iter()
        .find(|(item, _)| matches!(item, Item::Impl(_)))
        .expect("std.option declares an impl");
    assert!(
        output
            .defs
            .declaration(DeclarationOccurrence::new(
                Some(peer_module),
                impl_span,
                DeclarationKind::ImplBlock,
                0,
            ))
            .is_some(),
        "peer-owned impl must keep its peer file identity"
    );
    assert!(
        output
            .defs
            .declaration(DeclarationOccurrence::new(
                Some(entry_module),
                impl_span,
                DeclarationKind::ImplBlock,
                0,
            ))
            .is_none(),
        "declaration-free entry file must not duplicate the peer impl identity"
    );
}
