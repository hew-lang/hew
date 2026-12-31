use std::path::PathBuf;
use std::sync::Arc;

use hew_parser::module::ModulePath;

use crate::{run_document_frontend, CheckedStd, FrontendOptions, Session, SessionTarget};

fn root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .to_owned()
}

fn options() -> FrontendOptions {
    FrontendOptions {
        module_search_paths: Some(vec![root()]),
        ..FrontendOptions::default()
    }
}

#[derive(Debug, PartialEq)]
struct Output {
    failure: Option<String>,
    diagnostics: String,
    hir: Option<String>,
    sir: Option<String>,
    definitions: String,
    facts: Vec<String>,
    resolutions: Vec<String>,
    inputs: Vec<hew_types::compile_time::CompilationInput>,
}

fn check(options: &FrontendOptions, label: &str) -> Output {
    let _variables = hew_types::ty::TypeVarScope::enter();
    let state = run_document_frontend(label, options);
    let mut inputs = Vec::new();
    let mut hir = None;
    let mut sir = None;
    let mut definitions = String::new();
    let mut facts = Vec::new();
    let mut resolutions = Vec::new();
    if let Some(result) = state.typecheck_result {
        inputs = result.sources.inputs();
        if let Some(tco) = result.tco {
            definitions = hew_types::dump::dump_defs(&tco.defs);
            facts = super::source_analysis_batch::finalized_facts(&tco);
            facts.extend(
                tco.resolved_expr_types
                    .iter()
                    .map(|(site, ty)| format!("resolved {site:?} {ty:?}")),
            );
            facts.sort_unstable();
            resolutions = super::source_analysis_batch::checked_resolutions(&tco);
            if state.stopped.is_none() {
                let module = Session::from_frontend_options(options)
                    .lower_hir_program(&state.program, &tco)
                    .unwrap();
                hir = Some(hew_hir::dump_hir(&module));
                sir = Some(hew_sir::dump_lowering(&hew_sir::lower_module(
                    &module, &tco,
                )));
            }
        }
    } else if let Some(failure) = &state.stopped {
        inputs.clone_from(&failure.inputs);
    }
    Output {
        failure: state.stopped.map(|failure| failure.message),
        diagnostics: format!("{:?}", state.diagnostics),
        hir,
        sir,
        definitions,
        facts,
        resolutions,
        inputs,
    }
}

fn compare(options: &FrontendOptions, programs: &[(&str, bool)]) {
    let expected: Vec<_> = programs
        .iter()
        .map(|&(label, succeeds)| {
            let output = check(options, label);
            assert_eq!(
                output.hir.is_some(),
                succeeds,
                "{label}: {}",
                output.diagnostics
            );
            output
        })
        .collect();
    let retained = || {
        let mut shared = options.clone();
        let standard = Arc::new(CheckedStd::build(&options.std_key()));
        shared.use_std(|key| {
            assert_eq!(key, standard.key());
            Arc::clone(&standard)
        });
        shared
    };
    let run = |shared: &FrontendOptions, index: usize| {
        let label = programs[index].0;
        let actual = check(shared, label);
        let expected = &expected[index];
        assert_eq!(actual.failure, expected.failure, "{label}");
        assert_eq!(actual.diagnostics, expected.diagnostics, "{label}");
        assert_eq!(actual.inputs, expected.inputs, "{label}");
        assert!(
            actual.definitions == expected.definitions,
            "declarations in {label} {:?}",
            actual
                .definitions
                .lines()
                .zip(expected.definitions.lines())
                .find(|(left, right)| left != right)
        );
        assert!(
            actual.resolutions == expected.resolutions,
            "resolutions in {label}"
        );
        assert!(actual.facts == expected.facts, "checked facts in {label}");
        assert!(actual.hir == expected.hir, "HIR in {label}");
        assert!(actual.sir == expected.sir, "SIR in {label}");
    };
    // Race the first parse and resolution, then visit the same roots backwards.
    let shared = retained();
    std::thread::scope(|scope| {
        for index in 0..programs.len() {
            let run = &run;
            let shared = &shared;
            std::thread::Builder::new()
                .stack_size(crate::COMPILER_STACK_SIZE)
                .spawn_scoped(scope, move || run(shared, index))
                .unwrap();
        }
    });
    // Give a different client the first use of each cold library.
    let forward = retained();
    let backward = retained();
    for index in 0..programs.len() {
        run(&forward, index);
        run(&backward, programs.len() - 1 - index);
    }
}

#[test]
fn shared_std_preserves_programs_and_ordered_diagnostics() {
    let mut options = options();
    let math = root().join("std/math/math.hew");
    let direct = math.to_str().unwrap();
    options
        .documents
        .insert("math.hew", "pub fn local() -> i64 { 13 }");
    options.documents.insert(
        "use_math.hew",
        "import math; fn main() { println(math.local()); }",
    );
    options.documents.insert(
        "answer.hew",
        "import std.math; fn main() { println(math.pi()); }",
    );
    options.documents.insert(
        "bad.hew",
        "import std.math; fn main() { missing(); math.unknown(); }",
    );
    options.documents.insert("broken.hew", "fn main( {");
    compare(
        &options,
        &[
            ("answer.hew", true),
            ("bad.hew", false),
            ("use_math.hew", true),
            ("broken.hew", false),
            (direct, true),
        ],
    );
    let mut edited = std::fs::read_to_string(&math).unwrap();
    edited.push_str("\npub fn editor_only() -> i64 { 7 }\n");
    options.documents.insert(&math, edited);
    options.documents.insert(
        "answer.hew",
        "import std.math; fn main() { println(math.editor_only()); }",
    );
    compare(&options, &[("answer.hew", true), (direct, true)]);
    options.documents.insert(&math, "pub fn pi( {");
    compare(
        &options,
        &[
            ("answer.hew", false),
            (direct, false),
            ("broken.hew", false),
        ],
    );
}

#[test]
fn clients_have_their_own_impls_and_specializations() {
    let mut options = options();
    options.documents.insert(
        root().join("std/sample.hew"),
        "pub type Sample { x: i32; } pub fn make() -> Sample { Sample { x: 5 } }",
    );
    for (label, value) in [("one.hew", 1), ("two.hew", 2)] {
        options.documents.insert(
            label,
            format!(
                r"
            import std.sample;
            type Local {{ n: i32; }}
            trait Value {{ fn value(self) -> i32; }}
            impl Value for sample.Sample {{ fn value(self) -> i32 {{ {value} }} }}
            fn main() {{
                let local = Local {{ n: sample.make().value() }};
                let wrapped: Option<Local> = .Some(local);
                println(wrapped.is_some());
            }}
        "
            ),
        );
    }
    options.documents.insert(
        "orphan.hew",
        r#"
        import std.sample;
        impl Display for sample.Sample { fn fmt(self) -> string { "sample" } }
        fn main() { println(sample.make()); }
    "#,
    );
    options.documents.insert(
        "machine.hew",
        include_str!("../../../examples/machine/run_cross_module_toggle.hew"),
    );
    options
        .documents
        .insert("actors.hew", "import std.work; fn main() {}");
    compare(
        &options,
        &[
            ("one.hew", true),
            ("machine.hew", true),
            ("orphan.hew", false),
            ("actors.hew", true),
            ("two.hew", true),
        ],
    );
}

#[test]
fn an_override_of_a_prelude_impl_stays_out_of_shared_bodies() {
    let mut options = options();
    options.documents.insert(
        "override.hew",
        "impl Display for bool { fn fmt(self) -> string { if self { \"yes\" } else { \"no\" } } }\n\
         fn show<T: Display>(value: T) { println(f\"{value}\"); }\n\
         fn main() { show(true); println(false); }",
    );
    options.documents.insert(
        "plain.hew",
        "fn show<T: Display>(value: T) { println(f\"{value}\"); }\n\
         fn main() { show(true); println(false); }",
    );
    compare(&options, &[("override.hew", true), ("plain.hew", true)]);
}

#[test]
fn a_shared_body_reports_a_vector_read_to_each_program() {
    let mut options = options();
    options.documents.insert(
        root().join("std/sample.hew"),
        "pub fn first() { let calls = [|x: i64| x + 1]; let _ = calls[0..1]; }",
    );
    for label in ["one.hew", "two.hew"] {
        options
            .documents
            .insert(label, "import std.sample; fn main() { sample.first(); }");
    }
    let output = check(&options, "one.hew");
    assert!(
        output.diagnostics.contains("cannot slice"),
        "{}",
        output.diagnostics
    );
    compare(&options, &[("one.hew", false), ("two.hew", false)]);
}

#[test]
fn programs_sharing_std_agree_on_closures_in_library_functions() {
    let mut options = options();
    for (label, source) in [
        (
            "sum.hew",
            "import std.iter; fn main() { println(iter.sum([1, 2].into_iter())); }",
        ),
        (
            "product.hew",
            "import std.iter; fn main() { println(iter.product([1, 2].into_iter())); }",
        ),
        (
            "shuffle.hew",
            "import std.random; fn main() { println(random.shuffle([1, 2]).len()); }",
        ),
    ] {
        options.documents.insert(label, source);
    }
    compare(
        &options,
        &[
            ("sum.hew", true),
            ("product.hew", true),
            ("shuffle.hew", true),
        ],
    );
}

#[test]
fn shared_std_respects_target_and_edited_sources() {
    let mut options = options();
    options.documents.insert(
        "wide.hew",
        "const BIG: usize = 4294967296; fn main() -> usize { BIG }",
    );
    options
        .documents
        .insert("small.hew", "fn main() { println(42); }");
    let native = Arc::new(CheckedStd::build(&options.std_key()));
    let mut fresh = options.clone();
    options.use_std(|_| Arc::clone(&native));
    options.target = SessionTarget::browser();
    assert_ne!(&options.std_key(), native.key());
    assert!(check(&options, "wide.hew").hir.is_some());
    fresh.target = options.target.clone();
    let browser_key = fresh.std_key();
    compare(&fresh, &[("wide.hew", true), ("small.hew", true)]);
    options.target = SessionTarget::for_codegen(hew_hir::TargetArch::Wasm32, "wasm32-wasi");
    fresh.target = options.target.clone();
    assert_ne!(fresh.std_key(), browser_key);
    assert_eq!(check(&options, "wide.hew"), check(&fresh, "wide.hew"));
    compare(&fresh, &[("wide.hew", false), ("small.hew", true)]);
    options.target = SessionTarget::native();
    options
        .documents
        .insert(root().join("std/builtins.hew"), "pub fn broken( {");
    assert_ne!(&options.std_key(), native.key());
    assert!(check(&options, "small.hew").failure.is_some());
    options.use_std(|_| Arc::clone(&native));
    assert!(check(&options, "small.hew").failure.is_some());
    options.module_search_paths = Some(Vec::new());
    assert!(check(&options, "small.hew").failure.is_some());
}

#[test]
fn key_ignores_program_inputs_and_reuses_the_resolved_import() {
    let mut options = options();
    let key = options.std_key();
    options
        .documents
        .insert("client.hew", "import std.net; fn main() {}");
    options.no_typecheck = true;
    options.repl_fragment = true;
    options.warnings_as_errors = true;
    assert_eq!(options.std_key(), key);
    options.use_std(|key| Arc::new(CheckedStd::build(key)));
    let graph = || {
        let state = run_document_frontend("client.hew", &options);
        assert!(state.stopped.is_none(), "{:?}", state.stopped);
        state.program.module_graph.unwrap()
    };
    let first = graph();
    let second = graph();
    for path in ["std.net", "std.builtins", "std.stream"] {
        let id = ModulePath::new(path.split('.'));
        assert!(Arc::ptr_eq(
            &first.modules[&id].items,
            &second.modules[&id].items
        ));
    }
}

#[test]
fn batch_refreshes_a_same_size_disk_edit_under_a_second_std_root() {
    let directory = tempfile::tempdir().unwrap();
    let std_dir = directory.path().join("std");
    std::fs::create_dir(&std_dir).unwrap();
    let path = std_dir.join("probe.hew");
    let mut options = options();
    options
        .module_search_paths
        .as_mut()
        .unwrap()
        .push(directory.path().to_owned());
    std::fs::write(&path, "pub fn value() -> i32 { 7 }").unwrap();
    let mut batch = crate::SourceAnalysisBatch::new(options.clone());
    let program = "import std.probe; fn main() { println(probe.value()); }";
    let first = batch.run_source_frontend(program, "probe_client.hew");
    assert!(first.stopped.is_none(), "{:?}", first.diagnostics);
    std::fs::write(&path, "pub fn other() -> i32 { 7 }").unwrap();
    let changed = batch.run_source_frontend(program, "probe_client.hew");
    assert!(changed.stopped.is_some());
    let fresh = crate::run_source_frontend(program, "probe_client.hew", &options);
    assert_eq!(
        format!("{:?}", changed.diagnostics),
        format!("{:?}", fresh.diagnostics)
    );
}

#[test]
fn retained_import_observes_edits_to_an_indirect_dependency() {
    let directory = tempfile::tempdir().unwrap();
    let library = directory.path().join("std");
    std::fs::create_dir(&library).unwrap();
    let leaf = library.join("leaf.hew");
    let original = "pub fn value() -> i32 { 1 }";
    std::fs::write(&leaf, original).unwrap();
    std::fs::write(
        library.join("reader.hew"),
        "import std.leaf; pub fn read() -> i32 { leaf.value() }",
    )
    .unwrap();
    let mut options = options();
    options
        .module_search_paths
        .as_mut()
        .unwrap()
        .push(directory.path().to_owned());
    options.documents.insert(
        "client.hew",
        "import std.reader; fn main() { println(reader.read()); }",
    );
    let fresh = options.clone();
    options.use_std(|key| Arc::new(CheckedStd::build(key)));
    let first = check(&options, "client.hew");
    assert!(first.hir.is_some(), "{}", first.diagnostics);
    std::fs::write(&leaf, "pub fn other() -> i32 { 1 }").unwrap();
    let changed = check(&options, "client.hew");
    assert!(changed.failure.is_some());
    assert_eq!(changed, check(&fresh, "client.hew"));
    std::fs::write(&leaf, original).unwrap();
    assert_eq!(check(&options, "client.hew"), first);
}

#[test]
fn later_checks_reuse_the_library_of_an_earlier_one() {
    let mut editor = crate::SourceAnalysisBatch::new(options());
    let check = |editor: &mut crate::SourceAnalysisBatch, text: &str| {
        let mut documents = crate::SourceSet::new();
        documents.insert("open.hew", text);
        let mut batch = editor.for_documents(documents);
        let state = batch.run_source_frontend(text, "open.hew");
        assert!(state.stopped.is_none(), "{:?}", state.diagnostics);
        let library = batch.standard_library(&batch.options().std_key());
        editor.retain_dependencies(&batch);
        library
    };
    let first = check(&mut editor, "fn main() { println(1); }");
    let second = check(&mut editor, "fn main() { println(2); }");
    assert!(Arc::ptr_eq(&first, &second));
}

#[test]
fn prelude_declarations_keep_their_identity_across_imports() {
    let mut options = options();
    options
        .documents
        .insert("another.hew", "pub type NodeId { value: i64; }");
    options.use_std(|key| Arc::new(CheckedStd::build(key)));
    let check = |source| {
        let state = crate::run_source_frontend(source, "entry.hew", &options);
        assert!(state.stopped.is_none(), "{:?}", state.diagnostics);
        state.typecheck_result.unwrap().tco.unwrap()
    };
    let plain = check("fn main() {}");
    let more = check("import another; import std.net; fn main() {}");
    for owner in [
        "std.builtins",
        "std.iter",
        "std.string",
        "std.option",
        "std.result",
    ] {
        let id = ModulePath::new(owner.split('.'));
        let module = plain.defs.module_for_path(owner).unwrap();
        assert_eq!(Some(module), more.defs.module_for_path(owner), "{owner}");
        assert_eq!(
            plain.file_span_indices.module_base(&id),
            more.file_span_indices.module_base(&id),
            "{owner}"
        );
        for (site, declaration) in plain.defs.declarations() {
            if site.module() == Some(module)
                && matches!(
                    site.kind(),
                    hew_types::DeclarationKind::Type
                        | hew_types::DeclarationKind::ImplBlock
                        | hew_types::DeclarationKind::Trait
                )
            {
                assert_eq!(
                    Some(declaration),
                    more.defs.declaration(site),
                    "{}",
                    plain.defs.path(declaration)
                );
                assert!(
                    std::ptr::eq(plain.defs.path(declaration), more.defs.path(declaration)),
                    "a shared declaration owns one path for {}",
                    plain.defs.path(declaration)
                );
            }
        }
    }
    let network = check("import std.net; fn main() {}");
    let net = ModulePath::new(["std", "net"]);
    let net_id = network.defs.module_for_path("std.net").unwrap();
    let net_slot = network.file_span_indices.module_base(&net).unwrap();
    let reordered = check("import std.work; import std.net; fn main() {}");
    let mut shared = 0;
    let mut functions = 0;
    for (site, declaration) in network.defs.declarations() {
        if site.module() == Some(net_id) {
            assert_eq!(
                Some(declaration),
                reordered.defs.declaration(site),
                "{}",
                network.defs.path(declaration)
            );
            if site.kind() == hew_types::DeclarationKind::Function {
                let signature = &network.fn_sigs[&declaration];
                assert!(
                    std::ptr::eq(signature, reordered.fn_sigs.get(&declaration).unwrap()),
                    "{}",
                    network.defs.path(declaration)
                );
                functions += 1;
            }
            // Compiler-known nominal rows exist without a source until imported.
            assert!(!plain.defs.contains(declaration) || plain.defs.site(declaration).is_none());
            if matches!(
                site.kind(),
                hew_types::DeclarationKind::ImplBlock | hew_types::DeclarationKind::Type
            ) {
                assert!(std::ptr::eq(
                    network.defs.path(declaration),
                    reordered.defs.path(declaration)
                ));
                shared += 1;
            }
        }
    }
    assert!(shared > 0 && functions > 0);
    assert_eq!(more.defs.module_for_path("std.net"), Some(net_id));
    assert_eq!(more.file_span_indices.module_base(&net), Some(net_slot));
    assert!(plain.defs.module_for_path("std.net").is_none());
    assert!(!plain.defs.modules().any(|(module, _)| module == net_id));
    assert!(plain.file_span_indices.file_path(net_slot).is_none());
    assert!(plain.file_span_indices.module_name(net_slot).is_none());
}

fn shipped_sources() -> Vec<PathBuf> {
    fn collect(dir: &std::path::Path, files: &mut Vec<PathBuf>) {
        for entry in std::fs::read_dir(dir).unwrap() {
            let entry = entry.unwrap();
            let kind = entry.file_type().unwrap();
            if kind.is_dir() {
                collect(&entry.path(), files);
            } else if kind.is_file() && entry.path().extension().is_some_and(|ext| ext == "hew") {
                files.push(entry.path());
            }
        }
    }

    let mut files = Vec::new();
    collect(&root().join("std"), &mut files);
    files.sort();
    assert!(!files.is_empty());
    files
}

#[test]
fn every_standard_library_body_is_checked_on_each_target() {
    use std::collections::BTreeSet;
    use std::fmt::Write;
    let files = shipped_sources();
    let mut base = options();
    let mut owners = BTreeSet::new();
    for path in &files {
        // Unpublished sources require every body, including private helpers.
        base.documents
            .insert(path, std::fs::read_to_string(path).unwrap());
        let id = hew_types::module_registry::canonical_stdlib_module_for_source(path, &[root()])
            .unwrap();
        owners.insert(id.dotted());
    }
    let mut program = String::new();
    for (index, owner) in owners.iter().enumerate() {
        writeln!(program, "import {owner} as library_{index};").unwrap();
    }
    program.push_str("fn main() {}");
    for target in [
        SessionTarget::native(),
        SessionTarget::for_codegen(hew_hir::TargetArch::Wasm32, "wasm32-wasi"),
        SessionTarget::browser(),
    ] {
        let mut options = base.clone();
        options.target = target.clone();
        let state = crate::run_source_frontend(&program, "all_std.hew", &options);
        let Some(output) = state.typecheck_result.and_then(|result| result.tco) else {
            panic!("{:?}", state.stopped);
        };
        for path in &files {
            assert!(output.defs.module_for_source(path).is_some(), "{path:?}");
        }
        assert!(output
            .defs
            .ids()
            .all(|id| output.defs.std_body(id).is_none()));
        let mut limited = BTreeSet::new();
        for error in &output.errors {
            assert_eq!(
                error.kind,
                hew_types::error::TypeErrorKind::PlatformLimitation,
                "{target:?} {error:?}"
            );
            limited.insert(error.source_module.as_deref().unwrap());
        }
        let expected = if target.is_wasm_target() || target.sandbox {
            BTreeSet::from(["std.net.service", "std.work"])
        } else {
            BTreeSet::new()
        };
        assert_eq!(limited, expected, "{target:?}");
    }
}

#[test]
fn shared_scopes_isolate_imports_implementations_and_failed_bodies() {
    let mut options = options();
    options.documents.insert(
        "shadow.hew",
        r#"
        import std.net;
        enum NetError { Local; }
        impl Display for NetError { fn fmt(self) -> string { "local" } }
        fn main() { println(NetError.Local); }
    "#,
    );
    options.documents.insert(
        "macro.hew",
        r"
        import std.math;
        macro answer { () => expr { math.pi() } }
        fn main() { println(answer!()); }
    ",
    );
    options
        .documents
        .insert("missing.hew", "fn main() { println(math.pi()); }");
    options
        .documents
        .insert("bare.hew", "fn main() { println(42); }");
    let path = root().join("std/probe.hew");
    options
        .documents
        .insert(&path, "pub fn bad() -> i64 { missing_std_value }");
    options.documents.insert(
        "error.hew",
        "import std.probe; fn main() { println(probe.bad()); }",
    );
    let bad = run_document_frontend("error.hew", &options);
    assert!(
        bad.diagnostics.iter().any(|diagnostic| {
            diagnostic
                .filename
                .as_deref()
                .is_some_and(|name| std::path::Path::new(name).ends_with("std/probe.hew"))
                && matches!(&diagnostic.kind, crate::FrontendDiagnosticKind::Type(error)
                if error.kind == hew_types::error::TypeErrorKind::UndefinedVariable)
        }),
        "{:?}",
        bad.diagnostics
    );
    compare(
        &options,
        &[
            ("shadow.hew", true),
            ("macro.hew", true),
            ("missing.hew", false),
            ("bare.hew", true),
            ("error.hew", false),
        ],
    );
}

#[test]
fn an_editor_can_extend_an_embedded_prelude_without_changing_other_checks() {
    const STRING: &str = include_str!("../../../std/string.hew");
    let mut original = FrontendOptions {
        documents: crate::SourceSet::in_memory(),
        target: SessionTarget::browser(),
        ..FrontendOptions::default()
    };
    for file in shipped_sources() {
        let relative = file.strip_prefix(root()).unwrap();
        if relative != std::path::Path::new("std/string.hew") {
            original
                .documents
                .insert(relative, std::fs::read_to_string(&file).unwrap());
        }
    }
    original.embed_std(&[("std/string.hew", STRING)]);
    original.use_std(|key| Arc::new(CheckedStd::build(key)));
    let plain = crate::run_source_frontend("fn main() {}", "main.hew", &original);
    let facts = plain.typecheck_result.unwrap().tco.unwrap();
    let helper = facts
        .defs
        .ids()
        .find(|&id| facts.defs.name(id).as_str() == "float_parse_start")
        .unwrap();
    assert!(matches!(
        facts.defs.std_body(helper),
        Some(hew_types::def_table::StdBody::Deferred { .. })
    ));
    let source = "import std.string; fn main() { println(string.editor_only()); }";
    let check = |options| crate::run_source_frontend(source, "main.hew", options);
    assert!(check(&original).stopped.is_some());
    let mut edited = original.clone();
    edited.documents.insert(
        "std/string.hew",
        format!("{STRING}\npub fn editor_only() -> i64 {{ 17 }}"),
    );
    let result = check(&edited);
    assert!(result.stopped.is_none(), "{:?}", result.diagnostics);
    assert!(check(&original).stopped.is_some());
}

#[test]
fn prelude_attributes_publish_only_the_expanded_declarations() {
    let mut options = options();
    let path = root().join("std/string.hew");
    let mut text = std::fs::read_to_string(&path).unwrap();
    text.push_str(
        r"
        macro decorate { #[()] $f:fn => items { $f.vis fn $f.name() -> i64 { 7 } } }
        #[decorate]
        pub fn decorated() -> i64 { 3 }
    ",
    );
    options.documents.insert(&path, text);
    options.use_std(|key| Arc::new(CheckedStd::build(key)));
    let state = crate::run_source_frontend(
        "import std.string; fn main() { println(string.decorated()); }",
        "main.hew",
        &options,
    );
    assert!(state.stopped.is_none(), "{:?}", state.diagnostics);
    let tco = state.typecheck_result.unwrap().tco.unwrap();
    let id = tco.defs.lookup_path("std.string.decorated").unwrap();
    let graph = state.program.module_graph.as_ref().unwrap();
    let module = &graph.modules[&ModulePath::new(["std", "string"])];
    let (_, span) = module.items.iter().find(|(item, _)| {
        matches!(item, hew_parser::ast::Item::Function(f) if f.name.name.as_str() == "decorated")
    }).unwrap();
    assert_eq!(tco.defs.site(id).unwrap().span(), *span);
    Session::from_frontend_options(&options)
        .lower_hir_program(&state.program, &tco)
        .unwrap();
}

#[test]
fn imported_bodies_resolve_methods_in_their_own_package() {
    let mut options = options();
    let path = root().join("std/sample.hew");
    options.documents.insert(
        &path,
        r"
        pub type Sample { x: i32; }
        pub trait Value { fn answer(self) -> i32; }
        impl Value for Sample { fn answer(self) -> i32 { 1 } }
        pub fn make() -> Sample { Sample { x: 1 } }
        pub fn read() -> i32 { make().answer() }
    ",
    );
    options.documents.insert(
        "regular.hew",
        "import std.sample; fn main() { println(sample.read()); }",
    );
    options.documents.insert(
        "extended.hew",
        r#"
        import std.sample;
        impl sample.Sample { pub fn answer(self) -> string { "client" } }
        fn main() {
            let a: i32 = sample.read();
            let b: string = sample.make().answer();
            println(a);
            println(b);
        }
    "#,
    );
    options.documents.insert(
        "allowed.hew",
        r"
        import std.sample;
        impl sample.Sample {
            // hew:allow(extension_shadows_trait_method)
            pub fn answer(self) -> i32 { 2 }
        }
        fn main() { println(sample.make().answer()); }
    ",
    );
    let warns = |label: &str| {
        run_document_frontend(label, &options).diagnostics.iter().any(|d|
        matches!(&d.kind, crate::FrontendDiagnosticKind::Type(error)
        if error.kind == hew_types::error::TypeErrorKind::Lint(hew_types::LintId::ExtensionShadowsTraitMethod)))
    };
    assert!(warns("extended.hew"));
    assert!(!warns("allowed.hew"));
    compare(
        &options,
        &[
            ("regular.hew", true),
            ("extended.hew", true),
            ("allowed.hew", true),
        ],
    );
}

#[test]
fn missing_extensions_name_the_provider_for_calls_and_values() {
    for expr in [
        "make().answer()",
        "Sample.build()",
        "{ let f: fn() -> i32 = Sample.build; f() }",
    ] {
        let mut options = options();
        options.documents.insert(
            root().join("std/sample.hew"),
            format!(
                r"
            pub type Sample {{ x: i32; }}
            pub fn make() -> Sample {{ Sample {{ x: 1 }} }}
            pub fn read() -> i32 {{ {expr} }}
        "
            ),
        );
        options.documents.insert(
            "extensions.hew",
            r"
            import std.sample;
            impl sample.Sample {
                pub fn answer(self) -> i32 { 7 }
                pub fn build() -> i32 { 9 }
            }
            fn main() { println(sample.read()); }
        ",
        );
        let state = run_document_frontend("extensions.hew", &options);
        assert!(
            state.diagnostics.iter().any(
                |d| matches!(&d.kind, crate::FrontendDiagnosticKind::Type(error)
            if error.kind == hew_types::error::TypeErrorKind::UndefinedMethod
            && error.suggestions.iter().any(|s| s.contains("import extensions")))
            ),
            "{expr} {:?}",
            state.diagnostics
        );
    }
}

#[test]
fn an_impl_takes_the_own_methods_that_its_module_sees() {
    let mut options = options();
    options.documents.insert(
        root().join("std/sample.hew"),
        "pub type Sample { x: i32; } pub fn make() -> Sample { Sample { x: 1 } }",
    );
    let client = |extension: &str| {
        format!(
            r"
            import std.sample;
            trait Value {{ fn answer(self) -> i32; }}
            {extension}
            impl Value for sample.Sample {{}}
            fn read<T: Value>(x: T) -> i32 {{ x.answer() }}
            fn erased(x: dyn Value) -> i32 {{ x.answer() }}
            fn main() {{
                println(read(sample.make()));
                println(erased(sample.make()));
            }}
            "
        )
    };
    options.documents.insert(
        "use.hew",
        client("impl sample.Sample { pub fn answer(self) -> i32 { 7 } }"),
    );
    options.documents.insert("missing.hew", client(""));
    compare(&options, &[("use.hew", true), ("missing.hew", false)]);
}

fn assert_distinct_method_symbols(opts: &FrontendOptions) {
    let state = run_document_frontend("disjoint.hew", opts);
    let facts = state.typecheck_result.unwrap().tco.unwrap();
    let hir = Session::from_frontend_options(opts)
        .lower_hir_program(&state.program, &facts)
        .unwrap();
    let symbols: rustc_hash::FxHashSet<_> = hir
        .items
        .iter()
        .filter_map(|item| {
            let hew_hir::HirItem::Function(f) = item else {
                return None;
            };
            (facts.defs.name(f.declaration).as_str() == "label").then_some(&f.name)
        })
        .collect();
    assert_eq!(symbols.len(), 2, "{symbols:?}");
}

fn assert_ambiguous_extensions(opts: &mut FrontendOptions) {
    for (file, imports, call) in [
        (
            "both.hew",
            "import hew.labels; import hew.words;",
            "model.make().label()",
        ),
        (
            "reverse.hew",
            "import hew.words; import hew.labels;",
            "model.make().label()",
        ),
        (
            "strings.hew",
            "import hew.words; import hew.labels;",
            r#""hi".string_label()"#,
        ),
    ] {
        let source = format!("{imports} import hew.model; fn main() {{ println({call}); }}");
        opts.documents.insert(file, source.clone());
        let conflict = run_document_frontend(file, opts);
        let errors: Vec<_> = conflict
            .diagnostics
            .iter()
            .filter_map(|d| match &d.kind {
                crate::FrontendDiagnosticKind::Type(error)
                    if error.severity == hew_types::error::Severity::Error =>
                {
                    Some(error)
                }
                _ => None,
            })
            .collect();
        let [error] = errors.as_slice() else {
            panic!("{errors:?}")
        };
        assert_eq!(
            error.kind,
            hew_types::error::TypeErrorKind::AmbiguousTraitMethod
        );
        assert!(source[error.span.clone()].contains("label"));
        assert!(["hew.labels", "hew.words"]
            .iter()
            .all(|name| error.message.contains(name)));
        assert!(error.suggestions.iter().any(|tip| tip.contains("import")));
    }
}

fn write_package(dir: &std::path::Path, name: &str, source: &str) {
    let path = dir.join(name);
    std::fs::create_dir_all(&path).unwrap();
    std::fs::write(
        path.join("hew.toml"),
        format!("[package]\nname = \"hew::{name}\"\nversion = \"0.1.0\"\n"),
    )
    .unwrap();
    std::fs::write(path.join(format!("{name}.hew")), source).unwrap();
}

#[test]
fn a_package_extension_is_visible_only_to_its_importers() {
    let dir = tempfile::tempdir().unwrap();
    let package = |name: &str, source: &str| write_package(dir.path(), name, source);
    package(
        "model",
        "pub type Card { n: i32; } pub fn make() -> Card { Card { n: 2 } }",
    );
    package(
        "labels",
        "import hew.model; impl model.Card { pub fn label(self) -> i32 { 3 } } impl string { pub fn string_label(self) -> i32 { 3 } }",
    );
    package(
        "reader",
        "import hew.model; pub fn read() -> i32 { model.make().label() }",
    );
    package(
        "direct",
        "import hew.model; import hew.labels; pub fn read() -> i32 { model.make().label() }",
    );
    package(
        "prelude",
        r"
        impl string { pub fn label(self) -> i32 { 5 } }
        pub trait Label { fn label(self) -> i32; }
        impl<T> Label for Vec<T> { fn label(self) -> i32 { 6 } }
    ",
    );
    package("indirect", r#"pub fn read() -> i32 { "card".label() }"#);
    let mut opts = options();
    opts.pkg_path = Some(dir.path().to_owned());
    opts.documents.insert(
        "prelude_use.hew",
        r#"
        import hew.prelude;
        fn main() {
            let v: Vec<i32> = [1, 2];
            println(v.label());
            println("card".label());
        }
    "#,
    );
    opts.documents.insert(
        "prelude_miss.hew",
        "import hew.prelude; import hew.indirect; fn main() { println(indirect.read()); }",
    );
    opts.documents.insert(
        "use.hew",
        "import hew.direct; fn main() { println(direct.read()); }",
    );
    opts.documents.insert(
        "miss.hew",
        "import hew.labels; import hew.reader; fn main() { println(reader.read()); }",
    );
    let state = run_document_frontend("miss.hew", &opts);
    assert!(
        state.diagnostics.iter().any(
            |d| matches!(&d.kind, crate::FrontendDiagnosticKind::Type(error)
            if error.kind == hew_types::error::TypeErrorKind::UndefinedMethod
            && error.suggestions.iter().any(|s| s.contains("import hew.labels")))
        ),
        "{:?}",
        state.diagnostics
    );
    package(
        "words",
        r#"import hew.model; impl model.Card { pub fn label(self) -> string { "words" } } impl string { pub fn string_label(self) -> string { "words" } }"#,
    );
    package(
        "other",
        "import hew.model; import hew.words; pub fn read() -> string { model.make().label() }",
    );
    opts.documents.insert("disjoint.hew",
        "import hew.direct; import hew.other; fn main() { println(direct.read()); println(other.read()); }");
    opts.documents.insert(
        "unused.hew",
        "import hew.labels; import hew.words; fn main() { println(1); }",
    );
    assert_distinct_method_symbols(&opts);
    assert_ambiguous_extensions(&mut opts);
    compare(
        &opts,
        &[
            ("use.hew", true),
            ("miss.hew", false),
            ("disjoint.hew", true),
            ("unused.hew", true),
            ("both.hew", false),
            ("reverse.hew", false),
            ("strings.hew", false),
            ("prelude_use.hew", true),
            ("prelude_miss.hew", false),
        ],
    );
}

#[test]
fn associated_types_remain_projections_until_specialization() {
    let mut opts = options();
    for name in [
        "named-arguments-std-methods",
        "contextual-macros",
        "contextual_macros_support",
        "contextual_macros_library",
    ] {
        let file = format!("{name}.hew");
        let src = std::fs::read_to_string(root().join("tests/core-acceptance/cases").join(&file))
            .unwrap();
        opts.documents.insert(&file, src);
    }
    compare(
        &opts,
        &[
            ("named-arguments-std-methods.hew", true),
            ("contextual-macros.hew", true),
        ],
    );
}

#[test]
fn a_lowered_function_survives_changes_in_the_callers_other_imports() {
    let mut opts = options();
    opts.documents.insert(
        "first.hew",
        "import std.math; fn main() { println(math.pi()); }",
    );
    opts.documents.insert(
        "second.hew",
        "import std.net; import std.math; fn main() { println(math.pi()); }",
    );
    compare(&opts, &[("first.hew", true), ("second.hew", true)]);
    opts.use_std(|key| Arc::new(CheckedStd::build(key)));
    let lower = |file| {
        let state = run_document_frontend(file, &opts);
        let facts = state.typecheck_result.unwrap().tco.unwrap();
        Session::from_frontend_options(&opts)
            .lower_hir_program(&state.program, &facts)
            .unwrap()
            .items
            .into_iter()
            .find_map(|item| match item {
                hew_hir::HirItem::Function(f)
                    if facts.defs.path(f.declaration) == "std.math.pi" =>
                {
                    Some(f)
                }
                _ => None,
            })
            .expect("lowered std.math.pi")
    };
    assert!(Arc::ptr_eq(&lower("first.hew"), &lower("second.hew")));
}

#[test]
fn shared_match_arms_use_each_programs_regex_table() {
    let mut opts = options();
    opts.documents.insert(
        root().join("std/recognize.hew"),
        r#"
        pub fn word(s: string) -> i64 {
            match s { re"^word" => 1, _ => 0, }
        }
    "#,
    );
    for (file, pattern) in [("same.hew", "word"), ("other.hew", "other")] {
        opts.documents.insert(
            file,
            format!(
                r#"
            import std.recognize;
            fn main() {{
                let x = match "word" {{ re"^{pattern}" => 1, _ => 0, }};
                println(x + recognize.word("word"));
            }}
        "#
            ),
        );
    }
    compare(&opts, &[("same.hew", true), ("other.hew", true)]);
}

#[test]
fn receiver_bootstrap_and_source_imports_share_one_identity() {
    let mut opts = options();
    opts.documents.insert("network.hew", "import std.encoding.utf8; import std.fs; import std.net; import std.os; import std.stream; fn main() { println(os.args().len()); }");
    opts.documents.insert(
        "arguments.hew",
        "import std.os; fn main() { println(os.args().len()); }",
    );
    opts.documents.insert(
        "lines.hew",
        "import std.io; fn main() { let lines = io.lines(); }",
    );
    compare(
        &opts,
        &[
            ("network.hew", true),
            ("arguments.hew", true),
            ("lines.hew", true),
        ],
    );
}

#[test]
fn verification_observes_edits_and_duplicates_of_a_shared_body() {
    use hew_hir::HirItem;
    let mut opts = options();
    opts.use_std(|key| Arc::new(CheckedStd::build(key)));
    let source = "import std.math; fn main() { println(math.pi()); }";
    let state = crate::run_source_frontend(source, "client.hew", &opts);
    let facts = state.typecheck_result.unwrap().tco.unwrap();
    let mut module = Session::from_frontend_options(&opts)
        .lower_hir_program(&state.program, &facts)
        .unwrap();
    let index = module
        .items
        .iter()
        .position(|item| {
            matches!(item, HirItem::Function(f)
        if facts.defs.path(f.declaration) == "std.math.pi")
        })
        .unwrap();
    assert!(hew_hir::verify_hir(&module).is_empty());
    module.items.push(module.items[index].clone());
    assert!(!hew_hir::verify_hir(&module).is_empty());
    module.items.pop();
    let HirItem::Function(body) = &mut module.items[index] else {
        unreachable!()
    };
    Arc::make_mut(body).failure_domain = hew_types::CallableFailureDomain::Abort;
    assert!(!hew_hir::verify_hir(&module).is_empty());
}

#[test]
fn library_inference_is_independent_of_the_requesting_program() {
    let mut opts = options();
    let programs = [
        ("generic-display-impl.hew", true),
        ("stream-tcp-io.hew", true),
        (
            "string-result-retention-suspending-closure-crash-peer-eof.hew",
            true,
        ),
        ("actor-method-callback.hew", true),
        ("actor-turn-callback-effects.hew", true),
        ("projection-associated-type-dyn-uncalled-local.hew", true),
        ("program-end-signal-at-prompt.hew", true),
    ];
    for (name, _) in programs {
        let source =
            std::fs::read_to_string(root().join("tests/core-acceptance/cases").join(name)).unwrap();
        opts.documents.insert(name, source);
    }
    compare(&opts, &programs[..3]);
    compare(&opts, &programs[3..5]);
    compare(&opts, &programs[5..]);
}

#[test]
fn revisiting_imports_after_seven_combinations_preserves_checked_output() {
    let mut opts = options();
    // Each import has its own source. All of them call into the same
    // dependency, so revisiting the first also reuses a checked body.
    opts.documents.insert(
        root().join("std/common.hew"),
        "pub fn value() -> i32 { 17 }",
    );
    for index in 0..7 {
        opts.documents.insert(
            root().join(format!("std/provider{index}.hew")),
            format!("import std.common; pub fn read() -> i32 {{ common.value() + {index} }}"),
        );
        opts.documents.insert(
            format!("client{index}.hew"),
            format!("import std.provider{index}; fn main() {{ println(provider{index}.read()); }}"),
        );
    }
    let mut shared = opts.clone();
    shared.use_std(|key| Arc::new(CheckedStd::build(key)));
    for index in (0..7).chain([0, 6]) {
        let file = format!("client{index}.hew");
        let alone = check(&opts, &file);
        assert!(alone.hir.is_some(), "{}", alone.diagnostics);
        assert!(alone == check(&shared, &file), "{file}");
    }
}
