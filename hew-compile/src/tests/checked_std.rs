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
    inputs: Vec<hew_types::compile_time::CompilationInput>,
}

fn check(options: &FrontendOptions, label: &str) -> Output {
    let state = run_document_frontend(label, options);
    let mut inputs = Vec::new();
    let mut hir = None;
    if let Some(result) = state.typecheck_result {
        inputs = result.sources.inputs();
        if state.stopped.is_none() {
            let module = Session::from_frontend_options(options)
                .lower_hir_program(&state.program, result.tco.as_ref().unwrap())
                .unwrap();
            hir = Some(hew_hir::dump_hir(&module));
        }
    } else if let Some(failure) = &state.stopped {
        inputs.clone_from(&failure.inputs);
    }
    Output {
        failure: state.stopped.map(|failure| failure.message),
        diagnostics: format!("{:?}", state.diagnostics),
        hir,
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
    let mut shared = options.clone();
    let standard = Arc::new(CheckedStd::build(&options.std_key()));
    shared.use_std(|key| {
        assert_eq!(key, standard.key());
        Arc::clone(&standard)
    });
    let run = |index: usize| assert_eq!(check(&shared, programs[index].0), expected[index]);
    // Race the first parse and resolution, then visit the same roots backwards.
    std::thread::scope(|scope| {
        for index in 0..programs.len() {
            let run = &run;
            std::thread::Builder::new()
                .stack_size(crate::COMPILER_STACK_SIZE)
                .spawn_scoped(scope, move || run(index))
                .unwrap();
        }
    });
    for index in (0..programs.len()).rev() {
        run(index);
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
    let original = options.std_key();
    let mut batch = crate::SourceAnalysisBatch::new(options.clone());
    let program = "import std.probe; fn main() { println(probe.value()); }";
    let first = batch.run_source_frontend(program, "probe_client.hew");
    assert!(first.stopped.is_none(), "{:?}", first.diagnostics);
    std::fs::write(&path, "pub fn other() -> i32 { 7 }").unwrap();
    assert_ne!(original, options.std_key());
    let changed = batch.run_source_frontend(program, "probe_client.hew");
    assert!(changed.stopped.is_some());
    let fresh = crate::run_source_frontend(program, "probe_client.hew", &options);
    assert_eq!(
        format!("{:?}", changed.diagnostics),
        format!("{:?}", fresh.diagnostics)
    );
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
