//! Compile the presentation component with the same compiler libraries and ABI.
//! The build graph is acyclic: these libraries do not depend on the CLI.

use std::fmt::Write as _;
use std::path::PathBuf;

use hew_codegen::physical::{emit_host_object, HostExport, PhysicalEmitOptions};
use hew_mir::physical::{ParamCarrier, SemParamPassing};
use hew_types::ResolvedTy;

fn main() {
    let llvm_major = include_str!("../../llvm-version.env")
        .lines()
        .find_map(|line| line.strip_prefix("LLVM_MAJOR="))
        .expect("LLVM major version in llvm-version.env");
    println!("cargo:rustc-env=HEW_LLVM_MAJOR={llvm_major}");
    println!("cargo:rerun-if-changed=../../llvm-version.env");
    configure_linker_outputs();
    embed_error_pages();
    identify_emitter();
    let build = std::thread::Builder::new()
        .name("hew-presentation-renderers".into())
        .stack_size(hew_compile::COMPILER_STACK_SIZE)
        .spawn(|| {
            build_renderer(
                "diagnostic_renderer",
                "src/diagnostic_renderer.hew",
                &[
                    ("render", "diagnostic_render_text"),
                    ("render_ownership", "ownership_render_text"),
                ],
            );
            build_renderer(
                "machine_renderer",
                "src/machine/diagram.hew",
                &[("render", "machine_render_text")],
            );
        })
        .expect("start presentation renderer compiler");
    if let Err(error) = build.join() {
        std::panic::resume_unwind(error);
    }
}

/// Embed `docs/diagnostics/E_*.md`, the error code reference, so `hew explain`
/// and `hew doc` show the pages that ship with this compiler.
fn embed_error_pages() {
    let package = PathBuf::from(std::env::var_os("CARGO_MANIFEST_DIR").unwrap());
    let directory = package.ancestors().nth(2).unwrap().join("docs/diagnostics");
    println!("cargo:rerun-if-changed={}", directory.display());
    let mut pages: Vec<(String, PathBuf)> = std::fs::read_dir(&directory)
        .unwrap_or_else(|error| panic!("read {}: {error}", directory.display()))
        .map(|entry| entry.expect("error page entry").path())
        .filter_map(|path| {
            let code = path.file_stem()?.to_str()?.to_string();
            (code.starts_with("E_") && path.extension().is_some_and(|ext| ext == "md"))
                .then_some((code, path))
        })
        .collect();
    pages.sort();
    let mut table = String::from("&[\n");
    for (code, path) in &pages {
        println!("cargo:rerun-if-changed={}", path.display());
        writeln!(
            table,
            "    ({code:?}, include_str!({:?})),",
            path.display().to_string()
        )
        .unwrap();
    }
    table.push_str("]\n");
    let out = PathBuf::from(std::env::var_os("OUT_DIR").unwrap());
    std::fs::write(out.join("error_pages.rs"), table).unwrap();
}

/// Digest the sources that decide which object an LLVM module becomes, for
/// `--object-cache`: the emitter, the crates that define the tables it adds,
/// and the pinned LLVM bindings.
fn identify_emitter() {
    use sha2::{Digest as _, Sha256};

    let package = PathBuf::from(std::env::var_os("CARGO_MANIFEST_DIR").unwrap());
    let root = package.ancestors().nth(2).unwrap();
    let mut pending: Vec<PathBuf> = [
        "Cargo.lock",
        "compiler/hew-codegen/Cargo.toml",
        "compiler/hew-codegen/build.rs",
        "compiler/hew-codegen/llvm_flags.rs",
        "compiler/hew-codegen/src",
        "runtime/hew-debug-abi/src",
        "runtime/hew-cabi/src",
    ]
    .iter()
    .map(|input| root.join(input))
    .collect();
    let mut files = Vec::new();
    while let Some(path) = pending.pop() {
        println!("cargo:rerun-if-changed={}", path.display());
        if path.is_dir() {
            let entries = std::fs::read_dir(&path).expect("read emitter sources");
            pending.extend(entries.map(|entry| entry.expect("emitter source").path()));
        } else {
            files.push(path);
        }
    }
    files.sort();
    let mut digest = Sha256::new();
    for file in files {
        let contents = std::fs::read(&file).expect("read emitter source");
        digest.update(
            file.strip_prefix(root)
                .unwrap()
                .to_string_lossy()
                .as_bytes(),
        );
        digest.update((contents.len() as u64).to_le_bytes());
        digest.update(contents);
    }
    let identity = digest
        .finalize()
        .iter()
        .fold(String::new(), |hex, byte| hex + &format!("{byte:02x}"));
    println!("cargo:rustc-env=HEW_EMITTER_IDENTITY={identity}");
}

fn configure_linker_outputs() {
    if std::env::var("TARGET").unwrap().ends_with("-windows-msvc") {
        // LLVM and native dependencies export symbols from the driver. Its
        // default import library would collide with hew-native's static archive
        // in Cargo's deps directory, so keep this linker side product private.
        let out = PathBuf::from(std::env::var_os("OUT_DIR").unwrap());
        println!(
            "cargo:rustc-link-arg-bin=hew=/IMPLIB:{}",
            out.join("hew-cli-import.lib").display()
        );
    }
}

fn build_renderer(module_name: &str, source_path: &str, exports: &[(&str, &str)]) {
    let package = PathBuf::from(std::env::var_os("CARGO_MANIFEST_DIR").unwrap());
    let source = package.join(source_path);
    let root = package.ancestors().nth(2).unwrap();
    let out = PathBuf::from(std::env::var_os("OUT_DIR").unwrap());
    let triple = std::env::var("TARGET").unwrap();
    let hir_arch = if triple.starts_with("aarch64") {
        hew_hir::TargetArch::Aarch64
    } else if triple.starts_with("x86_64") {
        hew_hir::TargetArch::X86_64
    } else if triple.starts_with("wasm32") {
        hew_hir::TargetArch::Wasm32
    } else {
        hew_hir::TargetArch::Other
    };
    let target = hew_compile::SessionTarget::for_codegen(hir_arch, triple);
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-changed={}", source.display());
    // Resolve against this source tree, never an installed SDK. Cargo rebuilds
    // the compiler dependencies; the frontend records exact source inputs.
    let frontend = hew_compile::FrontendOptions {
        target,
        module_search_paths: Some(vec![root.to_path_buf()]),
        ..Default::default()
    };
    let state = hew_compile::run_file_frontend_to_typecheck(source.to_str().unwrap(), &frontend)
        .unwrap_or_else(|error| panic!("presentation renderer frontend: {}", error.message));
    for input in state.typecheck_result.sources.inputs() {
        // Absent optional package files are not renderer dependencies. Cargo
        // would rebuild on every invocation if asked to watch a missing file.
        if input.sha256.is_some() {
            println!("cargo:rerun-if-changed={}", input.path.display());
        }
    }
    let checked = state.typecheck_result.tco.as_ref().unwrap();
    let session = hew_compile::Session::from_frontend_options(&frontend);
    let names: Vec<_> = exports.iter().map(|(name, _)| *name).collect();
    let (semantic, declarations) = session
        .lower_host_program(&state.program, checked, &names)
        .expect("lower presentation renderer");
    let plan = semantic.physical_plan();
    let codegen_triple = semantic
        .target()
        .codegen_triple()
        .expect("presentation renderer codegen triple");
    let scalars = hew_codegen::physical::target_scalars_for_triple(codegen_triple)
        .expect("presentation renderer target scalars");
    assert_eq!(
        scalars.pointer_width,
        semantic.target().pointer_width(),
        "presentation renderer target pointer width disagrees with LLVM target"
    );
    let physical = plan.lower_for_target(&scalars).expect("physical renderer");
    let selections: Vec<_> = declarations
        .iter()
        .zip(exports)
        .map(|(declaration, (_, export_name))| {
            let callable = physical
                .module()
                .callables
                .iter()
                .find(|callable| callable.declaration == *declaration)
                .expect("selected renderer declaration");
            // The Rust adapter borrows one opaque text owner and receives one
            // text owner. Check the selected contract before linking its ABI.
            assert!(
                matches!(callable.params.as_slice(), [param]
                    if param.ty == ResolvedTy::String
                        && param.passing == SemParamPassing::Borrow
                        && param.carrier == ParamCarrier::Direct)
                    && callable.return_ty == ResolvedTy::String,
                "presentation renderer must export a borrowed string -> string function"
            );
            (callable.id, *export_name)
        })
        .collect();
    let export = HostExport::new(&physical, &selections).expect("typed renderer export");
    let artefacts = emit_host_object(
        &export,
        &PhysicalEmitOptions {
            module_name,
            out_dir: &out,
            target_triple: Some(codegen_triple),
            opt_level: hew_codegen::OptLevel::O2,
            emit_llvm: false,
            sanitizer: None,
            debug_source: None,
            link_freestanding_wasm: false,
            build_info: None,
            debug_script_dir: None,
        },
    )
    .expect("emit presentation renderer");
    std::fs::write(out.join(format!("{module_name}.h")), export.header()).unwrap();
    cc::Build::new()
        .object(artefacts.native_obj_path.expect("native renderer object"))
        .compile(module_name);
}
