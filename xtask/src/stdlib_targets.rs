//! Check the std gate's physical source roots on the non-host targets.
//! Keep all files in one process. Each file is still its own check root.

use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;

use hew_compile::{run_document_frontend, FrontendDiagnosticKind, FrontendOptions, SessionTarget};
use hew_hir::TargetArch;
use hew_types::error::TypeErrorKind;

pub(crate) fn check(args: &[String]) -> super::Result<()> {
    let [directory, files @ ..] = args else {
        return Err("expected the std directory and its source files".into());
    };
    let root = Path::new(directory).parent().ok_or("std has no parent")?;
    if files.is_empty() {
        return Err("no std files to check".into());
    }
    let mut errors = Vec::new();
    for (label, target) in [
        (
            "wasm32-wasi",
            SessionTarget::for_codegen(TargetArch::Wasm32, "wasm32-wasip1"),
        ),
        (
            "wasm32-unknown-unknown",
            SessionTarget::for_codegen(TargetArch::Wasm32, "wasm32-unknown-unknown"),
        ),
        ("sandbox VM", SessionTarget::browser()),
    ] {
        let options = FrontendOptions {
            target,
            module_search_paths: Some(vec![root.to_owned()]),
            ..Default::default()
        };
        let mut refused = BTreeMap::<String, BTreeSet<&str>>::new();
        for file in files {
            let state = run_document_frontend(file, &options);
            match state.typecheck_result.and_then(|result| result.tco) {
                None => errors.push(format!("{label} {file}: no checked program")),
                Some(checked) => {
                    if checked.defs.ids().any(|id| {
                        matches!(
                            checked.defs.std_body(id),
                            Some(hew_types::def_table::StdBody::Deferred { .. })
                        )
                    }) {
                        errors.push(format!("{label} {file}: incomplete std body check"));
                    }
                }
            }
            if let Some(failure) = state.stopped {
                if state.diagnostics.is_empty() {
                    errors.push(format!("{label} {file}: {}", failure.message));
                }
            }
            // Inspect every diagnostic. A target refusal must never hide a
            // type error elsewhere in the same module.
            for diagnostic in state.diagnostics {
                if let FrontendDiagnosticKind::Type(error) = &diagnostic.kind {
                    if error.kind == TypeErrorKind::PlatformLimitation {
                        refused
                            .entry(error.message.clone())
                            .or_default()
                            .insert(file);
                        continue;
                    }
                }
                errors.push(format!(
                    "{label} {file}: {} {}",
                    diagnostic.code(),
                    diagnostic.text()
                ));
            }
        }
        println!("{label} checked {} std sources", files.len());
        for (reason, modules) in refused {
            println!("  {reason}");
            for module in modules {
                println!("    {module}");
            }
        }
    }
    if errors.is_empty() {
        Ok(())
    } else {
        Err(errors.join("\n"))
    }
}
