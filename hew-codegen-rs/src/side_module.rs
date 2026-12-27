//! Wasm side modules: a program linked against the shared Hew runtime module
//! (`hew_runtime.wasm`) instead of carrying the runtime inside it. A side
//! module is checked against that module's exports when it is linked and
//! records the module's identity ([`hew_cabi::wasm_side`]).

use std::collections::BTreeMap;

use hew_cabi::wasm_side::LOADER_PROVIDED;
pub use hew_cabi::wasm_side::{with_custom_section, RUNTIME_MODULE, RUNTIME_SECTION};
pub use wasmparser::ExternalKind;

/// What a side module needs from, or records about, the runtime module.
#[derive(Debug, Default)]
pub struct ModuleFacts {
    pub identity: Option<String>,
    pub exports: BTreeMap<String, ExternalKind>,
    /// `(module, name, kind)` for every import.
    pub imports: Vec<(String, String, ExternalKind)>,
}

fn import_kind(ty: wasmparser::TypeRef) -> ExternalKind {
    match ty {
        wasmparser::TypeRef::Func(_) | wasmparser::TypeRef::FuncExact(_) => ExternalKind::Func,
        wasmparser::TypeRef::Table(_) => ExternalKind::Table,
        wasmparser::TypeRef::Memory(_) => ExternalKind::Memory,
        wasmparser::TypeRef::Global(_) => ExternalKind::Global,
        wasmparser::TypeRef::Tag(_) => ExternalKind::Tag,
    }
}

/// Whether a loader-provided `env` import is synthesized directly by the host
/// or forwarded from an export of the shared runtime module.
#[derive(Clone, Copy)]
enum LoaderBinding {
    Synthesized(ExternalKind),
    RuntimeExport(ExternalKind),
}

fn loader_provided_binding(name: &str) -> Option<LoaderBinding> {
    if !LOADER_PROVIDED.contains(&name) {
        return None;
    }
    match name {
        "__memory_base" | "__table_base" => Some(LoaderBinding::Synthesized(ExternalKind::Global)),
        "memory" => Some(LoaderBinding::RuntimeExport(ExternalKind::Memory)),
        "__indirect_function_table" => Some(LoaderBinding::RuntimeExport(ExternalKind::Table)),
        "__stack_pointer" => Some(LoaderBinding::RuntimeExport(ExternalKind::Global)),
        _ => None,
    }
}

/// Read a wasm module's imports, exports and recorded runtime identity.
///
/// # Errors
///
/// Returns a message for a malformed module or identity section.
pub fn module_facts(bytes: &[u8]) -> Result<ModuleFacts, String> {
    let mut facts = ModuleFacts::default();
    for payload in wasmparser::Parser::new(0).parse_all(bytes) {
        match payload.map_err(|e| format!("cannot parse wasm module: {e}"))? {
            wasmparser::Payload::ImportSection(reader) => {
                for import in reader.into_imports() {
                    let import = import.map_err(|e| format!("cannot parse wasm import: {e}"))?;
                    facts.imports.push((
                        import.module.to_owned(),
                        import.name.to_owned(),
                        import_kind(import.ty),
                    ));
                }
            }
            wasmparser::Payload::ExportSection(reader) => {
                for export in reader {
                    let export = export.map_err(|e| format!("cannot parse wasm export: {e}"))?;
                    let kind = match export.kind {
                        ExternalKind::FuncExact => ExternalKind::Func,
                        other => other,
                    };
                    facts.exports.insert(export.name.to_owned(), kind);
                }
            }
            wasmparser::Payload::CustomSection(section) if section.name() == RUNTIME_SECTION => {
                if facts.identity.is_some() {
                    return Err(format!("duplicate {RUNTIME_SECTION} section"));
                }
                let identity = std::str::from_utf8(section.data())
                    .map_err(|_| format!("the {RUNTIME_SECTION} section is not UTF-8"))?;
                if identity.is_empty() {
                    return Err(format!("the {RUNTIME_SECTION} section is empty"));
                }
                facts.identity = Some(identity.to_owned());
            }
            _ => {}
        }
    }
    Ok(facts)
}

/// Arguments that link one program object into a side module.
#[must_use]
pub fn link_arguments<'a>(object: &'a str, output: &'a str) -> [&'a str; 6] {
    [
        "--experimental-pic",
        "-shared",
        "--unresolved-symbols=import-dynamic",
        object,
        "-o",
        output,
    ]
}

/// Check a linked side module against the runtime it will run on, and record
/// that runtime's identity in it.
///
/// # Errors
///
/// Returns a message for a malformed module, a runtime without an identity,
/// or an import the runtime does not provide.
pub fn bind_to_runtime(side: Vec<u8>, runtime: &ModuleFacts) -> Result<Vec<u8>, String> {
    let identity = runtime
        .identity
        .as_deref()
        .ok_or_else(|| format!("{RUNTIME_MODULE} has no {RUNTIME_SECTION} section"))?;
    let unresolved = unresolved_imports(&module_facts(&side)?, runtime);
    if !unresolved.is_empty() {
        return Err(format!(
            "{RUNTIME_MODULE} does not provide imports this program needs: {}",
            unresolved.join(", ")
        ));
    }
    Ok(with_custom_section(
        side,
        RUNTIME_SECTION,
        identity.as_bytes(),
    ))
}

/// Imports of `side` that neither the runtime nor the side module itself
/// provides with a matching external kind, as `module.name`.
#[must_use]
pub fn unresolved_imports(side: &ModuleFacts, runtime: &ModuleFacts) -> Vec<String> {
    let export_is = |facts: &ModuleFacts, name: &str, expected: ExternalKind| {
        facts.exports.get(name) == Some(&expected)
    };
    side.imports
        .iter()
        .filter(|(module, name, kind)| {
            let resolved = match module.as_str() {
                "env" => match loader_provided_binding(name) {
                    Some(LoaderBinding::Synthesized(expected)) => *kind == expected,
                    Some(LoaderBinding::RuntimeExport(expected)) => {
                        *kind == expected && export_is(runtime, name, expected)
                    }
                    None => {
                        *kind == ExternalKind::Func && export_is(runtime, name, ExternalKind::Func)
                    }
                },
                "GOT.mem" => {
                    *kind == ExternalKind::Global
                        && (export_is(side, name, ExternalKind::Global)
                            || export_is(runtime, name, ExternalKind::Global))
                }
                "GOT.func" => {
                    *kind == ExternalKind::Global
                        && (export_is(side, name, ExternalKind::Func)
                            || export_is(runtime, name, ExternalKind::Func))
                }
                _ => false,
            };
            !resolved
        })
        .map(|(module, name, _)| format!("{module}.{name}"))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    const EMPTY_MODULE: [u8; 8] = [0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00];

    #[test]
    fn appended_identity_reads_back() {
        let bytes =
            with_custom_section(EMPTY_MODULE.to_vec(), RUNTIME_SECTION, b"hew-runtime 1 ab");
        let facts = module_facts(&bytes).expect("valid module");
        assert_eq!(facts.identity.as_deref(), Some("hew-runtime 1 ab"));
    }

    #[test]
    fn duplicate_identity_section_is_rejected() {
        let once = with_custom_section(EMPTY_MODULE.to_vec(), RUNTIME_SECTION, b"first");
        let twice = with_custom_section(once, RUNTIME_SECTION, b"second");
        let err = module_facts(&twice).expect_err("duplicate identity must fail");
        assert!(err.contains("duplicate"), "unexpected error: {err}");
    }

    #[test]
    fn empty_identity_section_is_rejected() {
        let bytes = with_custom_section(EMPTY_MODULE.to_vec(), RUNTIME_SECTION, b"");
        let err = module_facts(&bytes).expect_err("empty identity must fail");
        assert!(err.contains("empty"), "unexpected error: {err}");
    }

    #[test]
    fn long_payloads_use_multi_byte_lengths() {
        let payload = vec![b'x'; 300];
        let bytes = with_custom_section(EMPTY_MODULE.to_vec(), RUNTIME_SECTION, &payload);
        let facts = module_facts(&bytes).expect("valid module");
        assert_eq!(facts.identity.map(|id| id.len()), Some(300));
    }

    #[test]
    fn only_imports_nobody_provides_are_unresolved() {
        let runtime = ModuleFacts {
            exports: [
                ("memory", ExternalKind::Memory),
                ("__indirect_function_table", ExternalKind::Table),
                ("__stack_pointer", ExternalKind::Global),
                ("hew_print_value", ExternalKind::Func),
                ("malloc", ExternalKind::Func),
                ("hew_data", ExternalKind::Global),
            ]
            .map(|(name, kind)| (name.to_owned(), kind))
            .into(),
            ..ModuleFacts::default()
        };
        let side = ModuleFacts {
            exports: [
                ("__hew_site_table", ExternalKind::Global),
                ("hew_local_cb", ExternalKind::Func),
            ]
            .map(|(name, kind)| (name.to_owned(), kind))
            .into(),
            imports: [
                ("env", "memory", ExternalKind::Memory),
                ("env", "__indirect_function_table", ExternalKind::Table),
                ("env", "__stack_pointer", ExternalKind::Global),
                ("env", "__memory_base", ExternalKind::Global),
                ("env", "__table_base", ExternalKind::Global),
                ("env", "hew_print_value", ExternalKind::Func),
                ("env", "hew_missing", ExternalKind::Func),
                ("GOT.mem", "__hew_site_table", ExternalKind::Global),
                ("GOT.mem", "hew_data", ExternalKind::Global),
                ("GOT.func", "hew_local_cb", ExternalKind::Global),
                ("GOT.func", "hew_gone", ExternalKind::Global),
                ("wasi_snapshot_preview1", "fd_write", ExternalKind::Func),
            ]
            .map(|(module, name, kind)| (module.to_owned(), name.to_owned(), kind))
            .into(),
            ..ModuleFacts::default()
        };
        assert_eq!(
            unresolved_imports(&side, &runtime),
            [
                "env.hew_missing",
                "GOT.func.hew_gone",
                "wasi_snapshot_preview1.fd_write"
            ]
        );
    }

    #[test]
    fn runtime_backed_loader_imports_require_matching_runtime_exports() {
        let empty_runtime = ModuleFacts::default();
        let side = ModuleFacts {
            imports: [
                ("env", "memory", ExternalKind::Memory),
                ("env", "__indirect_function_table", ExternalKind::Table),
                ("env", "__stack_pointer", ExternalKind::Global),
                ("env", "__memory_base", ExternalKind::Global),
                ("env", "__table_base", ExternalKind::Global),
            ]
            .map(|(module, name, kind)| (module.to_owned(), name.to_owned(), kind))
            .into(),
            ..ModuleFacts::default()
        };
        assert_eq!(
            unresolved_imports(&side, &empty_runtime),
            [
                "env.memory",
                "env.__indirect_function_table",
                "env.__stack_pointer",
            ]
        );

        let wrong_kinds = ModuleFacts {
            exports: [
                ("memory", ExternalKind::Global),
                ("__indirect_function_table", ExternalKind::Func),
                ("__stack_pointer", ExternalKind::Memory),
            ]
            .map(|(name, kind)| (name.to_owned(), kind))
            .into(),
            ..ModuleFacts::default()
        };
        assert_eq!(
            unresolved_imports(&side, &wrong_kinds),
            [
                "env.memory",
                "env.__indirect_function_table",
                "env.__stack_pointer",
            ]
        );
    }

    #[test]
    fn import_export_kind_mismatches_are_rejected() {
        let runtime = ModuleFacts {
            exports: [
                ("memory", ExternalKind::Memory),
                ("hew_fn", ExternalKind::Func),
                ("hew_global", ExternalKind::Global),
            ]
            .map(|(name, kind)| (name.to_owned(), kind))
            .into(),
            ..ModuleFacts::default()
        };
        let side = ModuleFacts {
            exports: [
                ("local_fn", ExternalKind::Func),
                ("local_global", ExternalKind::Global),
            ]
            .map(|(name, kind)| (name.to_owned(), kind))
            .into(),
            imports: [
                // env expects a function from the runtime
                ("env", "hew_global", ExternalKind::Func),
                ("env", "hew_fn", ExternalKind::Global),
                // loader-provided env import with wrong kind
                ("env", "memory", ExternalKind::Func),
                // GOT.mem expects a global import backed by a global export
                ("GOT.mem", "local_fn", ExternalKind::Global),
                ("GOT.mem", "local_global", ExternalKind::Func),
                // GOT.func expects a global import backed by a function export
                ("GOT.func", "local_global", ExternalKind::Global),
                ("GOT.func", "hew_global", ExternalKind::Global),
                ("GOT.func", "local_fn", ExternalKind::Func),
            ]
            .map(|(module, name, kind)| (module.to_owned(), name.to_owned(), kind))
            .into(),
            ..ModuleFacts::default()
        };
        assert_eq!(
            unresolved_imports(&side, &runtime),
            [
                "env.hew_global",
                "env.hew_fn",
                "env.memory",
                "GOT.mem.local_fn",
                "GOT.mem.local_global",
                "GOT.func.local_global",
                "GOT.func.hew_global",
                "GOT.func.local_fn",
            ]
        );
    }
}
