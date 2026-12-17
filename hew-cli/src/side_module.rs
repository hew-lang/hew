//! Wasm side modules: a program linked against the shared Hew runtime module
//! (`hew_runtime.wasm`) instead of carrying the runtime inside it. A side
//! module is checked against that module's exports when it is linked and
//! records the module's identity ([`hew_cabi::wasm_side`]).

use std::collections::BTreeSet;

use hew_cabi::wasm_side::LOADER_PROVIDED;
pub(crate) use hew_cabi::wasm_side::{with_custom_section, RUNTIME_MODULE, RUNTIME_SECTION};

/// What a side module needs from, or records about, the runtime module.
#[derive(Debug, Default)]
pub(crate) struct ModuleFacts {
    pub identity: Option<String>,
    pub exports: BTreeSet<String>,
    /// `(module, name)` for every import.
    pub imports: Vec<(String, String)>,
}

pub(crate) fn module_facts(bytes: &[u8]) -> Result<ModuleFacts, String> {
    let mut facts = ModuleFacts::default();
    for payload in wasmparser::Parser::new(0).parse_all(bytes) {
        match payload.map_err(|e| format!("cannot parse wasm module: {e}"))? {
            wasmparser::Payload::ImportSection(reader) => {
                for import in reader.into_imports() {
                    let import = import.map_err(|e| format!("cannot parse wasm import: {e}"))?;
                    facts
                        .imports
                        .push((import.module.to_owned(), import.name.to_owned()));
                }
            }
            wasmparser::Payload::ExportSection(reader) => {
                for export in reader {
                    let export = export.map_err(|e| format!("cannot parse wasm export: {e}"))?;
                    facts.exports.insert(export.name.to_owned());
                }
            }
            wasmparser::Payload::CustomSection(section) if section.name() == RUNTIME_SECTION => {
                let identity = std::str::from_utf8(section.data())
                    .map_err(|_| format!("the {RUNTIME_SECTION} section is not UTF-8"))?;
                facts.identity = Some(identity.to_owned());
            }
            _ => {}
        }
    }
    Ok(facts)
}

/// Imports of `side` that neither the runtime nor the side module itself
/// provides, as `module.name`.
pub(crate) fn unresolved_imports(side: &ModuleFacts, runtime: &ModuleFacts) -> Vec<String> {
    let provided = |name: &str| runtime.exports.contains(name) || side.exports.contains(name);
    side.imports
        .iter()
        .filter(|(module, name)| match module.as_str() {
            "env" => !LOADER_PROVIDED.contains(&name.as_str()) && !runtime.exports.contains(name),
            "GOT.mem" | "GOT.func" => !provided(name),
            _ => true,
        })
        .map(|(module, name)| format!("{module}.{name}"))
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
    fn long_payloads_use_multi_byte_lengths() {
        let payload = vec![b'x'; 300];
        let bytes = with_custom_section(EMPTY_MODULE.to_vec(), RUNTIME_SECTION, &payload);
        let facts = module_facts(&bytes).expect("valid module");
        assert_eq!(facts.identity.map(|id| id.len()), Some(300));
    }

    #[test]
    fn only_imports_nobody_provides_are_unresolved() {
        let runtime = ModuleFacts {
            exports: ["hew_print_value", "malloc"].map(str::to_owned).into(),
            ..ModuleFacts::default()
        };
        let side = ModuleFacts {
            exports: ["__hew_site_table"].map(str::to_owned).into(),
            imports: [
                ("env", "memory"),
                ("env", "__memory_base"),
                ("env", "hew_print_value"),
                ("env", "hew_missing"),
                ("GOT.mem", "__hew_site_table"),
                ("GOT.func", "hew_gone"),
                ("wasi_snapshot_preview1", "fd_write"),
            ]
            .map(|(module, name)| (module.to_owned(), name.to_owned()))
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
}
