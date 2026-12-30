//! Include checker-owned methods only on their shipped module's page.
//! A project can have a file called builtins.hew or a type called `HashMap`.

use super::extract::{DocImpl, DocMethod, DocModule};
use super::extract_docs;
use hew_types::module_registry::{is_canonical_stdlib_module_source, stdlib_search_paths};

pub(crate) fn file_docs(
    program: &hew_parser::ast::Program,
    name: &str,
    file: &std::path::Path,
) -> DocModule {
    let mut module = extract_docs(program, name);
    if !matches!(
        file.file_stem().and_then(|s| s.to_str()),
        Some("builtins" | "stream")
    ) {
        return module;
    }
    let roots = stdlib_search_paths();
    let Some(owner) = ["std.builtins", "std.stream"]
        .into_iter()
        .find(|owner| is_canonical_stdlib_module_source(file, owner, &roots))
    else {
        return module;
    };
    for (receiver, signatures) in hew_types::check::compiler_methods() {
        let home = receiver
            .named_builtin()
            .and_then(hew_types::BuiltinType::source_declaration_path)
            .unwrap_or("std.builtins");
        if home != owner {
            continue;
        }
        let target = receiver.user_facing().to_string();
        let methods = signatures
            .into_iter()
            .filter_map(|(name, sig)| {
                if module.impls.iter().any(|block| {
                    block.target == target && block.methods.iter().any(|method| method.name == name)
                }) {
                    return None;
                }
                Some(DocMethod {
                    signature: hew_analysis::hover::format_fn_signature_inline(&name, &sig),
                    name,
                    doc: sig.doc_comment,
                })
            })
            .collect::<Vec<_>>();
        if !methods.is_empty() {
            module.impls.push(DocImpl {
                signature: format!("impl {target}"),
                target,
                methods,
                doc: None,
            });
        }
    }
    module
}
