//! The standard library as `hew explain` sees it: one entry for each module
//! and each public declaration, read from the sources this toolchain ships.

use std::fmt::Write as _;
use std::path::Path;

use crate::doc::extract::{DocMethod, DocModule};

/// Where the published reference lives. Each module page is `<base>/<module>`.
const REFERENCE_URL: &str = "https://docs.hew.sh";

/// Declarations every program sees without an import.
const ALWAYS_IN_SCOPE: &str = "std.builtins";

/// One module or public declaration.
#[derive(Clone, Debug)]
pub struct Entry {
    /// The full dotted path, such as `std.encoding.value.Value.get`.
    pub path: String,
    /// The dotted path of the module that declares it.
    pub module: String,
    pub kind: &'static str,
    /// The declaration as written; empty for a module.
    pub signature: String,
    pub doc: String,
}

impl Entry {
    pub fn summary(&self) -> String {
        self.doc
            .lines()
            .map(str::trim)
            .skip_while(|line| line.is_empty() || line.starts_with('#'))
            .take_while(|line| !line.is_empty())
            .collect::<Vec<_>>()
            .join(" ")
    }

    pub fn url(&self) -> String {
        format!("{REFERENCE_URL}/{}", self.module)
    }

    pub fn markdown(&self) -> String {
        let mut out = String::new();
        if !self.signature.is_empty() {
            out.push_str("```hew\n");
            out.push_str(&self.signature);
            out.push_str("\n```\n\n");
            if self.module == ALWAYS_IN_SCOPE {
                out.push_str("Available without an import.\n\n");
            } else {
                let _ = write!(out, "Declared in `{}`.\n\n", self.module);
            }
        }
        out.push_str(self.doc.trim());
        out
    }

    /// Whether `query` names this entry: its full path, or the end of it at a
    /// dot, so `Vec.push`, `csv.parse` and `parse` all work.
    pub fn is_named(&self, query: &str) -> bool {
        self.path
            .strip_suffix(query)
            .is_some_and(|rest| rest.is_empty() || rest.ends_with('.'))
    }
}

/// Every module and declaration of the shipped standard library, by path.
pub fn entries() -> Vec<Entry> {
    let mut entries = Vec::new();
    for root in hew_types::module_registry::stdlib_search_paths() {
        let std = root.join("std");
        if !std.is_dir() {
            continue;
        }
        let mut files = Vec::new();
        crate::doc::collect_hew_files(&std, &mut files);
        for file in files {
            collect_file(&file, &std, &mut entries);
        }
        break;
    }
    entries.sort_by(|a: &Entry, b| a.path.cmp(&b.path));
    entries.dedup_by(|a, b| a.path == b.path && a.signature == b.signature);
    entries
}

fn collect_file(file: &Path, std: &Path, entries: &mut Vec<Entry>) {
    let is_test = file
        .file_stem()
        .and_then(|stem| stem.to_str())
        .is_some_and(|stem| stem.ends_with("_test"));
    if is_test {
        return;
    }
    let Ok(source) = std::fs::read_to_string(file) else {
        return;
    };
    let name = crate::doc::derive_module_name_with_root(file, std, "std").replace("::", ".");
    collect_module(
        &crate::doc::provided::file_docs(&hew_parser::parse(&source).program, &name, file),
        entries,
    );
}

fn collect_module(module: &DocModule, entries: &mut Vec<Entry>) {
    let mut add = |path: &str, kind, signature: String, doc: Option<&String>| {
        entries.push(Entry {
            path: if path.is_empty() {
                module.name.clone()
            } else {
                format!("{}.{path}", module.name)
            },
            module: module.name.clone(),
            kind,
            signature,
            doc: doc.cloned().unwrap_or_default(),
        });
    };
    add("", "module", String::new(), module.doc.as_ref());
    for function in &module.functions {
        add(
            &function.name,
            "function",
            function.signature.clone(),
            function.doc.as_ref(),
        );
    }
    for constant in &module.consts {
        let signature = format!(
            "{}const {}: {} = {};",
            constant.visibility, constant.name, constant.ty, constant.value
        );
        add(&constant.name, "constant", signature, constant.doc.as_ref());
    }
    for alias in &module.type_aliases {
        let signature = format!("{}type {} = {};", alias.visibility, alias.name, alias.ty);
        add(&alias.name, "type", signature, alias.doc.as_ref());
    }
    for ty in &module.types {
        let keyword = if ty.kind == "enum" { "enum" } else { "type" };
        let members: Vec<String> = if ty.kind == "enum" {
            ty.variants
                .iter()
                .map(|variant| format!("{}{};", variant.name, variant.shape))
                .collect()
        } else {
            ty.fields
                .iter()
                .map(|field| format!("{}: {},", field.name, field.ty))
                .collect()
        };
        add(
            &ty.name,
            "type",
            block(&format!("pub {keyword} {}", ty.name), &members),
            ty.doc.as_ref(),
        );
    }
    for actor in &module.actors {
        let handlers: Vec<String> = actor
            .handlers
            .iter()
            .map(|handler| format!("{};", handler.signature))
            .collect();
        add(
            &actor.name,
            "actor",
            block(&format!("pub actor {}", actor.name), &handlers),
            actor.doc.as_ref(),
        );
        add_methods(&mut add, &actor.name, &actor.handlers);
    }
    for machine in &module.machines {
        add(&machine.name, "machine", machine.signature.clone(), None);
    }
    for item in &module.traits {
        if item.is_public {
            let methods: Vec<String> = item
                .methods
                .iter()
                .map(|method| format!("{};", method.signature))
                .collect();
            add(
                &item.name,
                "trait",
                block(&format!("pub trait {}", item.name), &methods),
                item.doc.as_ref(),
            );
            add_methods(&mut add, &item.name, &item.methods);
        } else {
            // A private trait only carries the methods of the types that
            // implement it.
            for target in &item.implementation_targets {
                add_methods(&mut add, type_name(target), &item.methods);
            }
        }
    }
    for implementation in &module.impls {
        add_methods(
            &mut add,
            type_name(&implementation.target),
            &implementation.methods,
        );
    }
}

fn add_methods(
    add: &mut impl FnMut(&str, &'static str, String, Option<&String>),
    owner: &str,
    methods: &[DocMethod],
) {
    for method in methods {
        add(
            &format!("{owner}.{}", method.name),
            "method",
            method.signature.clone(),
            method.doc.as_ref(),
        );
    }
}

/// `Vec<T>` is documented as `Vec`.
fn type_name(target: &str) -> &str {
    target.split('<').next().unwrap_or(target)
}

fn block(head: &str, members: &[String]) -> String {
    if members.is_empty() {
        return format!("{head} {{ }}");
    }
    format!("{head} {{\n    {}\n}}", members.join("\n    "))
}
