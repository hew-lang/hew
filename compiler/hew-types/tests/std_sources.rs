//! Rules that every standard library source file keeps.

use std::path::{Path, PathBuf};

use hew_parser::ast::{Item, TypeBodyItem, TypeExpr};
use hew_types::ffi_contracts::extern_ownership_contract;
use hew_types::runtime_call::AsyncIoOp;

fn hew_sources(dir: &Path, out: &mut Vec<PathBuf>) {
    for entry in std::fs::read_dir(dir).expect("read std directory") {
        let path = entry.expect("std directory entry").path();
        if path.is_dir() {
            hew_sources(&path, out);
        } else if path.extension().is_some_and(|ext| ext == "hew") {
            out.push(path);
        }
    }
}

fn std_files() -> Vec<PathBuf> {
    let std_root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../std");
    let mut files = Vec::new();
    hew_sources(&std_root, &mut files);
    files.sort();
    files
}

fn declared_std_externs() -> Vec<(String, PathBuf)> {
    let mut externs = Vec::new();
    for file in std_files() {
        let source = std::fs::read_to_string(&file).expect("read std source");
        let parsed = hew_parser::parse(&source);
        for (item, _) in &parsed.program.items {
            if let Item::ExternBlock(block) = item {
                if block.abi != "C" {
                    continue;
                }
                for function in &block.functions {
                    externs.push((function.name.to_string(), file.clone()));
                }
            }
        }
    }
    externs
}

/// Every `extern "C"` function the standard library declares carries exactly
/// one FFI ownership row. The generated contract table is the sole
/// ownership authority for std externs, so a declaration without a row would
/// leave its parameters and result undecided at every call.
#[test]
fn every_std_extern_has_an_ownership_row() {
    let externs = declared_std_externs();
    assert!(
        !externs.is_empty(),
        "the std walk found no extern declarations"
    );
    let missing: Vec<String> = externs
        .iter()
        // A native I/O operation takes its ownership from its operation
        // contract; standard input has no synchronous export to row.
        .filter(|(symbol, _)| AsyncIoOp::from_c_symbol(symbol).is_none())
        .filter(|(symbol, _)| !extern_ownership_contract(symbol).is_contract())
        .map(|(symbol, file)| format!("{symbol} ({})", file.display()))
        .collect();
    assert!(
        missing.is_empty(),
        "std extern declarations with no ownership row in \
         scripts/runtime-export-classification.toml:\n{}",
        missing.join("\n")
    );
}

/// Whose text a program prints to its own users, who never see the variant.
const PROSE_ERRORS: [&str; 1] = ["std/cli.hew ParseError"];

/// The first string literal of the arm that matches `variant`, or `None` when
/// `fmt` names no such arm.
fn first_literal<'a>(fmt: &'a str, variant: &str) -> Option<&'a str> {
    let pattern = format!(".{variant}");
    let (_, arm) = fmt.match_indices(&pattern).find_map(|(at, _)| {
        let rest = &fmt[at + pattern.len()..];
        let whole = !rest.starts_with(|next: char| next.is_alphanumeric() || next == '_');
        whole.then(|| rest.split_once("=>")).flatten()
    })?;
    arm.split('"').nth(1)
}

/// An error's text names its variant first (HEW-STD-SPEC 2.2). The compiler's
/// own `Display` for an enum does so; this holds a hand-written one to it.
#[test]
fn every_std_error_names_its_variant_first() {
    let mut checked = 0;
    let mut wrong = Vec::new();
    for file in std_files() {
        let source = std::fs::read_to_string(&file).expect("read std source");
        let program = hew_parser::parse(&source).program;
        let written = |trait_name: &str, target: &str| {
            program.items.iter().find_map(|(item, _)| match item {
                Item::Impl(block)
                    if block
                        .trait_bound
                        .as_ref()
                        .is_some_and(|bound| bound.path.to_string() == trait_name)
                        && matches!(&block.target_type.0, TypeExpr::Named { path, .. } if path.to_string() == target) =>
                {
                    Some(block)
                }
                _ => None,
            })
        };
        for (item, _) in &program.items {
            let Item::TypeDecl(declaration) = item else {
                continue;
            };
            let name = declaration.name.to_string();
            let (Some(_), Some(display)) = (written("Error", &name), written("Display", &name))
            else {
                continue;
            };
            let shown = file.to_string_lossy();
            let shown = &shown[shown.rfind("../").map_or(0, |at| at + 3)..];
            let label = format!("{} {name}", shown.replace('\\', "/"));
            if PROSE_ERRORS.contains(&label.as_str()) {
                continue;
            }
            let fmt = &source[display.methods[0].fn_span.clone()];
            for member in &declaration.body {
                let TypeBodyItem::Variant(variant) = member else {
                    continue;
                };
                checked += 1;
                let variant = variant.name.to_string();
                let text = first_literal(fmt, &variant).unwrap_or("");
                let named = text
                    .strip_prefix(&variant)
                    .is_some_and(|rest| rest.is_empty() || rest.starts_with([':', '(']));
                if !named {
                    wrong.push(format!("{label}.{variant}: {text:?}"));
                }
            }
        }
    }
    assert!(checked > 100, "found only {checked} error variants");
    assert!(
        wrong.is_empty(),
        "start each text with the variant's name:\n{}",
        wrong.join("\n")
    );
}
