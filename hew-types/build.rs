//! Build script for hew-types.
//!
//! Generates compiler facts whose readable authority is stdlib `.hew` source.

use std::collections::BTreeMap;
use std::fmt::Write as _;
use std::fs;
use std::path::{Path, PathBuf};

#[path = "src/stdlib_authority/codegen.rs"]
mod authority_codegen;
#[path = "src/stdlib_authority/extract.rs"]
mod authority_extract;
#[path = "build_support/runtime_declarations.rs"]
mod runtime_declarations;

use authority_codegen::{derive_builtin_enums, derive_monitor_ref_projection, AuthoritySource};

include!("src/lang_item_table.rs");

macro_rules! define_lang_item_variant_lookup {
    ($($variant:ident => $key:literal,)*) => {
        fn lang_item_variant(key: &str) -> Option<&'static str> {
            match key {
                $($key => Some(stringify!($variant)),)*
                _ => None,
            }
        }
    };
}

for_each_lang_item!(define_lang_item_variant_lookup);

// This parser remains physically owned by the FFI-contract producer while the
// typed table now lives at the lowest shared compiler layer. The parser
// hardening test includes the same source, so it exercises this exact producer.
include!("../hew-mir/build_support/ownership_contract_parse.rs");

fn main() {
    let manifest_dir =
        PathBuf::from(std::env::var("CARGO_MANIFEST_DIR").expect("CARGO_MANIFEST_DIR not set"));
    let repo_root = manifest_dir
        .parent()
        .expect("hew-types should be in repo root");

    let ffi_contracts_path = repo_root.join("scripts/runtime-export-classification.toml");
    println!("cargo:rerun-if-changed={}", ffi_contracts_path.display());

    let substrate_texts: Vec<(authority_extract::StdlibRoot, &'static str, String)> =
        authority_extract::SUBSTRATE_SPECS
            .iter()
            .map(|&(root, rel_path)| {
                let full_path = repo_root.join(rel_path);
                println!("cargo:rerun-if-changed={}", full_path.display());
                let text = fs::read_to_string(&full_path).unwrap_or_else(|error| {
                    panic!("failed to read {}: {error}", full_path.display());
                });
                (root, rel_path, text)
            })
            .collect();
    let substrate_sources: Vec<authority_extract::AuthoritySource<'_>> = substrate_texts
        .iter()
        .map(|(root, rel_path, text)| {
            authority_extract::AuthoritySource::embedded(*root, rel_path, text)
        })
        .collect();
    let extracted_authority =
        authority_extract::extract_stdlib_authority(&substrate_sources, lang_item_variant)
            .unwrap_or_else(|error| panic!("failed to precompute stdlib authority: {error}"));

    let find_codegen_source =
        |target_root: authority_extract::StdlibRoot, module: &'static str| -> AuthoritySource<'_> {
            let (_, rel_path, text) = substrate_texts
                .iter()
                .find(|(root, _, _)| *root == target_root)
                .expect("substrate source must be present");
            AuthoritySource {
                module,
                path: rel_path,
                source: text,
            }
        };
    let builtins = find_codegen_source(authority_extract::StdlibRoot::Builtins, "std.builtins");
    let failure = find_codegen_source(authority_extract::StdlibRoot::Failure, "std.failure");
    let link_monitor = find_codegen_source(
        authority_extract::StdlibRoot::LinkMonitor,
        "std.link_monitor",
    );
    let enums = derive_builtin_enums(&[builtins, failure, link_monitor])
        .unwrap_or_else(|error| panic!("failed to derive builtin enum ABI facts: {error}"));
    let monitor_projection = derive_monitor_ref_projection(builtins, link_monitor)
        .unwrap_or_else(|error| panic!("failed to derive monitor prelude projection: {error}"));

    let out_dir = PathBuf::from(std::env::var("OUT_DIR").expect("OUT_DIR not set"));
    let declared_exports = runtime_declarations::generate(repo_root, &out_dir);
    fs::write(
        out_dir.join("stdlib_authority.rs"),
        render_stdlib_authority(&extracted_authority),
    )
    .expect("write generated stdlib authority tables");
    fs::write(
        out_dir.join("shipped_std.rs"),
        shipped_std_digests(&repo_root.join("std")),
    )
    .expect("write generated std digests");
    fs::write(
        out_dir.join("builtin_enums.rs"),
        render_builtin_enums(&enums),
    )
    .expect("write generated builtin enum catalog");
    fs::write(out_dir.join("monitor_ref.hew"), monitor_projection)
        .expect("write generated monitor prelude projection");
    let mut contracts = toml_ownership_contracts(&ffi_contracts_path);
    for (symbol, row) in parse_ownership_contracts(&declared_exports) {
        assert!(
            contracts.insert(symbol.clone(), row).is_none(),
            "declaration-owned runtime contract {symbol} is duplicated in classification TOML"
        );
    }
    generate_ffi_ownership_table(&contracts, &out_dir);
}

/// The SHA-256 of every standard-library source, sorted for a binary search.
fn shipped_std_digests(std: &Path) -> String {
    use sha2::{Digest, Sha256};

    let mut digests = Vec::<[u8; 32]>::new();
    let mut pending = vec![std.to_owned()];
    while let Some(path) = pending.pop() {
        if path.is_dir() {
            // Cargo watches a directory for added and removed files.
            println!("cargo:rerun-if-changed={}", path.display());
            let entries = fs::read_dir(&path)
                .unwrap_or_else(|error| panic!("failed to list {}: {error}", path.display()));
            pending.extend(entries.map(|entry| entry.expect("read std entry").path()));
        } else if path.extension().is_some_and(|extension| extension == "hew") {
            println!("cargo:rerun-if-changed={}", path.display());
            let text = fs::read(&path)
                .unwrap_or_else(|error| panic!("failed to read {}: {error}", path.display()));
            digests.push(Sha256::digest(text).into());
        }
    }
    digests.sort_unstable();
    format!(
        "const SHIPPED_STD: [[u8; 32]; {}] = {digests:?};\n",
        digests.len()
    )
}

fn toml_ownership_contracts(path: &Path) -> BTreeMap<String, ContractRow> {
    let source = fs::read_to_string(path).expect("read FFI classification TOML");
    parse_ownership_contracts(&source)
}

fn generate_ffi_ownership_table(contracts: &BTreeMap<String, ContractRow>, out_dir: &Path) {
    let mut generated = String::from(
        "// Generated from stdlib runtime declarations and remaining FFI classification rows.\n\
         // Edit the owning .hew declaration or the remaining TOML contract row.\n\
         pub static FFI_OWNERSHIP_CONTRACTS: &[(&str, ExternOwnershipContract)] = &[\n",
    );
    for (symbol, row) in contracts {
        let params = row
            .params
            .iter()
            .map(|param| match param.as_str() {
                "borrow" => "ExternParamOwnership::Borrow",
                "consume" => "ExternParamOwnership::Consume",
                "retain" => "ExternParamOwnership::Retain",
                other => panic!("unmapped param ownership: {other}"),
            })
            .collect::<Vec<_>>()
            .join(", ");
        let resource_param_types = row
            .resource_param_types
            .iter()
            .map(|resource_type| format!("\"{resource_type}\""))
            .collect::<Vec<_>>()
            .join(", ");
        let resource_result_type = row
            .resource_result_type
            .as_ref()
            .map_or_else(|| "None".to_string(), |ty| format!("Some(\"{ty}\")"));
        let result = match row.result.as_str() {
            "fresh" => "ExternResultOwnership::Fresh",
            "retained" => "ExternResultOwnership::Retained",
            "owned" => "ExternResultOwnership::Owned",
            "borrowed" => "ExternResultOwnership::Borrowed",
            "none" => "ExternResultOwnership::None",
            other => panic!("unmapped result ownership: {other}"),
        };
        let depth = match row.discharge_depth.as_str() {
            "shallow" => "ReleaseDischargeDepth::Shallow",
            "deep" => "ReleaseDischargeDepth::Deep",
            "none" => "ReleaseDischargeDepth::None",
            other => panic!("unmapped discharge depth: {other}"),
        };
        let retention = match row.result_retention.as_str() {
            "transferred" => "ExternResultRetention::Transferred",
            "shared-refcount" => "ExternResultRetention::SharedRefcount",
            "resource-transfer" => "ExternResultRetention::ResourceTransfer",
            "" => "ExternResultRetention::Unspecified",
            other => panic!("unmapped result retention: {other}"),
        };
        writeln!(
            generated,
            "    (\"{symbol}\", ExternOwnershipContract {{ params: &[{params}], resource_param_types: &[{resource_param_types}], \
             resource_result_type: {resource_result_type}, result: {result}, release_symbol: \"{}\", discharge_depth: {depth}, \
             result_retention: {retention} }}),",
            row.release_symbol
        )
        .expect("write generated contract row");
    }
    generated.push_str("];\n");
    fs::write(out_dir.join("ffi_ownership_contracts.rs"), generated)
        .expect("write generated FFI ownership table");
}

fn render_stdlib_authority(
    authority: &authority_extract::ExtractedAuthority<&'static str>,
) -> String {
    let mut output = String::from(
        "// @generated by hew-types/build.rs from stdlib substrate .hew declarations.\n\n",
    );
    output.push_str(
        "const PRECOMPUTED_LANG_ITEMS: &[(LangItem, StdlibRoot, &str, AuthorityDeclarationKind)] = &[\n",
    );
    for (variant, binding) in &authority.lang_items {
        writeln!(
            output,
            "    (LangItem::{variant}, StdlibRoot::{:?}, {:?}, AuthorityDeclarationKind::{:?}),",
            binding.root, binding.declaration, binding.kind
        )
        .unwrap();
    }
    output.push_str("];\n\n");

    output.push_str(
        "const PRECOMPUTED_EXTERN_RUNTIME_CAPABILITIES: &[(&str, StdlibRoot, &str, AuthorityDeclarationKind, ExternRuntimeCapability)] = &[\n",
    );
    for (qualified, entry) in &authority.extern_runtime_capabilities {
        writeln!(
            output,
            "    ({qualified:?}, StdlibRoot::{:?}, {:?}, AuthorityDeclarationKind::{:?}, ExternRuntimeCapability::{:?}),",
            entry.binding.root, entry.binding.declaration, entry.binding.kind, entry.capability
        )
        .unwrap();
    }
    output.push_str("];\n\n");

    output.push_str(
        "const PRECOMPUTED_ENUM_VARIANT_ORDERS: &[(&str, StdlibRoot, &str, &[&str])] = &[\n",
    );
    for (qualified, order) in &authority.enum_variant_orders {
        let variants = order
            .variants
            .iter()
            .map(|variant| format!("{variant:?}"))
            .collect::<Vec<_>>()
            .join(", ");
        writeln!(
            output,
            "    ({qualified:?}, StdlibRoot::{:?}, {:?}, &[{variants}]),",
            order.root, order.declaration
        )
        .unwrap();
    }
    output.push_str("];\n\n");

    output.push_str("const PRECOMPUTED_PRELUDE_EXPORTS: &[(&str, &str, Option<&str>)] = &[\n");
    for export in &authority.prelude_exports {
        let alias = export
            .alias
            .as_deref()
            .map_or_else(|| "None".to_string(), |alias| format!("Some({alias:?})"));
        writeln!(
            output,
            "    ({:?}, {:?}, {alias}),",
            export.module, export.name
        )
        .unwrap();
    }
    output.push_str("];\n");
    output
}

fn render_builtin_enums(enums: &[authority_codegen::DerivedBuiltinEnum]) -> String {
    let mut output =
        String::from("// @generated by hew-types/build.rs from stdlib .hew declarations.\n");
    for enum_fact in enums {
        let upper = screaming_snake(enum_fact.name);
        let variants_const = format!("{upper}_VARIANTS");
        let variant_names_const = format!("{upper}_VARIANT_NAMES");
        writeln!(
            output,
            "const {variants_const}: &[BuiltinMonomorphicEnumVariant] = &["
        )
        .unwrap();
        for variant in &enum_fact.variants {
            let payload = variant
                .payload
                .iter()
                .map(|field| format!("BuiltinEnumPayload::{field}"))
                .collect::<Vec<_>>()
                .join(", ");
            writeln!(
                output,
                "    BuiltinMonomorphicEnumVariant {{ name: {:?}, payload: &[{payload}] }},",
                variant.name
            )
            .unwrap();
        }
        output.push_str("];\n\n");
        writeln!(output, "const {variant_names_const}: &[&str] = &[").unwrap();
        for variant in &enum_fact.variants {
            writeln!(output, "    {:?},", variant.name).unwrap();
        }
        output.push_str("];\n\n");
    }
    output.push_str("const DERIVED_MONOMORPHIC_BUILTIN_ENUMS: &[BuiltinMonomorphicEnum] = &[\n");
    for enum_fact in enums {
        let upper = screaming_snake(enum_fact.name);
        let variants_const = format!("{upper}_VARIANTS");
        let variant_names_const = format!("{upper}_VARIANT_NAMES");
        writeln!(
            output,
            "    BuiltinMonomorphicEnum {{ owner: {:?}, name: {:?}, canonical_name: {:?}, variants: {variants_const}, variant_names: {variant_names_const}, suppress_from_sandbox_emit: {} }},",
            enum_fact.owner,
            enum_fact.name,
            enum_fact.canonical_name,
            enum_fact.suppress_from_sandbox_emit
        )
        .unwrap();
    }
    output.push_str("];\n");
    output
}

fn screaming_snake(name: &str) -> String {
    let mut output = String::new();
    for (index, ch) in name.chars().enumerate() {
        if index > 0 && ch.is_ascii_uppercase() {
            output.push('_');
        }
        output.push(ch.to_ascii_uppercase());
    }
    output
}
