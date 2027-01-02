//! Find every stable diagnostic code the toolchain can emit.
//!
//! A code is an `E_` identifier (`E_OWN_USE_AFTER_MOVE`) that appears in a
//! string literal of shipped Rust source: the checkers spell codes inline in
//! their messages (`"E_FOO: ..."`, `"... [E_FOO]"`) or pass them as values.
//! Test code, comments and attributes are skipped, so a code mentioned only
//! in a doc comment or an assertion does not count.

use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::path::{Path, PathBuf};

use syn::visit::Visit;

/// Crates whose source is not part of the shipped toolchain.
const SKIPPED_CRATES: &[&str] = &["xtask", "hew-testutil"];

/// Every code, with the files that spell it.
pub fn emitted_codes(root: &Path) -> crate::Result<BTreeMap<String, BTreeSet<PathBuf>>> {
    let mut files = Vec::new();
    for member in workspace_members(root)? {
        if SKIPPED_CRATES.contains(&member.as_str()) {
            continue;
        }
        collect_rust_files(&root.join(&member).join("src"), &mut files)?;
    }
    files.sort();

    let mut test_only = BTreeSet::new();
    let mut parsed = Vec::new();
    for path in files {
        let source =
            fs::read_to_string(&path).map_err(|error| format!("{}: {error}", path.display()))?;
        let file = syn::parse_file(&source)
            .map_err(|error| format!("{}: cannot parse: {error}", path.display()))?;
        for name in test_module_declarations(&file) {
            test_only.extend(module_file_candidates(&path, &name));
        }
        parsed.push((path, file));
    }

    let mut codes: BTreeMap<String, BTreeSet<PathBuf>> = BTreeMap::new();
    for (path, file) in parsed {
        if test_only.contains(&path) || is_test_path(&path) {
            continue;
        }
        let mut collector = Collector::default();
        collector.visit_file(&file);
        let relative = path.strip_prefix(root).unwrap_or(&path).to_path_buf();
        for code in collector.codes {
            codes.entry(code).or_default().insert(relative.clone());
        }
    }
    Ok(codes)
}

fn workspace_members(root: &Path) -> crate::Result<Vec<String>> {
    let manifest = fs::read_to_string(root.join("Cargo.toml"))
        .map_err(|error| format!("Cargo.toml: {error}"))?;
    let value: toml::Value =
        toml::from_str(&manifest).map_err(|error| format!("Cargo.toml: {error}"))?;
    Ok(value["workspace"]["members"]
        .as_array()
        .ok_or("Cargo.toml has no [workspace] members")?
        .iter()
        .filter_map(|member| member.as_str().map(str::to_string))
        .collect())
}

fn collect_rust_files(directory: &Path, files: &mut Vec<PathBuf>) -> crate::Result<()> {
    let Ok(entries) = fs::read_dir(directory) else {
        return Ok(());
    };
    for entry in entries {
        let path = entry
            .map_err(|error| format!("{}: {error}", directory.display()))?
            .path();
        if path.is_dir() {
            collect_rust_files(&path, files)?;
        } else if path.extension().is_some_and(|ext| ext == "rs") {
            files.push(path);
        }
    }
    Ok(())
}

fn is_test_path(path: &Path) -> bool {
    path.components().any(|part| part.as_os_str() == "tests")
        || path
            .file_stem()
            .and_then(|stem| stem.to_str())
            .is_some_and(|stem| stem == "tests" || stem.ends_with("_tests"))
}

fn is_test_attribute(attribute: &syn::Attribute) -> bool {
    let path = attribute.path();
    if path.is_ident("test") {
        return true;
    }
    if path.is_ident("cfg") {
        return attribute
            .parse_args::<syn::Meta>()
            .is_ok_and(|meta| meta.path().is_ident("test"));
    }
    false
}

/// Names of `#[cfg(test)] mod name;` declarations, whose files hold tests.
fn test_module_declarations(file: &syn::File) -> Vec<String> {
    let mut names = Vec::new();
    for item in &file.items {
        if let syn::Item::Mod(module) = item {
            if module.content.is_none() && module.attrs.iter().any(is_test_attribute) {
                names.push(module.ident.to_string());
            }
        }
    }
    names
}

fn module_file_candidates(parent: &Path, name: &str) -> [PathBuf; 2] {
    let directory = parent.parent().unwrap_or(Path::new(""));
    let stem = parent
        .file_stem()
        .and_then(|stem| stem.to_str())
        .unwrap_or("");
    let base = if matches!(stem, "mod" | "lib" | "main") {
        directory.to_path_buf()
    } else {
        directory.join(stem)
    };
    [
        base.join(format!("{name}.rs")),
        base.join(name).join("mod.rs"),
    ]
}

#[derive(Default)]
struct Collector {
    codes: BTreeSet<String>,
}

impl Collector {
    fn scan(&mut self, text: &str) {
        let bytes = text.as_bytes();
        let mut index = 0;
        while let Some(offset) = text[index..].find("E_") {
            let start = index + offset;
            index = start + 2;
            if start > 0 && is_code_byte(bytes[start - 1]) {
                continue;
            }
            let mut end = start + 2;
            while end < bytes.len() && is_code_byte(bytes[end]) {
                end += 1;
            }
            let code = &text[start..end];
            if is_code(code) {
                self.codes.insert(code.to_string());
            }
            index = end;
        }
    }

    fn scan_tokens(&mut self, tokens: proc_macro2::TokenStream) {
        for token in tokens {
            match token {
                proc_macro2::TokenTree::Literal(literal) => {
                    if let Ok(text) = syn::parse_str::<syn::LitStr>(&literal.to_string()) {
                        self.scan(&text.value());
                    }
                }
                proc_macro2::TokenTree::Group(group) => self.scan_tokens(group.stream()),
                _ => {}
            }
        }
    }
}

fn is_code_byte(byte: u8) -> bool {
    byte.is_ascii_uppercase() || byte.is_ascii_digit() || byte == b'_'
}

/// `E_` followed by upper-case words: at least one letter after the prefix,
/// not ending in `_`.
fn is_code(text: &str) -> bool {
    text.strip_prefix("E_").is_some_and(|rest| {
        rest.bytes()
            .next()
            .is_some_and(|byte| byte.is_ascii_uppercase())
            && !rest.ends_with('_')
            && rest.bytes().all(is_code_byte)
    })
}

impl<'ast> Visit<'ast> for Collector {
    // Doc comments and other attributes are not emitted text.
    fn visit_attribute(&mut self, _attribute: &'ast syn::Attribute) {}

    fn visit_item_fn(&mut self, function: &'ast syn::ItemFn) {
        if !function.attrs.iter().any(is_test_attribute) {
            syn::visit::visit_item_fn(self, function);
        }
    }

    fn visit_impl_item_fn(&mut self, function: &'ast syn::ImplItemFn) {
        if !function.attrs.iter().any(is_test_attribute) {
            syn::visit::visit_impl_item_fn(self, function);
        }
    }

    fn visit_item_mod(&mut self, module: &'ast syn::ItemMod) {
        if !module.attrs.iter().any(is_test_attribute) {
            syn::visit::visit_item_mod(self, module);
        }
    }

    fn visit_lit_str(&mut self, literal: &'ast syn::LitStr) {
        self.scan(&literal.value());
    }

    fn visit_macro(&mut self, mac: &'ast syn::Macro) {
        self.scan_tokens(mac.tokens.clone());
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn codes(source: &str) -> BTreeSet<String> {
        let mut collector = Collector::default();
        collector.visit_file(&syn::parse_file(source).unwrap());
        collector.codes
    }

    #[test]
    fn finds_codes_in_literals_and_macro_arguments() {
        let found = codes(
            r#"
            /// Mentions E_IN_DOC.
            fn emit() {
                let _ = "E_PLAIN";
                let _ = format!("E_INLINE: message {}", 1);
                let _ = format!("message [E_TRAILING]");
                let _ = "NOT_E_PREFIXED and E_ and E_LOWER_x";
            }
            #[test]
            fn check() { let _ = "E_IN_TEST"; }
            #[cfg(test)]
            mod tests { const C: &str = "E_IN_TEST_MODULE"; }
            "#,
        );
        assert_eq!(
            found.into_iter().collect::<Vec<_>>(),
            ["E_INLINE", "E_PLAIN", "E_TRAILING"]
        );
    }
}
