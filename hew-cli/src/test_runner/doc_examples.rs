//! Executable documentation examples for `hew test --doc`.

use std::collections::HashMap;
use std::path::{Path, PathBuf};

use super::discovery::{self, DocTest, TestCase};

pub struct PreparedDocTests {
    pub tests: Vec<TestCase>,
    _generated: crate::owned_temp::OwnedTempDir,
}

struct Fence {
    lines: std::ops::Range<usize>,
    code: String,
    item: String,
    ignored: bool,
    no_run: bool,
    expected_stdout: Option<String>,
}

pub fn prepare(paths: &[String]) -> Result<PreparedDocTests, String> {
    let generated = crate::owned_temp::OwnedTempDir::create("hew_doc_tests_")
        .map_err(|error| format!("create doc test directory: {error}"))?;
    let root = std::env::current_dir()
        .and_then(|path| path.canonicalize())
        .map_err(|error| format!("resolve test directory: {error}"))?;
    let mut files = Vec::new();
    for requested in paths {
        collect_files(Path::new(requested), &mut files)?;
    }
    files.sort();
    files.dedup();
    // Doc tests compile against the default std roots, as `hew test` does.
    let options = hew_compile::FrontendOptions::default();

    let mut tests = Vec::new();
    for file in files {
        let origin = file
            .canonicalize()
            .map_err(|error| format!("resolve {}: {error}", file.display()))?;
        let source_dir = origin.parent().unwrap_or(&root);
        let project_dir = source_dir
            .ancestors()
            .find(|dir| dir.join("hew.toml").is_file())
            .unwrap_or(source_dir);
        let source = std::fs::read_to_string(&file)
            .map_err(|error| format!("read {}: {error}", file.display()))?;
        let fences = extract_fences(&source, file.extension().is_some_and(|ext| ext == "hew"));
        let mut by_item = HashMap::<String, usize>::new();
        for fence in fences {
            let number = by_item.entry(fence.item.clone()).or_default();
            *number += 1;
            let relative = file
                .strip_prefix(&root)
                .unwrap_or(&file)
                .to_string_lossy()
                .replace('\\', "/");
            let identity = format!("{relative}::doc({})#{}", fence.item, number);
            let selector = format!("{}::doc({})#{}", file.display(), fence.item, number);
            let generated_path = generated.path().join(format!("doc_{}.hew", tests.len()));
            let entry_name = format!("__hew_doc_example_{}", tests.len());
            let (generated_source, inline) =
                example_source(&source, &fence, &file, &entry_name, &options);
            let path = if inline {
                origin.display().to_string()
            } else {
                std::fs::write(&generated_path, &generated_source)
                    .map_err(|error| format!("write {}: {error}", generated_path.display()))?;
                generated_path.display().to_string()
            };
            let discover = |source| {
                discovery::Discovery::default()
                    .source(&path, source, false, Some(project_dir))
                    .map_err(|error| error.message)
            };
            let mut discovered = discover(generated_source)?;
            let parse_error = discovered
                .parse_errors
                .iter()
                .find(|error| error.severity == hew_parser::Severity::Error)
                .map(|error| format!("{identity}: {}", error.message));
            if parse_error.is_some() {
                discovered = discover(format!("#[test]\nfn {entry_name}() {{}}\n"))?;
            }
            let mut test = discovered
                .tests
                .into_iter()
                .rfind(|test| test.name == entry_name)
                .ok_or_else(|| format!("{identity}: generated doc test has no entry"))?;
            test.ignored = fence.ignored;
            test.doc = Some(DocTest {
                identity,
                overlay: inline.then(|| discovered.source.into()),
                selector,
                origin: file.display().to_string(),
                project_dir: project_dir.to_path_buf(),
                expected_stdout: fence.expected_stdout,
                no_run: fence.no_run,
                parse_error,
            });
            tests.push(test);
        }
    }
    Ok(PreparedDocTests {
        tests,
        _generated: generated,
    })
}

fn collect_files(path: &Path, files: &mut Vec<PathBuf>) -> Result<(), String> {
    if path.is_file() {
        if matches!(
            path.extension().and_then(|ext| ext.to_str()),
            Some("hew" | "md")
        ) {
            files.push(path.to_path_buf());
        }
        return Ok(());
    }
    let entries =
        std::fs::read_dir(path).map_err(|error| format!("read {}: {error}", path.display()))?;
    for entry in entries {
        let entry = entry.map_err(|error| format!("read directory entry: {error}"))?;
        let child = entry.path();
        let kind = entry
            .file_type()
            .map_err(|error| format!("inspect {}: {error}", child.display()))?;
        if kind.is_dir() {
            if !matches!(
                child.file_name().and_then(|name| name.to_str()),
                Some("target" | ".git" | "node_modules")
            ) {
                collect_files(&child, files)?;
            }
        } else if kind.is_file()
            && matches!(
                child.extension().and_then(|ext| ext.to_str()),
                Some("hew" | "md")
            )
        {
            files.push(child);
        }
    }
    Ok(())
}

fn extract_fences(source: &str, hew_source: bool) -> Vec<Fence> {
    let lines = source.lines().collect::<Vec<_>>();
    let mut fences = Vec::new();
    let mut index = 0;
    while index < lines.len() {
        let Some(line) = doc_line(lines[index], hew_source) else {
            index += 1;
            continue;
        };
        let marker = line.trim();
        let mode = marker.strip_prefix("```");
        let Some(mode) = mode else {
            index += 1;
            continue;
        };
        let (ignored, no_run) = match mode {
            "hew" | "" if hew_source || mode == "hew" => (false, false),
            "hew,ignore" => (true, false),
            "hew,no_run" => (false, true),
            _ => {
                index += 1;
                while index < lines.len() {
                    let Some(content) = doc_line(lines[index], hew_source) else {
                        break;
                    };
                    index += 1;
                    if content.trim() == "```" {
                        break;
                    }
                }
                continue;
            }
        };
        let opening = index;
        let item = if hew_source {
            enclosing_item(&lines, index)
        } else {
            "module".to_string()
        };
        index += 1;
        let mut code = String::new();
        while index < lines.len() {
            let Some(content) = doc_line(lines[index], hew_source) else {
                break;
            };
            if content.trim() == "```" {
                index += 1;
                break;
            }
            code.push_str(content);
            code.push('\n');
            index += 1;
        }
        let expected_stdout = expected_output(&code);
        fences.push(Fence {
            lines: opening..index,
            code,
            item,
            ignored,
            no_run,
            expected_stdout,
        });
    }
    fences
}

fn doc_line(line: &str, hew_source: bool) -> Option<&str> {
    if !hew_source {
        return Some(line);
    }
    let line = line.trim_start();
    line.strip_prefix("///")
        .or_else(|| line.strip_prefix("//!"))
        .map(|line| line.strip_prefix(' ').unwrap_or(line))
}

fn enclosing_item(lines: &[&str], fence_start: usize) -> String {
    if lines[fence_start].trim_start().starts_with("//!") {
        return "module".to_string();
    }
    for line in lines.iter().skip(fence_start + 1) {
        let line = line.trim();
        if line.starts_with("///") || line.starts_with("#[") || line.is_empty() {
            continue;
        }
        let tokens = line
            .split(|ch: char| !ch.is_alphanumeric() && ch != '_')
            .filter(|part| !part.is_empty())
            .collect::<Vec<_>>();
        if let Some(position) = tokens.iter().position(|token| {
            matches!(
                *token,
                "fn" | "struct" | "enum" | "actor" | "trait" | "record"
            )
        }) {
            if let Some(name) = tokens.get(position + 1) {
                return (*name).to_string();
            }
        }
        break;
    }
    "module".to_string()
}

fn expected_output(code: &str) -> Option<String> {
    let lines = code.lines().collect::<Vec<_>>();
    let start = lines.iter().position(|line| line.trim() == "// Output:")?;
    let output = lines[start + 1..]
        .iter()
        .take_while(|line| line.trim_start().starts_with("//"))
        .map(|line| {
            line.trim_start()
                .strip_prefix("//")
                .expect("output line begins with comment marker")
                .trim_start()
                .trim_end_matches('\r')
        })
        .collect::<Vec<_>>()
        .join("\n");
    Some(if output.is_empty() {
        output
    } else {
        format!("{output}\n")
    })
}

fn example_source(
    module: &str,
    fence: &Fence,
    path: &Path,
    entry_name: &str,
    options: &hew_compile::FrontendOptions,
) -> (String, bool) {
    if fence.ignored {
        return (format!("#[test]\nfn {entry_name}() {{}}\n"), false);
    }
    let entry_attributes = if fence.no_run {
        "#[test] #[real_time]"
    } else {
        "#[test]"
    };
    let parsed = hew_parser::parse(&fence.code);
    let main = parsed.program.items.iter().find_map(|(item, _)| {
        if let hew_parser::ast::Item::Function(function) = item {
            (function.name == hew_parser::ast::Ident::new("main")).then_some(function)
        } else {
            None
        }
    });
    let standalone = path.extension().is_some_and(|ext| ext == "md")
        || main.is_some()
        || imports_own_module(&parsed.program, path, options);
    if let Some(main) = main {
        let call = if main
            .return_type
            .as_ref()
            .is_some_and(|(ty, _)| matches!(ty, hew_parser::ast::TypeExpr::Fallible { .. }))
        {
            "main()?"
        } else {
            "main()"
        };
        let return_clause = main.return_type.as_ref().and_then(|(ty, span)| {
            if let hew_parser::ast::TypeExpr::Fallible { success, error } = ty {
                if matches!(&success.0, hew_parser::ast::TypeExpr::Tuple(items) if items.is_empty()) {
                    return fence.code.get(error.1.clone()).map(|ty| format!(" fails {ty}"));
                }
            }
            fence.code.get(span.clone()).map(|ty| format!(" -> {ty}"))
        }).unwrap_or_default();
        (
            format!(
                "\n{}\n{entry_attributes}\nfn {entry_name}(){return_clause} {{ {call} }}\n",
                fence.code
            ),
            false,
        )
    } else {
        let mut declarations = String::new();
        let mut statements = String::new();
        let mut cursor = 0;
        for (_, span) in &parsed.program.items {
            let (Some(before), Some(declaration)) = (
                fence.code.get(cursor..span.start),
                fence.code.get(span.start..span.end),
            ) else {
                break;
            };
            statements.push_str(before);
            declarations.push_str(declaration);
            declarations.push(' ');
            statements.extend(declaration.chars().filter(|ch| *ch == '\n'));
            cursor = span.end;
        }
        statements.push_str(&fence.code[cursor..]);
        let example =
            format!("{declarations}{entry_attributes} fn {entry_name}() {{\n{statements}}}\n");
        if standalone {
            return (example, false);
        }
        // Replace the fence in a private overlay of its own file. This keeps
        // its imports, sibling declarations and statement line numbers.
        let mut lines = module.split_inclusive('\n');
        let mut source = lines.by_ref().take(fence.lines.start).collect::<String>();
        source.push_str(&example);
        source.extend(lines.skip(fence.lines.len()));
        (source, true)
    }
}

fn imports_own_module(
    program: &hew_parser::ast::Program,
    path: &Path,
    options: &hew_compile::FrontendOptions,
) -> bool {
    let Some(owner) = hew_compile::module_membership(path, options) else {
        return false;
    };
    program.items.iter().any(|(item, _)| {
        matches!(item, hew_parser::ast::Item::Import(import)
            if import.file_path.is_none() && hew_compile::resolve_module_import(path, &import.path, options).as_ref() == Some(&owner.entry))
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn source_fences_keep_item_and_output_contract() {
        let source = "/// Example\n/// ```hew\n/// println(3);\n/// // Output:\n/// // 3\n/// ```\npub fn split() {}\n";
        let examples = extract_fences(source, true);
        assert_eq!(examples.len(), 1);
        assert_eq!(examples[0].item, "split");
        assert_eq!(examples[0].expected_stdout.as_deref(), Some("3\n"));
    }

    #[test]
    fn markdown_modes_select_compile_run_and_skip() {
        let source = "```hew\nprintln(1);\n```\n```hew,no_run\nprintln(2);\n```\n```hew,ignore\nprintln(3);\n```\n";
        let examples = extract_fences(source, false);
        assert_eq!(examples.len(), 3);
        assert!(examples[1].no_run);
        assert!(examples[2].ignored);
    }

    #[test]
    fn non_hew_fence_does_not_open_a_bare_hew_fence() {
        let source =
            "//! ```text\n//! diagram\n//! ``` \n//! prose\n//! ```\n//! println(7);\n//! ```\n";
        let examples = extract_fences(source, true);
        assert_eq!(examples.len(), 1);
        assert_eq!(examples[0].code, "println(7);\n");
    }
}
