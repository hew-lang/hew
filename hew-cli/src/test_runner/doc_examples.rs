//! Executable documentation examples for `hew test --doc`.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use super::discovery::{self, DocTest, TestCase};

pub struct PreparedDocTests {
    pub tests: Vec<TestCase>,
    _generated: crate::owned_temp::OwnedTempDir,
}

struct Fence {
    body: std::ops::Range<usize>,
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
        let source: Arc<str> = std::fs::read_to_string(&file)
            .map_err(|error| format!("read {}: {error}", file.display()))?
            .into();
        let fences = extract_fences(&source, file.extension().is_some_and(|ext| ext == "hew"));
        let relative = file
            .strip_prefix(&root)
            .unwrap_or(&file)
            .to_string_lossy()
            .replace('\\', "/");
        let mut by_item = HashMap::<String, usize>::new();
        for fence in fences {
            let number = by_item.entry(fence.item.clone()).or_default();
            *number += 1;
            let identity = format!("{relative}::doc({})#{}", fence.item, number);
            let selector = format!("{}::doc({})#{}", file.display(), fence.item, number);
            let generated_path = generated.path().join(format!("doc_{}.hew", tests.len()));
            let entry_name = format!("__hew_doc_example_{}", tests.len());
            let mut documents = hew_compile::SourceSet::default();
            let (parsed, standalone) =
                prepare_example(&source, &fence, &file, &entry_name, &options);
            let path = if standalone {
                std::fs::write(&generated_path, source.as_bytes())
                    .map_err(|error| format!("write {}: {error}", generated_path.display()))?;
                generated_path
            } else {
                origin.clone()
            };
            let label = path.display().to_string();
            let parse_error = example_error(&parsed.errors, &source, &file, &identity);
            let entries = if parse_error.is_some() {
                // Keep a malformed example selectable so its own failure is reported.
                let stub = hew_parser::parse(&format!("#[test] fn {entry_name}() {{}}"));
                discovery::discover_entries(&stub.program, &label, false)
            } else {
                documents.insert_example(&path, &origin, Arc::clone(&source), parsed.program);
                discovery::Discovery::default()
                    .source(
                        &label,
                        source.to_string(),
                        false,
                        hew_compile::FrontendOptions {
                            project_dir: Some(project_dir.to_path_buf()),
                            documents: documents.clone(),
                            ..Default::default()
                        },
                    )
                    .map_err(|error| error.message)?
                    .tests
            };
            let mut test = entries
                .into_iter()
                .rfind(|test| test.name == entry_name)
                .ok_or_else(|| format!("{identity}: generated doc test has no entry"))?;
            test.ignored = fence.ignored;
            test.doc = Some(DocTest {
                identity,
                documents,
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

fn example_error(
    errors: &[hew_parser::ParseError],
    source: &str,
    file: &Path,
    identity: &str,
) -> Option<String> {
    let error = errors
        .iter()
        .find(|error| error.severity == hew_parser::Severity::Error)?;
    let (line, column) = crate::diagnostic::offset_to_line_col(source, error.span.start);
    Some(format!(
        "{identity}: {}:{line}:{column}: {}",
        file.display(),
        error.message
    ))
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
    let lines = source.split_inclusive('\n').collect::<Vec<_>>();
    let mut offsets = vec![0];
    for line in &lines {
        offsets.push(offsets.last().copied().unwrap_or_default() + line.len());
    }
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
        let item = if hew_source {
            enclosing_item(&lines, index)
        } else {
            "module".to_string()
        };
        index += 1;
        let start = offsets[index];
        let mut code = String::new();
        while index < lines.len() {
            let Some(content) = doc_line(lines[index], hew_source) else {
                break;
            };
            if content.trim() == "```" {
                index += 1;
                break;
            }
            // Keep byte offsets, indentation and line endings, including CRLF.
            code.extend(std::iter::repeat_n(' ', lines[index].len() - content.len()));
            code.push_str(content);
            index += 1;
        }
        let expected_stdout = expected_output(&code);
        fences.push(Fence {
            body: start..start + code.len(),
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

/// Parse a fence at module scope. Give every authored token its original
/// byte range before parsing so all consumers use the same source locations.
fn prepare_example(
    source: &str,
    fence: &Fence,
    path: &Path,
    entry_name: &str,
    options: &hew_compile::FrontendOptions,
) -> (hew_parser::ParseResult, bool) {
    use hew_lexer::{Span, Token};
    use hew_parser::ast::{Attribute, Ident, Item};

    let start = fence.body.start;
    let end = fence.body.end;
    let code = if fence.ignored { "" } else { &fence.code };
    let mut tokens = hew_lexer::lex(code);
    for (_, span) in &mut tokens {
        span.start += start;
        span.end += start;
    }
    let mut parsed = hew_parser::parse_tokens(source, &tokens);
    // A complete program already has a body with the right return contract.
    // Use it directly, preserving its statements and any fallible exit.
    for (item, _) in &mut parsed.program.items {
        if let Item::Function(function) = item {
            if function.name == Ident::new("main") {
                function.name = Ident::new(entry_name);
                let attribute = |name: &str| Attribute {
                    name: name.to_owned(),
                    args: Vec::new(),
                    span: start..start,
                };
                function.attributes.push(attribute("test"));
                if fence.no_run {
                    function.attributes.push(attribute("real_time"));
                }
                return (parsed, true);
            }
        }
    }

    let standalone = fence.ignored
        || path.extension().is_some_and(|ext| ext == "md")
        || imports_own_module(&parsed.program, path, options);

    let attributes = if fence.no_run {
        "#[test] #[real_time]"
    } else {
        "#[test]"
    };
    let wrapper = format!("{attributes} fn {entry_name}() {{");
    let mut statements: Vec<_> = hew_lexer::lex(&wrapper)
        .into_iter()
        .map(|(token, _)| (token, Span { start, end: start }))
        .collect();
    let mut declarations = Vec::new();
    let mut items = parsed.program.items.iter().map(|(_, span)| span).peekable();
    for (token, span) in tokens {
        while items.next_if(|item| item.end <= span.start).is_some() {}
        if items.peek().is_some_and(|item| item.contains(&span.start)) {
            declarations.push((token, span));
        } else {
            statements.push((token, span));
        }
    }
    statements.push((Token::RightBrace, Span { start: end, end }));
    // An item can end at the following token. Parse the wrapper apart
    // from declarations because its first token precedes them in the file.
    let mut parsed = hew_parser::parse_tokens(source, &declarations);
    let entry = hew_parser::parse_tokens(source, &statements);
    parsed.program.items.extend(entry.program.items);
    parsed.errors.extend(entry.errors);
    (parsed, standalone)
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
        assert_eq!(examples[0].code.trim(), "println(7);");
    }
}
