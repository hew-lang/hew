//! `hew query`: the editor's questions about a program, from the shell.
//!
//! The answers come from the language server's analysis (`hew_lsp::query`), so
//! they match what an editor shows. Positions are written `FILE:LINE:COLUMN`,
//! the way diagnostics print them.

use std::fmt::Write as _;
use std::path::{Path, PathBuf};

use clap::{Args, Subcommand};
use hew_lsp::query::{CallPeer, Cursor, Place, Session, Symbol};
use serde::Serialize;
use serde_json::{json, Value};

use crate::args::{CheckArgs, CommonBuildArgs, OutputFormat};
use crate::failure::{Failure, Kind};

/// Version of the JSON documents `hew query --format json` prints.
pub const QUERY_SCHEMA: &str = "hew.query/1";

#[derive(Debug, Args)]
#[command(arg_required_else_help = true)]
pub struct QueryArgs {
    #[command(subcommand)]
    pub command: QueryCommand,
}

#[derive(Debug, Subcommand)]
pub enum QueryCommand {
    /// Show the type, signature and documentation at a position.
    Hover(PositionArgs),
    /// Show where the name at a position is declared.
    Def(PositionArgs),
    /// List every use of the name at a position across the package.
    Refs(PositionArgs),
    /// List the declarations in a file, or those in the package by name.
    Symbols(SymbolsArgs),
    /// List the callers and callees of the function at a position.
    Calls(PositionArgs),
    /// Show which sends copy, move or share what they carry.
    Cow(CowArgs),
}

#[derive(Debug, Args)]
pub struct PositionArgs {
    /// Where to look, as diagnostics print it: `FILE:LINE:COLUMN`, both from 1.
    #[arg(value_name = "FILE:LINE:COLUMN")]
    pub position: String,
    /// Package search directory (overrides the default `.hew/packages/`).
    #[arg(long, value_name = "DIR")]
    pub pkg_path: Option<PathBuf>,
    /// `json` prints the answer as one JSON document.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value_t = OutputFormat::Text, value_name = "FORMAT")]
    pub format: OutputFormat,
}

#[derive(Debug, Args)]
pub struct SymbolsArgs {
    /// A Hew file to outline, or a directory to search [default: the
    /// enclosing package].
    pub path: Option<PathBuf>,
    /// Only declarations whose name contains NAME, in any letter case.
    #[arg(long, value_name = "NAME")]
    pub name: Option<String>,
    /// `json` prints the answer as one JSON document.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value_t = OutputFormat::Text, value_name = "FORMAT")]
    pub format: OutputFormat,
}

#[derive(Debug, Args)]
pub struct CowArgs {
    /// A Hew file or a package directory [default: the enclosing package].
    pub input: Option<PathBuf>,
    #[command(flatten)]
    pub common: CommonBuildArgs,
    /// `json` prints the answer as one JSON document.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value_t = OutputFormat::Text, value_name = "FORMAT")]
    pub format: OutputFormat,
}

pub fn cmd_query(args: &QueryArgs) {
    let result = match &args.command {
        QueryCommand::Hover(args) => hover(args),
        QueryCommand::Def(args) => definition(args),
        QueryCommand::Refs(args) => references(args),
        QueryCommand::Symbols(args) => symbols(args),
        QueryCommand::Calls(args) => calls(args),
        QueryCommand::Cow(args) => {
            crate::cmd_check(&CheckArgs {
                fix: false,
                dry_run: false,
                watch: false,
                input: args.input.clone(),
                explain_cow: true,
                no_typecheck: false,
                show_costs: false,
                target: None,
                members: crate::members::MemberArgs::default(),
                common: args.common.clone(),
                show_stack_hints: false,
                format: args.format,
            });
            Ok(())
        }
    };
    if let Err(failure) = result {
        crate::failure::exit_with(&failure);
    }
}

fn hover(args: &PositionArgs) -> Result<(), Failure> {
    let (session, cursor) = open(args)?;
    let markdown = session.hover(&cursor).map_err(outside)?;
    answer(
        args,
        &session,
        &cursor,
        "hover",
        json!({ "markdown": markdown }),
        || {
            markdown
                .as_ref()
                .map(|text| format!("{}\n", text.trim_end()))
        },
    );
    Ok(())
}

fn definition(args: &PositionArgs) -> Result<(), Failure> {
    let (session, cursor) = open(args)?;
    let places = session.definition(&cursor).map_err(outside)?;
    answer(
        args,
        &session,
        &cursor,
        "def",
        json!({ "definitions": shown(&places) }),
        || place_lines(&places),
    );
    Ok(())
}

fn references(args: &PositionArgs) -> Result<(), Failure> {
    let (session, cursor) = open(args)?;
    let found = session.references(&cursor).map_err(outside)?;
    answer(
        args,
        &session,
        &cursor,
        "refs",
        json!({
            "references": shown(&found.places),
            "unresolved": shown(&found.unresolved),
        }),
        || place_lines(&found.places),
    );
    if !args.format.is_json() {
        note_unresolved(&found.unresolved, "use it");
    }
    Ok(())
}

fn calls(args: &PositionArgs) -> Result<(), Failure> {
    let (session, cursor) = open(args)?;
    let calls = session.calls(&cursor).map_err(outside)?;
    let unresolved = calls
        .as_ref()
        .map_or(&[][..], |calls| calls.unresolved.as_slice());
    answer(
        args,
        &session,
        &cursor,
        "calls",
        json!({
            "function": shown(&calls),
            "unresolved": shown(&unresolved),
        }),
        || {
            let calls = calls.as_ref()?;
            let mut out = format!("{}  {}\n", at(&calls.place), calls.name);
            for (title, peers, unsure) in [
                ("Callers", &calls.callers, !unresolved.is_empty()),
                ("Callees", &calls.callees, false),
            ] {
                let _ = writeln!(out, "\n{title}");
                if peers.is_empty() {
                    out.push_str(if unsure {
                        "  none that the compiler can confirm\n"
                    } else {
                        "  none\n"
                    });
                }
                for peer in peers {
                    write_peer(&mut out, peer);
                }
            }
            Some(out)
        },
    );
    if !args.format.is_json() {
        note_unresolved(unresolved, "call it");
    }
    Ok(())
}

/// Say which places an answer leaves out because the compiler cannot tell what
/// they do.
fn note_unresolved(places: &[Place], action: &str) {
    if let Some(lines) = place_lines(places) {
        let (count, plural) = (places.len(), if places.len() == 1 { "" } else { "s" });
        eprint!(
            "note: this answer can be incomplete: {count} more place{plural} could {action}, but \
             the compiler cannot confirm it\n{lines}"
        );
    }
}

fn write_peer(out: &mut String, peer: &CallPeer) {
    let place = peer.place.as_ref().map(at).unwrap_or_default();
    let _ = writeln!(out, "  {}", format!("{}  {place}", peer.name).trim_end());
    for call in &peer.calls {
        let _ = writeln!(out, "    {}  {}", at(call), call.text);
    }
}

fn symbols(args: &SymbolsArgs) -> Result<(), Failure> {
    let path = match &args.path {
        Some(path) if !path.exists() => {
            return Err(Failure::new(
                Kind::Usage,
                format!("{} does not exist", path.display()),
            ));
        }
        Some(path) => path.clone(),
        None => match hew_pkg::project::find_package_root(&current_dir()?) {
            Some(root) => root,
            None => current_dir()?,
        },
    };
    let found = if path.is_file() && args.name.is_none() {
        let session = Session::new(root_of(&path), Vec::new());
        session
            .outline(&path)
            .map_err(|error| Failure::new(Kind::File, error))?
    } else {
        let mut found = Session::new(
            if path.is_file() {
                root_of(&path)
            } else {
                path.clone()
            },
            Vec::new(),
        )
        .symbols(args.name.as_deref().unwrap_or_default());
        if path.is_file() {
            let file = absolute(&path);
            found.retain(|symbol| absolute(&symbol.place.file) == file);
        }
        found
    };
    if args.format.is_json() {
        println!(
            "{}",
            json!({ "schema": QUERY_SCHEMA, "kind": "symbols", "symbols": shown(&found) })
        );
    } else {
        let mut out = String::new();
        for symbol in &found {
            write_symbol(&mut out, symbol, 0);
        }
        print!("{out}");
    }
    Ok(())
}

fn write_symbol(out: &mut String, symbol: &Symbol, depth: usize) {
    let kind = json!(symbol.kind);
    let kind = kind.as_str().unwrap_or_default();
    // An `impl` block's name already says what it is.
    let kind = if kind == "impl" { "" } else { kind };
    let title = format!("{kind} {}", symbol.name);
    let _ = writeln!(
        out,
        "{}{}  {}",
        "  ".repeat(depth),
        title.trim_start(),
        at(&symbol.place)
    );
    for member in &symbol.members {
        write_symbol(out, member, depth + 1);
    }
}

/// Print an answer about a position. No answer is a result, not a failure, so
/// it is an empty JSON answer and a note on stderr.
fn answer(
    args: &PositionArgs,
    session: &Session,
    cursor: &Cursor,
    kind: &str,
    mut document: Value,
    text: impl FnOnce() -> Option<String>,
) {
    let errors = session.errors(&cursor.file);
    if args.format.is_json() {
        document["schema"] = json!(QUERY_SCHEMA);
        document["kind"] = json!(kind);
        document["position"] = json!({
            "file": relative(&cursor.file),
            "line": cursor.line,
            "column": cursor.column,
        });
        document["errors"] = json!(errors);
        println!("{document}");
        return;
    }
    match text() {
        Some(text) => print!("{text}"),
        None => eprintln!("nothing at {}", args.position),
    }
    if errors > 0 {
        eprintln!(
            "note: {} has {errors} error{}, so this answer can be incomplete",
            relative(&cursor.file).display(),
            if errors == 1 { "" } else { "s" }
        );
    }
}

fn place_lines(places: &[Place]) -> Option<String> {
    (!places.is_empty()).then(|| {
        places.iter().fold(String::new(), |mut out, place| {
            let _ = writeln!(out, "{}  {}", at(place), place.text);
            out
        })
    })
}

fn at(place: &Place) -> String {
    format!(
        "{}:{}:{}",
        relative(&place.file).display(),
        place.line,
        place.column
    )
}

/// An answer as JSON, with paths written as the text output writes them.
fn shown(answer: &impl Serialize) -> Value {
    fn shorten(value: &mut Value) {
        match value {
            Value::Object(fields) => {
                for (name, field) in fields {
                    match field {
                        Value::String(path) if name == "file" => {
                            *path = relative(Path::new(path)).display().to_string();
                        }
                        other => shorten(other),
                    }
                }
            }
            Value::Array(items) => items.iter_mut().for_each(shorten),
            _ => {}
        }
    }
    let mut value = serde_json::to_value(answer).expect("query answers are serializable");
    shorten(&mut value);
    value
}

fn open(args: &PositionArgs) -> Result<(Session, Cursor), Failure> {
    let cursor = parse_position(&args.position)?;
    if !cursor.file.is_file() {
        return Err(Failure::new(
            Kind::Usage,
            format!("no file {}", cursor.file.display()),
        ));
    }
    let session = Session::new(
        root_of(&cursor.file),
        args.pkg_path.iter().cloned().collect(),
    );
    Ok((session, cursor))
}

fn parse_position(text: &str) -> Result<Cursor, Failure> {
    let mut parts = text.rsplitn(3, ':');
    let column = parts.next().and_then(|part| part.parse().ok());
    let line = parts.next().and_then(|part| part.parse().ok());
    match (parts.next(), line, column) {
        (Some(file), Some(line), Some(column)) if !file.is_empty() && line > 0 && column > 0 => {
            Ok(Cursor {
                file: PathBuf::from(file),
                line,
                column,
            })
        }
        _ => Err(Failure::new(
            Kind::Usage,
            format!("`{text}` is not a position"),
        )
        .help("write it as diagnostics print it, such as `src/main.hew:12:5`; `hew query symbols` lists positions")),
    }
}

/// The tree a file's names can be used in: its workspace, its package, or the
/// directory of a loose file.
fn root_of(file: &Path) -> PathBuf {
    let directory = absolute(file)
        .parent()
        .map_or_else(|| PathBuf::from("."), Path::to_path_buf);
    hew_pkg::workspace::find_root(&directory)
        .or_else(|| hew_pkg::project::find_package_root(&directory))
        .unwrap_or(directory)
}

fn outside(message: String) -> Failure {
    Failure::new(Kind::Usage, message)
}

fn current_dir() -> Result<PathBuf, Failure> {
    std::env::current_dir().map_err(|error| {
        Failure::new(
            Kind::File,
            format!("cannot read the current directory: {error}"),
        )
    })
}

fn absolute(path: &Path) -> PathBuf {
    path.canonicalize().unwrap_or_else(|_| path.to_path_buf())
}

/// A path as the person would type it from here.
fn relative(path: &Path) -> PathBuf {
    let path = absolute(path);
    std::env::current_dir()
        .ok()
        .and_then(|cwd| {
            path.strip_prefix(absolute(&cwd))
                .ok()
                .map(Path::to_path_buf)
        })
        .unwrap_or(path)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_position_is_read_from_the_right() {
        let cursor = parse_position("C:\\src\\a.hew:3:7").expect("position");
        assert_eq!(cursor.file, Path::new("C:\\src\\a.hew"));
        assert_eq!((cursor.line, cursor.column), (3, 7));
        for text in ["a.hew", "a.hew:3", "a.hew:0:1", "a.hew:1:x", ":1:1"] {
            assert!(parse_position(text).is_err(), "{text}");
        }
    }
}
