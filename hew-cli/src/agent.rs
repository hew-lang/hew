//! `hew agent`: the whole command surface for coding agents, in one call.
//!
//! Both renderings are generated from the clap definitions that parse the
//! command line, the same way the grouped `--help` listing is, so an agent
//! reads exactly the commands, flags and values the parser accepts.

use std::fmt::Write as _;

use clap::{Arg, ArgAction, Args as _, Command};
use serde_json::{json, Value};

use crate::args::{AgentCommand, AgentSubcommand};

/// Version of the JSON document `hew agent schema` prints. Bump it, with a
/// BREAKING.md entry, when a field changes meaning or disappears.
const SCHEMA_ID: &str = "hew.cli/1";

const GUIDE_INTRO: &str = "\
Hew is a compiled, actor-oriented language: crash recovery, isolation and
protocol safety are built into the language and checked by the compiler.
Every command below is the same one a person runs; there is no separate
agent dialect.

## Work loop

1. `hew check --format json` type-checks and prints a JSON array of
   diagnostics, each with a stable `code`, `file`, `span`, `message`,
   `notes` and machine-checked `fixes`.
2. `hew explain <CODE>` prints the reference page for any `error[E_...]`
   code: cause, a failing example and the fix. `hew explain` alone lists
   every code; both take `--format json`.
3. `hew fix` applies the machine-checked fixes; add `--dry-run` to preview
   them.
4. `hew test --format json` runs tests; `hew fmt --check` exits 1 when a file
   is unformatted.
5. `hew build` writes a native binary; `hew run FILE -- ARGS` builds and runs.

## Conventions

- `--format json` gives JSON on every command that prints text or JSON;
  `export HEW_FORMAT=json` sets it once for a whole session.
- Results go to stdout; progress and logs go to stderr.
- Exit status is 0 on success and non-zero on failure; usage errors exit 2.
- Commands never need a terminal: pass every input as a flag or argument.
- `hew <command> --help` gives the long help for one command;
  `hew agent schema` gives this whole tree as JSON.
- The language guide, the specification and every error page are at
  https://hew.sh/llms.txt and https://docs.hew.sh/err/.
";

pub(crate) fn cmd_agent(args: &AgentCommand) {
    let root = crate::help::hew_command();
    match &args.command {
        None => print!("{}", guide(&root)),
        Some(AgentSubcommand::Schema(schema_args)) => match schema(&root, &schema_args.command) {
            Ok(document) => println!("{document}"),
            Err(error) => {
                eprintln!("hew agent schema: {error}");
                std::process::exit(2);
            }
        },
    }
}

/// A set of flags several commands share, listed once in the guide and
/// referred to by name in each command that takes all of them.
struct SharedFlags {
    name: &'static str,
    about: &'static str,
    args: Command,
}

impl SharedFlags {
    fn ids(&self) -> impl Iterator<Item = &str> {
        self.args.get_arguments().map(|arg| arg.get_id().as_str())
    }

    fn taken_by(&self, command: &Command) -> bool {
        self.ids()
            .all(|id| command.get_arguments().any(|arg| arg.get_id() == id))
    }
}

fn shared_flag_sets() -> Vec<SharedFlags> {
    vec![
        SharedFlags {
            name: "compile flags",
            about: "every command that compiles source",
            args: crate::args::CommonBuildArgs::augment_args(Command::new("compile")),
        },
        SharedFlags {
            name: "link flags",
            about: "every command that links a native program",
            args: crate::args::LinkArgs::augment_args(Command::new("link")),
        },
    ]
}

/// The Markdown guide: the work loop, the conventions and every command with
/// its flags, grouped as `hew --help` groups them.
fn guide(root: &Command) -> String {
    let shared = shared_flag_sets();
    let mut out = format!(
        "# hew {} for coding agents\n\n{GUIDE_INTRO}\n## Shared flags\n\n",
        root.get_version().unwrap_or_default()
    );
    for set in &shared {
        let flags: Vec<String> = visible_args(&set.args).map(flag_usage).collect();
        let _ = writeln!(
            out,
            "- {}, taken by {}: {}",
            set.name,
            set.about,
            flags.join(" ")
        );
    }
    out.push_str("\n## Commands\n");
    for (heading, commands) in crate::help::command_groups(root) {
        let _ = write!(out, "\n### {heading}\n\n");
        for command in commands {
            push_guide_entry(&mut out, command, &["hew"], &shared);
        }
    }
    out
}

fn push_guide_entry(out: &mut String, command: &Command, parents: &[&str], shared: &[SharedFlags]) {
    let mut path = parents.to_vec();
    path.push(command.get_name());
    let subcommands: Vec<&Command> = visible_subcommands(command).collect();

    let _ = write!(out, "- `{}", path.join(" "));
    for arg in visible_args(command).filter(|arg| arg.is_positional()) {
        let _ = write!(out, " {}", positional_usage(arg));
    }
    // Mutually exclusive subcommands have their own usage lines below.
    if !subcommands.is_empty() && !command.is_args_conflicts_with_subcommands_set() {
        out.push_str(if command.is_subcommand_required_set() {
            " <COMMAND>"
        } else {
            " [COMMAND]"
        });
    }
    out.push('`');
    if let Some(about) = command.get_about() {
        let _ = write!(out, ": {about}");
    }
    out.push('\n');

    let taken: Vec<&SharedFlags> = shared.iter().filter(|set| set.taken_by(command)).collect();
    let mut flags: Vec<String> = visible_args(command)
        .filter(|arg| !arg.is_positional())
        .filter(|arg| {
            !taken
                .iter()
                .any(|set| set.ids().any(|id| arg.get_id() == id))
        })
        .map(flag_usage)
        .collect();
    flags.extend(taken.iter().map(|set| format!("+ {}", set.name)));
    if !flags.is_empty() {
        let _ = writeln!(out, "  {}", flags.join(" "));
    }
    for subcommand in subcommands {
        let mut nested = String::new();
        push_guide_entry(&mut nested, subcommand, &path, shared);
        for line in nested.lines() {
            let _ = writeln!(out, "  {line}");
        }
    }
}

fn positional_usage(arg: &Arg) -> String {
    let name = value_name(arg);
    let repeat = if takes_many(arg) { "..." } else { "" };
    if arg.is_required_set() {
        format!("<{name}>{repeat}")
    } else {
        format!("[{name}]{repeat}")
    }
}

/// `--format text|json`, `-o, --output PATH`, `--release`.
fn flag_usage(arg: &Arg) -> String {
    let mut usage = match (arg.get_short(), arg.get_long()) {
        (Some(short), Some(long)) => format!("-{short}/--{long}"),
        (Some(short), None) => format!("-{short}"),
        (None, Some(long)) => format!("--{long}"),
        (None, None) => arg.get_id().to_string(),
    };
    if takes_value(arg) {
        let values = possible_values(arg);
        if values.is_empty() {
            let _ = write!(usage, " {}", value_name(arg));
        } else {
            let _ = write!(usage, " {}", values.join("|"));
        }
    }
    if arg.is_required_set() {
        usage.push_str(" (required)");
    }
    format!("`{usage}`")
}

/// The whole tree, or the subtree at `selector`, as a versioned JSON document.
fn schema(root: &Command, selector: &[String]) -> Result<Value, String> {
    let mut command = root;
    let mut path = vec!["hew".to_string()];
    for name in selector {
        command = visible_subcommands(command)
            .find(|sub| sub.get_name() == name)
            .ok_or_else(|| format!("no command `{} {name}`", path.join(" ")))?;
        path.push(name.clone());
    }
    let groups = crate::help::command_groups(root);
    let mut node = command_json(command, &path, &groups);
    if let Value::Object(fields) = &mut node {
        fields.insert("schema".into(), json!(SCHEMA_ID));
        fields.insert("version".into(), json!(root.get_version()));
    }
    Ok(node)
}

fn command_json(command: &Command, path: &[String], groups: &[(&str, Vec<&Command>)]) -> Value {
    let group = groups
        .iter()
        .find(|(_, members)| path.len() == 2 && members.iter().any(|m| m.get_name() == path[1]))
        .map(|(heading, _)| *heading);
    let subcommands: Vec<Value> = visible_subcommands(command)
        .map(|sub| {
            let mut child = path.to_vec();
            child.push(sub.get_name().to_string());
            command_json(sub, &child, groups)
        })
        .collect();
    let mut node = json!({
        "path": path,
        "about": command.get_about().map(ToString::to_string),
        "args": visible_args(command).map(arg_json).collect::<Vec<_>>(),
    });
    if let Value::Object(fields) = &mut node {
        if let Some(group) = group {
            fields.insert("group".into(), json!(group));
        }
        if let Some(long) = command.get_long_about() {
            fields.insert("long_about".into(), json!(long.to_string()));
        }
        if !subcommands.is_empty() {
            fields.insert("subcommands".into(), Value::Array(subcommands));
        }
    }
    node
}

fn arg_json(arg: &Arg) -> Value {
    let mut node = json!({
        "id": arg.get_id().as_str(),
        "positional": arg.is_positional(),
        "required": arg.is_required_set(),
        "takes_value": takes_value(arg),
        "multiple": takes_many(arg),
    });
    let Value::Object(fields) = &mut node else {
        unreachable!("json! of an object literal is an object")
    };
    if let Some(long) = arg.get_long() {
        fields.insert("long".into(), json!(format!("--{long}")));
    }
    if let Some(short) = arg.get_short() {
        fields.insert("short".into(), json!(format!("-{short}")));
    }
    if takes_value(arg) {
        fields.insert("value_name".into(), json!(value_name(arg)));
    }
    let values = possible_values(arg);
    if !values.is_empty() {
        fields.insert("values".into(), json!(values));
    }
    let defaults: Vec<String> = arg
        .get_default_values()
        .iter()
        .map(|value| value.to_string_lossy().into_owned())
        .collect();
    if !defaults.is_empty() {
        fields.insert("default".into(), json!(defaults));
    }
    if let Some(help) = arg.get_long_help().or_else(|| arg.get_help()) {
        fields.insert("help".into(), json!(help.to_string()));
    }
    node
}

fn visible_subcommands(command: &Command) -> impl Iterator<Item = &Command> {
    command
        .get_subcommands()
        .filter(|sub| !sub.is_hide_set() && sub.get_name() != "help")
}

/// Every argument a person can type, without clap's own `--help` and
/// `--version`, which every command has.
fn visible_args(command: &Command) -> impl Iterator<Item = &Arg> {
    command.get_arguments().filter(|arg| {
        !arg.is_hide_set()
            && !matches!(
                arg.get_action(),
                ArgAction::Help | ArgAction::HelpShort | ArgAction::HelpLong | ArgAction::Version
            )
    })
}

fn takes_value(arg: &Arg) -> bool {
    arg.get_action().takes_values()
}

fn takes_many(arg: &Arg) -> bool {
    matches!(arg.get_action(), ArgAction::Append)
        || arg
            .get_num_args()
            .is_some_and(|range| range.max_values() > 1)
}

fn value_name(arg: &Arg) -> String {
    arg.get_value_names()
        .and_then(|names| names.first())
        .map_or_else(|| arg.get_id().as_str().to_uppercase(), ToString::to_string)
}

fn possible_values(arg: &Arg) -> Vec<String> {
    arg.get_possible_values()
        .iter()
        .filter(|value| !value.is_hide_set())
        .map(|value| value.get_name().to_string())
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn every_command(command: &Command, path: &mut Vec<String>, out: &mut Vec<String>) {
        for sub in visible_subcommands(command) {
            path.push(sub.get_name().to_string());
            out.push(path.join(" "));
            every_command(sub, path, out);
            path.pop();
        }
    }

    #[test]
    fn guide_separates_debug_modes_and_marks_optional_commands() {
        let text = guide(&crate::help::hew_command());
        assert!(text.contains("`hew debug <INPUT> [PROGRAM_ARGS]...`"));
        assert!(text.contains("`hew debug attach <PID>`"));
        assert!(text.contains("`hew agent [COMMAND]`"));
    }

    #[test]
    fn guide_names_every_visible_command() {
        let root = crate::help::hew_command();
        let guide = guide(&root);
        let mut commands = Vec::new();
        every_command(&root, &mut vec!["hew".into()], &mut commands);
        let missing: Vec<&String> = commands
            .iter()
            .filter(|path| !guide.contains(&format!("- `{path}")))
            .collect();
        assert!(
            missing.is_empty(),
            "commands missing from `hew agent`: {missing:?}"
        );
    }

    #[test]
    fn every_visible_command_says_what_it_does() {
        let root = crate::help::hew_command();
        let mut commands = Vec::new();
        every_command(&root, &mut vec!["hew".into()], &mut commands);
        let mut silent = Vec::new();
        for path in &commands {
            let mut command = &root;
            for name in path.split(' ').skip(1) {
                command = command
                    .find_subcommand(name)
                    .expect("listed command exists");
            }
            if command.get_about().is_none() {
                silent.push(path.clone());
            }
        }
        assert!(
            silent.is_empty(),
            "commands without a description: {silent:?}"
        );
    }

    #[test]
    fn schema_selects_a_subtree_and_rejects_unknown_commands() {
        let root = crate::help::hew_command();
        let wire = schema(&root, &["wire".into()]).expect("wire exists");
        assert_eq!(wire["schema"], SCHEMA_ID);
        assert_eq!(wire["path"], json!(["hew", "wire"]));
        assert!(wire["subcommands"].as_array().is_some_and(|subs| subs
            .iter()
            .any(|sub| sub["path"] == json!(["hew", "wire", "check"]))));

        let error = schema(&root, &["nope".into()]).expect_err("unknown command");
        assert_eq!(error, "no command `hew nope`");
    }

    #[test]
    fn schema_reports_enumerated_values_and_defaults() {
        let root = crate::help::hew_command();
        let check = schema(&root, &["check".into()]).expect("check exists");
        let format = check["args"]
            .as_array()
            .and_then(|args| args.iter().find(|arg| arg["long"] == "--format"))
            .expect("check has --format");
        assert_eq!(format["values"], json!(["text", "json"]));
        assert_eq!(format["default"], json!(["text"]));
    }
}
