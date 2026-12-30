//! The interactive prompt.

use std::borrow::Cow;
use std::io::{IsTerminal, Write};
use std::path::{Path, PathBuf};
use std::time::Duration;

use rustyline::error::ReadlineError;
use rustyline::history::DefaultHistory;

use super::classify::{self, InputCompleteness, ReplCommand};
use super::definitions::{defines_main, Definitions, Value};
use super::outcome::EvalError;
#[cfg(unix)]
use super::persistent::{Persistent, StartError};
use super::script::{Checked, Context, Script};

const LABEL: &str = "<repl>";

const COMMANDS: &str = "\
Commands:
  :help, :h         Show this help
  :session, :show   List your definitions and values
  :type <expr>      Show an expression's type without running it
  :load <file>      Add a file's definitions and run its statements
  :clear, :reset    Forget every definition and value
  :quit, :q         Leave (Ctrl-D does too)

Ctrl-C drops the line being typed, or stops a running one. Tab completes names.
";

const KEEPS_VALUES: &str = "
Definitions and values stay for later lines. A value moves as it does in a
program: once a line hands it away, its name is gone. Define a name again to
replace it; functions that already use the old one keep it.
";

const FORGETS_VALUES: &str = "
Definitions stay for later lines. Values made with `let` and `var` do not: each
line runs as its own program. Put lines that share values on one line, or in a
file for `hew eval <file>`.
";

/// How the prompt runs a line.
enum Engine {
    #[cfg(unix)]
    Persistent(Box<Persistent>),
    /// Every line is a new program holding the remembered definitions.
    Fresh { timeout: Option<Duration> },
}

struct Prompt {
    engine: Engine,
    context: Context,
    directory: PathBuf,
    definitions: Definitions,
    /// Whether an input failed.
    failed: bool,
}

impl Prompt {
    /// Run `text`, whose imports may also name files in `directory`.
    fn submit(
        &mut self,
        text: &str,
        label: &str,
        directory: Option<PathBuf>,
    ) -> Result<(), EvalError> {
        let script = Script::new(text, label)?;
        let directories = self.context.import_dirs.clone();
        self.context
            .import_dirs
            .extend(directory.filter(|new| !directories.contains(new)));
        let declared = self.declare(&script, label);
        if declared.is_err() {
            // Its imports must not make those of later lines ambiguous.
            self.context.import_dirs = directories;
        }
        let checked = declared?;
        match (&mut self.engine, checked) {
            #[cfg(unix)]
            (Engine::Persistent(engine), _) => engine.execute(&script, label),
            (Engine::Fresh { timeout }, Some(checked)) if script.runs() => {
                checked.compile(&self.context)?.stream(*timeout)
            }
            _ => Ok(()),
        }
    }

    /// Remember a script's definitions. An engine that starts a program for
    /// every line checks the whole script to do so.
    fn declare(&mut self, script: &Script, label: &str) -> Result<Option<Checked>, EvalError> {
        let checked = match &mut self.engine {
            #[cfg(unix)]
            Engine::Persistent(engine) => {
                engine.import_from(&self.context.import_dirs);
                engine.declare(script, label)?;
                None
            }
            Engine::Fresh { .. } if script.only_calls_main() && self.definitions.has_main() => {
                let program = Script::new("", label)?.remembering(self.definitions.source());
                Some(program.check(&self.context)?)
            }
            Engine::Fresh { .. } => {
                let remembered = self.definitions.source_without(script.items());
                Some(
                    script
                        .clone()
                        .remembering(remembered)
                        .check(&self.context)?,
                )
            }
        };
        self.definitions.add(script.items());
        Ok(checked)
    }

    fn type_of(&mut self, expression: &str) -> Result<String, EvalError> {
        if expression.is_empty() {
            return Err(EvalError::Message(
                "`:type` needs an expression, as in `:type 1 + 2`".into(),
            ));
        }
        match &mut self.engine {
            #[cfg(unix)]
            Engine::Persistent(engine) => {
                engine.import_from(&self.context.import_dirs);
                engine.type_of(expression)
            }
            Engine::Fresh { .. } => Script::new(expression, LABEL)?
                .remembering(self.definitions.source_without(std::iter::empty()))
                .type_of(&self.context),
        }
    }

    fn load(&mut self, path: &str) -> Result<(), EvalError> {
        if path.is_empty() {
            return Err(EvalError::Message(
                "`:load` needs a file, as in `:load shapes.hew`".into(),
            ));
        }
        let unreadable =
            |error: std::io::Error| EvalError::Message(format!("cannot read {path}: {error}"));
        let file = self
            .directory
            .join(path)
            .canonicalize()
            .map_err(unreadable)?;
        let source = std::fs::read_to_string(&file).map_err(unreadable)?;
        self.submit(&source, path, file.parent().map(Path::to_owned))?;
        let script = Script::new(&source, path)?;
        let count = script.items().count();
        println!(
            "Loaded {path}: {count} definition{}.",
            if count == 1 { "" } else { "s" }
        );
        if self.keeps_values() && script.items().any(defines_main) {
            println!("Its `main` has not run; type `main()` to run it.");
        }
        Ok(())
    }

    fn values(&self) -> Vec<Value> {
        match &self.engine {
            #[cfg(unix)]
            Engine::Persistent(engine) => engine.values(),
            Engine::Fresh { .. } => Vec::new(),
        }
    }

    fn keeps_values(&self) -> bool {
        !matches!(self.engine, Engine::Fresh { .. })
    }

    #[cfg_attr(
        not(unix),
        expect(
            clippy::unnecessary_wraps,
            reason = "only a live engine can fail to clear"
        )
    )]
    fn clear(&mut self) -> Result<(), EvalError> {
        let (definitions, values) = (self.definitions.len(), self.values().len());
        #[cfg(unix)]
        if let Engine::Persistent(engine) = &mut self.engine {
            engine.clear()?;
        }
        self.definitions.clear();
        self.context = Context::new(&self.directory, None);
        let count = |count: usize, what: &str| {
            format!("{count} {what}{}", if count == 1 { "" } else { "s" })
        };
        println!(
            "Cleared {} and {}.",
            count(definitions, "definition"),
            count(values, "value")
        );
        Ok(())
    }

    fn list(&self) {
        let values = self.values();
        if self.definitions.len() == 0 && values.is_empty() {
            println!("Nothing defined yet.");
        }
        for header in self.definitions.headers() {
            println!("{header}");
        }
        for value in values {
            println!("{value}");
        }
    }

    /// Run a prompt command. Returns whether it ends the prompt.
    fn command(&mut self, command: ReplCommand) -> Result<bool, EvalError> {
        match command {
            ReplCommand::Quit => return Ok(true),
            ReplCommand::Help => print!(
                "{COMMANDS}{}",
                if self.keeps_values() {
                    KEEPS_VALUES
                } else {
                    FORGETS_VALUES
                }
            ),
            ReplCommand::Session => self.list(),
            ReplCommand::Clear => self.clear()?,
            ReplCommand::Type(expression) => println!("{}", self.type_of(&expression)?),
            ReplCommand::Load(path) => self.load(&path)?,
            ReplCommand::Unknown(command) => {
                return Err(EvalError::Message(format!(
                    "unknown command `:{command}`; `:help` lists them"
                )))
            }
        }
        Ok(false)
    }

    /// Run one input. Returns whether it ends the prompt.
    fn answer(&mut self, input: &str) -> bool {
        let result = match classify::classify(input) {
            classify::InputKind::Command(command) => self.command(command),
            _ => self.submit(input, LABEL, None).map(|()| false),
        };
        // Program output shares this stream.
        let _ = std::io::stdout().flush();
        result.unwrap_or_else(|error| {
            report(error);
            self.failed = true;
            false
        })
    }
}

fn report(error: EvalError) {
    match error {
        EvalError::Reported => {}
        EvalError::Message(message) => {
            crate::diagnostic::emit_plain_diagnostic_line(&format!("error: {message}"));
        }
        EvalError::Ended(end) => {
            let (code, signal) = match end {
                // The program has said why itself.
                crate::process::ProgramEnd::Exited(1) => return,
                crate::process::ProgramEnd::Exited(code) => (code, None),
                crate::process::ProgramEnd::Signalled(signal) => (1, Some(signal)),
            };
            eprintln!("{}", super::outcome::describe_runtime_failure(code, signal));
        }
        EvalError::RuntimeFailure { stderr, .. } => eprint!("{stderr}"),
    }
}

/// Completes prompt commands and the names defined so far.
struct Names(Vec<String>);

impl rustyline::completion::Completer for Names {
    type Candidate = String;

    fn complete(
        &self,
        line: &str,
        position: usize,
        _: &rustyline::Context<'_>,
    ) -> rustyline::Result<(usize, Vec<String>)> {
        let typed = &line[..position];
        let start = typed
            .rfind(|c: char| !(c.is_alphanumeric() || c == '_'))
            .map_or(0, |at| {
                at + typed[at..].chars().next().map_or(1, char::len_utf8)
            });
        let start = if typed.starts_with(':') && start == 1 {
            0
        } else {
            start
        };
        let word = &typed[start..];
        let mut names: Vec<_> = self
            .0
            .iter()
            .filter(|name| !word.is_empty() && name.starts_with(word))
            .cloned()
            .collect();
        names.sort();
        names.dedup();
        Ok((start, names))
    }
}

impl rustyline::hint::Hinter for Names {
    type Hint = String;
}

impl rustyline::highlight::Highlighter for Names {
    fn highlight_prompt<'b, 's: 'b, 'p: 'b>(&'s self, prompt: &'p str, _: bool) -> Cow<'b, str> {
        Cow::Borrowed(prompt)
    }
}

impl rustyline::validate::Validator for Names {}

impl rustyline::Helper for Names {}

type Editor = rustyline::Editor<Names, DefaultHistory>;

/// Read one whole input, however many lines it takes. `None` ends the prompt.
fn read_input(editor: &mut Editor, terminal: bool) -> rustyline::Result<Option<String>> {
    let (first, more) = if terminal {
        ("hew> ", "...  ")
    } else {
        ("", "")
    };
    let mut input = String::new();
    loop {
        match editor.readline(if input.is_empty() { first } else { more }) {
            Ok(line) => {
                input.push_str(&line);
                if classify::input_completeness(&input) != InputCompleteness::Incomplete {
                    return Ok(Some(input));
                }
                input.push('\n');
            }
            Err(ReadlineError::Interrupted) => input.clear(),
            Err(ReadlineError::Eof) if input.is_empty() => return Ok(None),
            Err(ReadlineError::Eof) => return Ok(Some(input)),
            Err(error) => return Err(error),
        }
    }
}

/// Run the prompt until its input ends.
///
/// On a terminal it greets, prompts, completes names and keeps a history.
/// Piped input gets none of these, only the results. Returns whether piped
/// input held a line that failed.
pub(super) fn run(
    context: Context,
    directory: &Path,
    timeout: Option<Duration>,
    quiet: bool,
) -> Result<bool, Box<dyn std::error::Error>> {
    let terminal = std::io::stdin().is_terminal() && std::io::stdout().is_terminal();
    let config = rustyline::Config::builder()
        // A program may leave the cursor in the middle of a line.
        .check_cursor_position(terminal)
        .completion_type(rustyline::CompletionType::List)
        .build();
    let mut editor = Editor::with_config(config)?;
    let history = terminal.then(|| hew_pkg::config::hew_home().join("eval_history"));
    if let Some(history) = &history {
        // There is none before the first session.
        let _ = editor.load_history(history);
    }
    let engine = start_engine(&context, directory, timeout, terminal)?;
    if terminal && !quiet {
        println!(
            "Hew {} (:help for commands, Ctrl-D to leave)",
            hew_compile::VERSION
        );
    }
    let mut prompt = Prompt {
        engine,
        context,
        directory: directory.to_owned(),
        definitions: Definitions::default(),
        failed: false,
    };
    if !prompt.keeps_values() && terminal && !quiet {
        println!("Values do not carry over between lines here; :help says more.");
    }
    loop {
        if terminal {
            editor.set_helper(Some(Names(known_names(&prompt))));
        }
        let Some(input) = read_input(&mut editor, terminal)? else {
            break;
        };
        let input = input.trim();
        if input.is_empty() {
            continue;
        }
        let _ = editor.add_history_entry(input);
        if prompt.answer(input) {
            break;
        }
    }
    if let Some(history) = history {
        let kept = history
            .parent()
            .map_or(Ok(()), std::fs::create_dir_all)
            .map_err(ReadlineError::from)
            .and_then(|()| editor.append_history(&history));
        if let Err(error) = kept {
            eprintln!("warning: cannot save {}: {error}", history.display());
        }
    }
    #[cfg(unix)]
    if let Engine::Persistent(engine) = &mut prompt.engine {
        engine.finish().unwrap_or_else(report);
    }
    if prompt.failed && !terminal && !prompt.keeps_values() {
        eprint!("{FORGETS_VALUES}");
    }
    Ok(prompt.failed && !terminal)
}

#[cfg_attr(
    not(unix),
    expect(
        unused_variables,
        clippy::unnecessary_wraps,
        reason = "only Unix has an engine to start"
    )
)]
fn start_engine(
    context: &Context,
    directory: &Path,
    timeout: Option<Duration>,
    terminal: bool,
) -> Result<Engine, Box<dyn std::error::Error>> {
    #[cfg(unix)]
    match Persistent::start(context, directory, timeout, terminal) {
        Ok(engine) => return Ok(Engine::Persistent(Box::new(engine))),
        Err(StartError::Unavailable(reason)) => {
            eprintln!("warning: this prompt cannot keep values: {reason}");
        }
        Err(StartError::Failed(error)) => return Err(error.to_string().into()),
    }
    Ok(Engine::Fresh { timeout })
}

fn known_names(prompt: &Prompt) -> Vec<String> {
    [":help", ":session", ":type", ":load", ":clear", ":quit"]
        .into_iter()
        .map(str::to_owned)
        .chain(prompt.definitions.names().map(str::to_owned))
        .chain(prompt.values().into_iter().map(|value| value.name))
        .collect()
}
