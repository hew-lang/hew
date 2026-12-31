//! One command's own arguments, output and exit status.
//!
//! Most `hew` processes run one command and print straight to their standard
//! streams. A process that runs many at once gives each a [`run`] of its own,
//! which keeps what the command prints and turns an exit into its result.

use std::any::Any;
use std::cell::RefCell;
use std::ffi::OsString;
use std::fmt;
use std::io::Write as _;
use std::panic::AssertUnwindSafe;
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};

/// What a contained command was started with.
#[derive(Debug, Clone, Default)]
pub struct Invocation {
    /// The arguments after the program's name.
    pub args: Vec<OsString>,
    /// Whether the command reports its own failures as JSON.
    pub json: bool,
    /// Whether what it prints may use the terminal's colours.
    pub colour: bool,
}

/// How a contained command ended.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Output {
    pub exit: i32,
    pub stdout: String,
    pub stderr: String,
}

/// Where a contained command prints. It keeps the text until it goes live.
#[derive(Debug, Clone, Default)]
pub struct Console(Arc<Mutex<Printed>>);

#[derive(Debug, Default)]
struct Printed {
    stdout: String,
    stderr: String,
    live: bool,
}

impl Console {
    fn printed(&self) -> MutexGuard<'_, Printed> {
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// Print what the command has printed so far on the process's streams, and
    /// everything after it at once.
    ///
    /// # Panics
    ///
    /// As `print!` does, when a stream cannot be written.
    pub fn go_live(&self) {
        let mut printed = self.printed();
        printed.live = true;
        let (stdout, stderr) = printed.take();
        print_out(format_args!("{stdout}"));
        print_err(format_args!("{stderr}"));
    }

    /// The text kept for standard output and standard error.
    #[must_use]
    pub fn take(&self) -> (String, String) {
        self.printed().take()
    }

    fn write_out(&self, text: fmt::Arguments<'_>) {
        let mut printed = self.printed();
        if printed.live {
            print_out(text);
        } else {
            let _ = fmt::Write::write_fmt(&mut printed.stdout, text);
        }
    }

    fn write_err(&self, text: fmt::Arguments<'_>) {
        let mut printed = self.printed();
        if printed.live {
            print_err(text);
        } else {
            let _ = fmt::Write::write_fmt(&mut printed.stderr, text);
        }
    }
}

impl Printed {
    fn take(&mut self) -> (String, String) {
        (
            std::mem::take(&mut self.stdout),
            std::mem::take(&mut self.stderr),
        )
    }
}

fn print_out(text: fmt::Arguments<'_>) {
    std::io::stdout()
        .write_fmt(text)
        .expect("failed printing to stdout");
}

fn print_err(text: fmt::Arguments<'_>) {
    std::io::stderr()
        .write_fmt(text)
        .expect("failed printing to stderr");
}

struct Current {
    invocation: Invocation,
    console: Console,
}

thread_local! {
    static RECORDED: RefCell<Option<String>> = const { RefCell::new(None) };
    static CURRENT: RefCell<Option<Current>> = const { RefCell::new(None) };
}

/// The unwinding payload of [`exit`] in a contained command.
struct Exit(i32);

/// Restores the enclosing command, if any, also when the work panics.
struct Restore(Option<Current>);

impl Drop for Restore {
    fn drop(&mut self) {
        CURRENT.set(self.0.take());
    }
}

/// Run `work` as a command of its own on this thread and keep its output.
/// See [`run_on`].
///
/// # Errors
///
/// Returns the payload of a panic. What the command was doing is then in an
/// unknown state, so its output is not worth keeping.
pub fn run(
    invocation: Invocation,
    work: impl FnOnce() -> i32,
) -> Result<Output, Box<dyn Any + Send>> {
    let console = Console::default();
    let exit = run_on(&console, invocation, work)?;
    let (stdout, stderr) = console.take();
    Ok(Output {
        exit,
        stdout,
        stderr,
    })
}

/// Run `work` as a command of its own on this thread and return its exit
/// status. What it prints through this module goes to `console`, its
/// presentation paths and its type variables are its own, and [`exit`] ends
/// the command, not the process.
///
/// # Errors
///
/// Returns the payload of a panic.
pub fn run_on(
    console: &Console,
    invocation: Invocation,
    work: impl FnOnce() -> i32,
) -> Result<i32, Box<dyn Any + Send>> {
    let _restore = Restore(CURRENT.replace(Some(Current {
        invocation,
        console: console.clone(),
    })));
    let _paths = crate::SourcePathPolicy::default().enter();
    let _variables = hew_types::ty::TypeVarScope::enter();
    let _busy = hew_sir::compiling();
    // Everything the closure can reach is dropped or replaced with the scopes
    // above, and a caller that sees a panic discards the command.
    std::panic::catch_unwind(AssertUnwindSafe(work))
        .or_else(|payload| payload.downcast::<Exit>().map(|exit| exit.0))
}

/// Whether this thread runs a contained command.
#[must_use]
pub fn contained() -> bool {
    CURRENT.with_borrow(Option::is_some)
}

/// The arguments after the program's name.
#[must_use]
pub fn args() -> Vec<OsString> {
    CURRENT
        .with_borrow(|current| {
            current
                .as_ref()
                .map(|current| current.invocation.args.clone())
        })
        .unwrap_or_else(|| std::env::args_os().skip(1).collect())
}

/// Whether a contained command reports its failures as JSON; `None` outside
/// one.
#[must_use]
pub fn json() -> Option<bool> {
    CURRENT.with_borrow(|current| current.as_ref().map(|current| current.invocation.json))
}

/// Whether a contained command may use colours; `None` outside one.
#[must_use]
pub fn colour() -> Option<bool> {
    CURRENT.with_borrow(|current| current.as_ref().map(|current| current.invocation.colour))
}

/// End the command: the process, or only the contained command.
pub fn exit(code: i32) -> ! {
    if contained() {
        std::panic::resume_unwind(Box::new(Exit(code)));
    }
    std::process::exit(code)
}

fn console() -> Option<Console> {
    CURRENT.with_borrow(|current| current.as_ref().map(|current| current.console.clone()))
}

/// Write to the command's standard output.
///
/// # Panics
///
/// As `print!` does, when the process's standard output cannot be written.
pub fn write_out(text: fmt::Arguments<'_>) {
    match console() {
        Some(console) => console.write_out(text),
        None => print_out(text),
    }
}

/// Write to the command's standard error.
///
/// # Panics
///
/// As `eprint!` does, when the process's standard error cannot be written.
pub fn write_err(text: fmt::Arguments<'_>) {
    RECORDED.with_borrow_mut(|recorded| {
        if let Some(recorded) = recorded {
            let _ = fmt::Write::write_fmt(recorded, text);
        }
    });
    match console() {
        Some(console) => console.write_err(text),
        None => print_err(text),
    }
}

/// Run `work` and also return what it writes to the command's standard error,
/// which it still writes.
pub fn record_err<T>(work: impl FnOnce() -> T) -> (T, String) {
    RECORDED.set(Some(String::new()));
    let result = work();
    (result, RECORDED.take().unwrap_or_default())
}

/// `print!` for the command that runs on this thread.
#[macro_export]
macro_rules! out {
    ($($arg:tt)*) => { $crate::command::write_out(::std::format_args!($($arg)*)) };
}

/// `println!` for the command that runs on this thread.
#[macro_export]
macro_rules! outln {
    () => { $crate::out!("\n") };
    ($($arg:tt)*) => {
        $crate::command::write_out(::std::format_args!("{}\n", ::std::format_args!($($arg)*)))
    };
}

/// `eprint!` for the command that runs on this thread.
#[macro_export]
macro_rules! err {
    ($($arg:tt)*) => { $crate::command::write_err(::std::format_args!($($arg)*)) };
}

/// `eprintln!` for the command that runs on this thread.
#[macro_export]
macro_rules! errln {
    () => { $crate::err!("\n") };
    ($($arg:tt)*) => {
        $crate::command::write_err(::std::format_args!("{}\n", ::std::format_args!($($arg)*)))
    };
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_contained_command_keeps_its_output_arguments_and_exit() {
        let invocation = Invocation {
            args: vec!["check".into()],
            json: true,
            colour: false,
        };
        let output = run(invocation, || {
            assert_eq!(args(), ["check"]);
            assert_eq!(json(), Some(true));
            crate::outln!("one {}", 1);
            let inner = run(Invocation::default(), || {
                crate::errln!("inner");
                exit(3)
            });
            assert_eq!(inner.unwrap().stderr, "inner\n");
            crate::err!("two");
            exit(4)
        })
        .unwrap();
        assert_eq!(
            output,
            Output {
                exit: 4,
                stdout: "one 1\n".into(),
                stderr: "two".into()
            }
        );
        assert!(!contained());
    }

    #[test]
    fn a_panic_ends_only_its_command() {
        let ended = run(Invocation::default(), || std::panic::panic_any("broken"));
        assert_eq!(ended.unwrap_err().downcast_ref(), Some(&"broken"));
        assert!(!contained());
        assert_eq!(run(Invocation::default(), || 0).unwrap().exit, 0);
    }
}

/// Render one argument for a command the user can paste into a shell.
///
/// On Windows this leaves a plain path bare, as cmd and `PowerShell` read it.
#[must_use]
pub fn shell_word(word: &str) -> String {
    shell_word_with(word, if cfg!(windows) { "\\~" } else { "" })
}

/// Render one argument for a command that a POSIX shell may also read on
/// Windows, where it would drop the separators of a bare path.
#[must_use]
pub fn portable_shell_word(word: &str) -> String {
    shell_word_with(word, "")
}

/// Quote `word` unless every character is plain or in `also_plain`.
fn shell_word_with(word: &str, also_plain: &str) -> String {
    shell_word_for(word, also_plain, cfg!(windows))
}

/// Quote `word` for the target shell family (`windows` selects Win32 argv
/// escaping plus `cmd.exe`/`PowerShell` metacharacter neutralization).
///
/// Note: `cmd.exe` and `PowerShell` disagree on escaping `%`, `$` and `"` inside
/// double quotes; this escapes backslashes before `"` and at the end per Win32
/// `CommandLineToArgvW` rules, doubles `%` (batch-safe), and backtick-escapes
/// `$`, `` ` ``, `\r` and `\n` for `PowerShell`.
fn shell_word_for(word: &str, also_plain: &str, windows: bool) -> String {
    // zsh expands a leading `=` to the path of a command, and `PowerShell` a
    // leading `~` to the home directory.
    if !word.is_empty()
        && !word.starts_with(['=', '~'])
        && word
            .chars()
            .all(|c| c.is_alphanumeric() || "/._-:+,=@".contains(c) || also_plain.contains(c))
    {
        word.to_owned()
    } else if windows {
        let mut out = String::with_capacity(word.len() + 2);
        out.push('"');
        let mut backslashes = 0_usize;
        for ch in word.chars() {
            if ch == '\\' {
                backslashes += 1;
                continue;
            }
            if ch == '"' {
                for _ in 0..=(backslashes * 2) {
                    out.push('\\');
                }
                out.push('"');
                backslashes = 0;
                continue;
            }
            for _ in 0..backslashes {
                out.push('\\');
            }
            backslashes = 0;
            match ch {
                '%' => out.push_str("%%"),
                '$' => out.push_str("`$"),
                '`' => out.push_str("``"),
                '\r' => out.push_str("`r"),
                '\n' => out.push_str("`n"),
                '\0' => {}
                _ => out.push(ch),
            }
        }
        for _ in 0..(backslashes * 2) {
            out.push('\\');
        }
        out.push('"');
        out
    } else {
        format!("'{}'", word.replace('\'', "'\\''"))
    }
}

#[cfg(test)]
mod quoting {
    #[test]
    fn a_suggested_command_quotes_only_what_a_shell_would_change() {
        assert_eq!(super::shell_word("tests/app.hew"), "tests/app.hew");
        let quote = if cfg!(windows) { '"' } else { '\'' };
        for path in ["my app/main.hew", "~app.hew", "a&b.hew"] {
            assert_eq!(super::shell_word(path), format!("{quote}{path}{quote}"));
        }
        let windows = r"C:\Users\RUNNER~1\app.hew";
        let quoted = format!("{quote}{windows}{quote}");
        assert_eq!(super::portable_shell_word(windows), quoted);
        let expected = if cfg!(windows) {
            windows
        } else {
            quoted.as_str()
        };
        assert_eq!(super::shell_word(windows), expected);
    }

    #[test]
    fn windows_shell_word_escapes_argv_and_metacharacters() {
        let quote = |s: &str| super::shell_word_for(s, "\\~", true);
        assert_eq!(
            quote(r"C:\Users\RUNNER~1\app.hew"),
            r"C:\Users\RUNNER~1\app.hew"
        );
        assert_eq!(quote(r"C:\dir with space\"), r#""C:\dir with space\\""#);
        assert_eq!(quote(r"C:\dir with space\\"), r#""C:\dir with space\\\\""#);
        assert_eq!(quote(r#"a"b"#), r#""a\"b""#);
        assert_eq!(quote(r#"a\"b"#), r#""a\\\"b""#);
        assert_eq!(quote(r#"a\\"b\"#), r#""a\\\\\"b\\""#);
        assert_eq!(quote("%VAR%"), "\"%%VAR%%\"");
        assert_eq!(quote("$(whoami)"), "\"`$(whoami)\"");
        assert_eq!(quote("`id`"), "\"``id``\"");
        assert_eq!(quote("a\nb\rc"), "\"a`nb`rc\"");
        assert_eq!(super::shell_word_for("a'b", "", false), "'a'\\''b'");
    }
}
