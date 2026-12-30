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

/// What a contained command was started with.
#[derive(Debug, Clone, Default)]
pub struct Invocation {
    /// The arguments after the program's name.
    pub args: Vec<OsString>,
    /// Whether the command reports its own failures as JSON.
    pub json: bool,
}

/// How a contained command ended.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Output {
    pub exit: i32,
    pub stdout: String,
    pub stderr: String,
}

struct Current {
    invocation: Invocation,
    stdout: String,
    stderr: String,
}

thread_local! {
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

/// Run `work` as a command of its own on this thread. What it prints through
/// this module, its presentation paths and its type variables are its own, and
/// [`exit`] ends the command, not the process.
///
/// # Errors
///
/// Returns the payload of a panic. What the command was doing is then in an
/// unknown state, so its output is not worth keeping.
pub fn run(
    invocation: Invocation,
    work: impl FnOnce() -> i32,
) -> Result<Output, Box<dyn Any + Send>> {
    let restore = Restore(CURRENT.replace(Some(Current {
        invocation,
        stdout: String::new(),
        stderr: String::new(),
    })));
    let _paths = crate::SourcePathPolicy::default().enter();
    let _variables = hew_types::ty::TypeVarScope::enter();
    let _busy = hew_sir::compiling();
    // Everything the closure can reach is dropped or replaced with the scopes
    // above, and a caller that sees a panic discards the command.
    let exit = std::panic::catch_unwind(AssertUnwindSafe(work))
        .or_else(|payload| payload.downcast::<Exit>().map(|exit| exit.0))?;
    let (stdout, stderr) = CURRENT
        .take()
        .map(|current| (current.stdout, current.stderr))
        .unwrap_or_default();
    drop(restore);
    Ok(Output {
        exit,
        stdout,
        stderr,
    })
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

/// End the command: the process, or only the contained command.
pub fn exit(code: i32) -> ! {
    if contained() {
        std::panic::resume_unwind(Box::new(Exit(code)));
    }
    std::process::exit(code)
}

/// Write to the command's standard output.
///
/// # Panics
///
/// As `print!` does, when the process's standard output cannot be written.
pub fn write_out(text: fmt::Arguments<'_>) {
    let kept = CURRENT.with_borrow_mut(|current| {
        current
            .as_mut()
            .is_some_and(|current| fmt::Write::write_fmt(&mut current.stdout, text).is_ok())
    });
    if !kept {
        std::io::stdout()
            .write_fmt(text)
            .expect("failed printing to stdout");
    }
}

/// Write to the command's standard error.
///
/// # Panics
///
/// As `eprint!` does, when the process's standard error cannot be written.
pub fn write_err(text: fmt::Arguments<'_>) {
    let kept = CURRENT.with_borrow_mut(|current| {
        current
            .as_mut()
            .is_some_and(|current| fmt::Write::write_fmt(&mut current.stderr, text).is_ok())
    });
    if !kept {
        std::io::stderr()
            .write_fmt(text)
            .expect("failed printing to stderr");
    }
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
