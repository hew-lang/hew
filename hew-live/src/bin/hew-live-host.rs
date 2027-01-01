//! One persistent execution process, separate from the compiler's static runtime.

use std::collections::btree_map::Entry;
use std::collections::BTreeMap;
use std::ffi::CString;
use std::io::{BufRead, BufReader, Write};
use std::net::{SocketAddr, TcpStream};
use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{mpsc, Arc};

use clap::Parser;
use hew_live::{
    native::{Manifest, NativeHost},
    session::NativeSession,
};
use serde::Deserialize;
use serde_json::{json, Value};

type Result<T> = std::result::Result<T, Box<dyn std::error::Error + Send + Sync>>;

#[derive(Debug, Parser)]
#[command(about = "Runs what is typed at the hew eval prompt")]
struct Args {
    #[arg(long)]
    runtime: PathBuf,
    #[arg(long)]
    compiler: String,
    #[arg(long)]
    target: String,
    /// The local parent owns this control listener. Program I/O uses stdio.
    #[arg(long)]
    control: SocketAddr,
}

#[derive(Debug, Deserialize)]
#[serde(tag = "op", rename_all = "snake_case", deny_unknown_fields)]
enum Request {
    Prepare {
        id: u64,
        module: PathBuf,
        manifest: Manifest,
    },
    Execute {
        id: u64,
        entry: String,
        slot_count: usize,
    },
    Inspect,
    Release {
        slots: Vec<usize>,
    },
    Clear,
    Retire {
        id: u64,
    },
    Collect,
    Quit,
}

/// A terminal sends its Ctrl-C to every process of the foreground job. Between
/// submissions it belongs to the prompt, and must not cost the session its
/// values; during one it stops the program at once, whatever handler the
/// runtime or an earlier submission left.
struct Interrupts {
    #[cfg(unix)]
    of_program: libc::sighandler_t,
}

impl Interrupts {
    fn hold() -> Self {
        #[cfg(windows)]
        console::answer_first();
        Self {
            // SAFETY: only sets a signal disposition.
            #[cfg(unix)]
            of_program: unsafe { libc::signal(libc::SIGINT, libc::SIG_IGN) },
        }
    }

    /// Hold them again after code that sets its own disposition.
    #[allow(
        clippy::unused_self,
        reason = "only a holder can hold again, on every platform"
    )]
    fn hold_again(&self) {
        // SAFETY: only sets a signal disposition.
        #[cfg(unix)]
        unsafe {
            libc::signal(libc::SIGINT, libc::SIG_IGN);
        }
        #[cfg(windows)]
        console::answer_first();
    }

    fn release_during<T>(&self, submission: impl FnOnce() -> T) -> T {
        #[cfg(unix)]
        // SAFETY: restores the disposition this process started with.
        unsafe {
            libc::signal(libc::SIGINT, self.of_program);
        }
        #[cfg(windows)]
        console::SUBMISSION_RUNS.store(true, Ordering::SeqCst);
        let result = submission();
        #[cfg(windows)]
        console::SUBMISSION_RUNS.store(false, Ordering::SeqCst);
        self.hold_again();
        result
    }
}

/// Windows asks a process's handlers about Ctrl-C, latest first, on a thread
/// of its own.
#[cfg(windows)]
mod console {
    use std::sync::atomic::{AtomicBool, Ordering};

    use windows_sys::Win32::Foundation::STATUS_CONTROL_C_EXIT;
    use windows_sys::Win32::System::Console::{SetConsoleCtrlHandler, CTRL_C_EVENT};
    use windows_sys::Win32::System::Threading::{GetCurrentProcess, TerminateProcess};

    pub static SUBMISSION_RUNS: AtomicBool = AtomicBool::new(false);

    unsafe extern "system" fn answer(event: u32) -> i32 {
        if event != CTRL_C_EVENT {
            return 0;
        }
        if SUBMISSION_RUNS.load(Ordering::SeqCst) {
            // SAFETY: ends this process, as an unhandled Ctrl-C does.
            unsafe { TerminateProcess(GetCurrentProcess(), STATUS_CONTROL_C_EXIT.cast_unsigned()) };
        }
        1
    }

    /// Answer before any handler installed until now.
    pub fn answer_first() {
        // SAFETY: registers a handler with the signature the console expects.
        unsafe {
            SetConsoleCtrlHandler(Some(answer), 0);
            SetConsoleCtrlHandler(Some(answer), 1);
        }
    }
}

/// Whether a submission runs and whether the parent is still there. Each side
/// records its own fact before it reads the other's, so a submission that
/// starts as the parent goes away is seen by at least one of them.
#[derive(Default)]
struct Parent {
    executing: AtomicBool,
    gone: AtomicBool,
}

impl Parent {
    /// Start a submission, unless nobody is left to stop it.
    fn begin(&self) -> bool {
        self.executing.store(true, Ordering::SeqCst);
        !self.gone.load(Ordering::SeqCst)
    }

    fn finish(&self) {
        self.executing.store(false, Ordering::SeqCst);
    }

    /// Record the disconnect. Returns whether a submission may be running.
    fn leave(&self) -> bool {
        self.gone.store(true, Ordering::SeqCst);
        self.executing.load(Ordering::SeqCst)
    }
}

/// Pass requests on, ending the process when the parent goes away during a
/// submission that may never return.
fn receive_requests(
    reader: BufReader<TcpStream>,
    parent: Arc<Parent>,
) -> mpsc::Receiver<std::io::Result<String>> {
    let (send, receive) = mpsc::channel();
    std::thread::spawn(move || {
        for line in reader.lines() {
            if send.send(line).is_err() {
                return;
            }
        }
        if parent.leave() {
            std::process::exit(1);
        }
    });
    receive
}

fn run(args: &Args) -> Result<()> {
    let interrupts = Interrupts::hold();
    if !args.control.ip().is_loopback() {
        return Err("live control must connect to a local parent".into());
    }
    // Keep ordinary Hew stdout/stderr separate from ordered control replies.
    // Commands are never retried by this worker.
    let mut control = TcpStream::connect(args.control)?;
    control.set_nodelay(true)?;
    // Prove to the parent that this is the worker it started; other local
    // processes can reach its loopback listener too.
    let token = std::env::var(hew_live::CONTROL_TOKEN_ENV)
        .map_err(|_| format!("{} is not set", hew_live::CONTROL_TOKEN_ENV))?;
    std::env::remove_var(hew_live::CONTROL_TOKEN_ENV);
    control.write_all(token.as_bytes())?;
    control.write_all(b"\n")?;
    control.flush()?;
    let parent = Arc::new(Parent::default());
    let requests = receive_requests(BufReader::new(control.try_clone()?), parent.clone());
    // SAFETY: the trusted local worker links no static runtime and is launched
    // by the same-build compiler with private prepared artefacts.
    let host = unsafe { NativeHost::open(&args.runtime, &args.compiler, &args.target)? };
    let mut session = NativeSession::new(host.clone())?;
    // The session starts the runtime, which handles Ctrl-C its own way.
    interrupts.hold_again();
    let mut generations = BTreeMap::new();
    for line in requests {
        let request = serde_json::from_str::<Request>(&line?);
        let quit = matches!(request, Ok(Request::Quit));
        let reply: Result<Value> = (|| {
            Ok(match request? {
                Request::Prepare {
                    id,
                    module,
                    manifest,
                } => {
                    let Entry::Vacant(entry) = generations.entry(id) else {
                        return Err(format!("generation {id} is already prepared").into());
                    };
                    // SAFETY: only the trusted compiler controls this channel;
                    // native loading is not an isolation boundary.
                    let generation = entry.insert(unsafe { host.load(&module, &manifest)? });
                    json!({ "prepared": id, "generation": generation.id() })
                }
                Request::Execute {
                    id,
                    entry,
                    slot_count,
                } => {
                    let generation = generations.get(&id).ok_or("unknown generation")?;
                    let entry = CString::new(entry)?;
                    if !parent.begin() {
                        return Err("the prompt has gone away".into());
                    }
                    // SAFETY: the compiler supplies the exact session ABI,
                    // retained types/slots and executable-provenance tracking.
                    let execution = interrupts.release_during(|| unsafe {
                        session.execute(generation, &entry, slot_count)
                    });
                    parent.finish();
                    let execution = execution?;
                    json!({ "execution": execution })
                }
                Request::Inspect => json!({ "slots": session.states() }),
                Request::Release { slots } => json!({
                    "cleanup_faults": session.release(&slots)?,
                    "slots": session.states(),
                }),
                Request::Clear | Request::Quit => json!({ "cleanup_faults": session.clear() }),
                Request::Retire { id } => {
                    generations.remove(&id).ok_or("unknown generation")?;
                    json!({ "collected": host.collect()? })
                }
                Request::Collect => json!({ "collected": host.collect()? }),
            })
        })();
        let reply = reply.unwrap_or_else(|error| json!({ "error": error.to_string() }));
        serde_json::to_writer(&mut control, &reply)?;
        control.write_all(b"\n")?;
        control.flush()?;
        if quit {
            break;
        }
    }
    // A disconnect ends this worker; uncertain work is never replayed. Explicit
    // Quit/Clear return cleanup errors while the parent remains connected.
    let _ = session.clear();
    generations.clear();
    host.collect()?;
    Ok(())
}

fn main() {
    if let Err(error) = run(&Args::parse()) {
        eprintln!("hew-live-host: {error}");
        std::process::exit(1);
    }
}

#[cfg(test)]
mod tests {
    use super::Parent;

    #[test]
    fn nothing_starts_once_the_parent_is_gone() {
        let parent = Parent::default();
        assert!(parent.begin());
        parent.finish();
        assert!(!parent.leave());
        assert!(!parent.begin());
    }

    #[test]
    fn a_parent_that_leaves_sees_the_running_submission() {
        let parent = Parent::default();
        assert!(parent.begin());
        assert!(parent.leave());
    }
}
