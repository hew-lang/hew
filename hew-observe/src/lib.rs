//! TUI actor observer for debugging Hew actor systems.
//!
//! Connects to a running Hew program's profiler HTTP endpoint
//! (enabled via `HEW_PPROF=:port` or `HEW_PPROF=auto`) and displays
//! its actors, waits, messages and crashes. [`engine`] reads and joins that
//! state without a terminal.

pub mod engine;
mod tui;

use std::fmt;
use std::io;
use std::io::IsTerminal as _;
use std::path::Path;
use std::time::{Duration, Instant};
#[cfg(unix)]
use std::time::{SystemTime, UNIX_EPOCH};

use crossterm::event::{self, Event, KeyEventKind};
use crossterm::terminal::{
    disable_raw_mode, enable_raw_mode, EnterAlternateScreen, LeaveAlternateScreen,
};
use crossterm::ExecutableCommand as _;
use engine::client::ClientError;
#[cfg(unix)]
use engine::discovery;
use engine::program::{read_recording, Launch};
use engine::session::Session;
use ratatui::backend::CrosstermBackend;
use ratatui::Terminal;
use tui::{keys, ui, view::App};

/// The interval at which a program that the observer started is looked at.
const PROGRAM_POLL: Duration = Duration::from_millis(50);

/// TUI actor observer for Hew — inspect actors, messages, and crashes in real time.
#[derive(clap::Args, Debug)]
pub struct Options {
    /// Profiler endpoint as host:port or an HTTP or HTTPS URL.
    #[arg(long)]
    addr: Option<String>,

    /// Connect to processes by PID (via unix socket discovery; repeatable).
    #[arg(long, value_delimiter = ',')]
    pid: Vec<u32>,

    /// List discovered profiler processes and exit.
    #[arg(long)]
    list: bool,

    /// Additional node endpoints for multi-node observation (repeatable).
    #[arg(long = "node")]
    node: Vec<String>,

    /// Refresh interval in milliseconds
    #[arg(long, default_value_t = 1000)]
    refresh_ms: u64,

    /// Start in demo mode with sample data (no HTTP connection)
    #[arg(long)]
    demo: bool,
}

#[derive(Debug)]
enum ConnectError {
    #[cfg_attr(
        not(unix),
        expect(dead_code, reason = "built only by the unix profiler discovery")
    )]
    NoProfilerForPid(u32),
    #[cfg(unix)]
    MultipleProfilers(Vec<AmbiguousProfiler>),
    ClientInit(ClientError),
}

impl PartialEq for ConnectError {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::NoProfilerForPid(lhs), Self::NoProfilerForPid(rhs)) => lhs == rhs,
            #[cfg(unix)]
            (Self::MultipleProfilers(lhs), Self::MultipleProfilers(rhs)) => lhs == rhs,
            (Self::ClientInit(lhs), Self::ClientInit(rhs)) => lhs.to_string() == rhs.to_string(),
            _ => false,
        }
    }
}

impl Eq for ConnectError {}

#[cfg(unix)]
#[derive(Debug, Clone, PartialEq, Eq)]
struct AmbiguousProfiler {
    pid: u32,
    program: String,
    uptime_secs: u64,
}

impl fmt::Display for ConnectError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::NoProfilerForPid(pid) => write!(
                f,
                "No profiler found for PID {pid} — \
                 run 'hew observe --list' to see active profilers"
            ),
            #[cfg(unix)]
            Self::MultipleProfilers(profilers) => {
                write!(
                    f,
                    "Multiple profilers running — \
                     use --pid to select one (try 'hew observe --list' for details):"
                )?;
                for profiler in profilers {
                    write!(
                        f,
                        "\n  --pid {}  {}  (up {}s)",
                        profiler.pid, profiler.program, profiler.uptime_secs,
                    )?;
                }
                Ok(())
            }
            Self::ClientInit(error) => {
                write!(f, "Failed to initialize profiler client: {error}")
            }
        }
    }
}

impl std::error::Error for ConnectError {}

/// Resolve which profiler(s) to connect to, returning the session.
fn connect(cli: &Options) -> Result<Session, ConnectError> {
    if cli.demo {
        return Ok(tui::demo::session());
    }

    // Explicit --addr: TCP mode (backward compatible).
    if let Some(addr) = &cli.addr {
        let mut addrs = vec![addr.clone()];
        for n in &cli.node {
            if !addrs.contains(n) {
                addrs.push(n.clone());
            }
        }
        return Session::tcp(&addrs).map_err(ConnectError::ClientInit);
    }

    // Unix socket discovery (--pid, auto-discover).
    #[cfg(unix)]
    {
        connect_with(
            cli,
            discovery::find_by_pid,
            discovery::scan_profilers,
            unix_now_secs(),
        )
    }

    // Non-unix fallback: no discovery available, use TCP default.
    #[cfg(not(unix))]
    {
        let _ = &cli.pid; // suppress unused warning
        eprintln!(
            "note: automatic discovery is not available on this platform — \
             use --addr host:port to specify the profiler address (falling back to localhost:6060)"
        );
        Session::tcp(&["localhost:6060".to_owned()]).map_err(ConnectError::ClientInit)
    }
}

#[cfg(unix)]
fn connect_with<FindByPid, ScanProfilers>(
    cli: &Options,
    find_by_pid: FindByPid,
    scan_profilers: ScanProfilers,
    now_secs: u64,
) -> Result<Session, ConnectError>
where
    FindByPid: FnMut(u32) -> Option<discovery::DiscoveredProfiler>,
    ScanProfilers: FnOnce() -> Vec<discovery::DiscoveredProfiler>,
{
    if !cli.pid.is_empty() {
        let mut find_by_pid = find_by_pid;
        let mut profilers = Vec::new();
        for &pid in &cli.pid {
            if profilers
                .iter()
                .any(|profiler: &discovery::DiscoveredProfiler| profiler.pid == pid)
            {
                continue;
            }
            profilers.push(find_by_pid(pid).ok_or(ConnectError::NoProfilerForPid(pid))?);
        }
        if profilers.len() == 1 {
            let profiler = &profilers[0];
            return Ok(Session::unix(&profiler.socket_path, &profiler.program));
        }
        let targets = profilers
            .into_iter()
            .map(|profiler| {
                let label = format!("{} (PID {})", profiler.program, profiler.pid);
                (profiler.socket_path, label)
            })
            .collect::<Vec<_>>();
        return Ok(Session::unix_multi(&targets));
    }

    let profilers = scan_profilers();
    match profilers.len() {
        0 => {
            // No profilers yet — start in waiting mode, re-discover will
            // pick one up when it appears.
            Ok(Session::waiting())
        }
        1 => {
            let profiler = &profilers[0];
            Ok(Session::discovered(
                &profiler.socket_path,
                &profiler.program,
            ))
        }
        _ => Err(ConnectError::MultipleProfilers(
            profilers
                .into_iter()
                .map(|profiler| AmbiguousProfiler {
                    pid: profiler.pid,
                    program: profiler.program,
                    uptime_secs: now_secs.saturating_sub(profiler.started),
                })
                .collect(),
        )),
    }
}

#[cfg(unix)]
fn unix_now_secs() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |duration| duration.as_secs())
}

#[cfg(unix)]
fn list_profilers() {
    let profilers = discovery::scan_profilers();
    if profilers.is_empty() {
        println!("No Hew profilers discovered.");
        return;
    }

    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |d| d.as_secs());

    println!("{:<8} {:<20} {:<12} SOCKET", "PID", "PROGRAM", "UPTIME");
    for p in &profilers {
        let uptime = now.saturating_sub(p.started);
        let uptime_str = if uptime >= 3600 {
            format!("{}h {}m", uptime / 3600, (uptime % 3600) / 60)
        } else if uptime >= 60 {
            format!("{}m {}s", uptime / 60, uptime % 60)
        } else {
            format!("{uptime}s")
        };
        println!(
            "{:<8} {:<20} {:<12} {}",
            p.pid,
            p.program,
            uptime_str,
            p.socket_path.display(),
        );
    }
}

enum Input {
    None,
    Ready,
    /// The terminal is gone.
    Closed,
}

/// Wait for a key or a resize.
fn input_within(wait: Duration) -> io::Result<Input> {
    // `event::poll` never returns once the terminal has hung up, so the wait
    // happens here, where a hang-up can be told apart.
    #[cfg(unix)]
    let wait = if io::stdin().is_terminal() {
        let mut stdin = libc::pollfd {
            fd: libc::STDIN_FILENO,
            events: libc::POLLIN,
            revents: 0,
        };
        let millis = i32::try_from(wait.as_millis()).unwrap_or(i32::MAX);
        // SAFETY: the call reads and writes this one entry.
        unsafe { libc::poll(&raw mut stdin, 1, millis) };
        if stdin.revents & (libc::POLLHUP | libc::POLLERR) != 0 {
            return Ok(Input::Closed);
        }
        Duration::ZERO
    } else {
        wait
    };
    Ok(if event::poll(wait)? {
        Input::Ready
    } else {
        Input::None
    })
}

fn run_app(cli: &Options, session: Session) -> Result<(), Box<dyn std::error::Error>> {
    let mut terminal = Terminal::new(CrosstermBackend::new(io::stdout()))?;
    let refresh = Duration::from_millis(cli.refresh_ms);
    let mut app = App::new(session);
    let mut next_read = Instant::now();
    loop {
        app.poll_program();
        if app.session.must_stop() {
            return Ok(());
        }
        if Instant::now() >= next_read {
            app.session.refresh();
            next_read = Instant::now() + refresh;
        }
        terminal.draw(|f| ui::draw(f, &mut app))?;
        let mut wait = next_read.saturating_duration_since(Instant::now());
        if app.session.program().is_some() {
            wait = wait.min(PROGRAM_POLL);
        }
        match input_within(wait)? {
            Input::None => continue,
            Input::Closed => return Ok(()),
            Input::Ready => {}
        }
        // Take a burst of input, such as a held key, before drawing again.
        while event::poll(Duration::ZERO)? {
            if let Event::Key(key) = event::read()? {
                if key.kind != KeyEventKind::Release && !keys::handle(&mut app, key) {
                    return Ok(());
                }
            }
        }
    }
}

/// Run the actor observer, or list discovered processes without a terminal.
///
/// # Errors
/// Returns connection or terminal errors after restoring the terminal state.
pub fn run(cli: &Options) -> Result<(), Box<dyn std::error::Error>> {
    if cli.list {
        #[cfg(unix)]
        list_profilers();
        #[cfg(not(unix))]
        println!("Discovery is not available on this platform. Use --addr host:port.");
        return Ok(());
    }

    let session = connect(cli)?;
    require_terminal()?;
    show(cli, session)
}

/// Follow a program that the caller started, from its start past its end.
///
/// # Errors
/// Returns terminal errors after restoring the terminal state.
pub fn run_launched(cli: &Options, launch: Launch) -> Result<(), Box<dyn std::error::Error>> {
    require_terminal()?;
    show(cli, Session::launched(launch))
}

/// Show the file that a program wrote for `HEW_OBSERVE_RECORD`.
///
/// # Errors
/// Returns an error for a file that is no recording, and terminal errors after
/// restoring the terminal state.
pub fn run_recorded(cli: &Options, path: &Path) -> Result<(), Box<dyn std::error::Error>> {
    let recording = read_recording(path)
        .map_err(|error| io::Error::other(format!("{}: {error}", path.display())))?;
    require_terminal()?;
    let name = path.file_name().unwrap_or(path.as_os_str());
    show(cli, Session::recorded(&name.to_string_lossy(), recording))
}

/// The observer draws, so it needs a terminal.
///
/// # Errors
/// When standard output is not one.
pub fn require_terminal() -> io::Result<()> {
    if io::stdout().is_terminal() {
        return Ok(());
    }
    Err(io::Error::other(
        "hew observe requires a terminal (stdout is not a TTY); \
         use the HTTP endpoints directly in non-interactive contexts.",
    ))
}

fn show(cli: &Options, session: Session) -> Result<(), Box<dyn std::error::Error>> {
    enable_raw_mode()?;
    let _terminal = TerminalSession;
    io::stdout().execute(EnterAlternateScreen)?;
    run_app(cli, session)
}

/// Restore the terminal on both successful exit and I/O failure.
struct TerminalSession;

impl Drop for TerminalSession {
    fn drop(&mut self) {
        let _ = disable_raw_mode();
        let _ = io::stdout().execute(LeaveAlternateScreen);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pid_option_accepts_repeated_and_comma_separated_values() {
        use clap::Parser as _;

        #[derive(clap::Parser)]
        struct Cli {
            #[command(flatten)]
            observe: Options,
        }

        let cli = Cli::try_parse_from(["hew-observe", "--pid", "101", "--pid", "202,303"])
            .expect("parse repeated PIDs");
        assert_eq!(cli.observe.pid, vec![101, 202, 303]);
    }

    #[cfg(unix)]
    fn cli(pid: &[u32]) -> Options {
        Options {
            addr: None,
            pid: pid.to_vec(),
            list: false,
            node: Vec::new(),
            refresh_ms: 1_000,
            demo: false,
        }
    }

    #[cfg(unix)]
    fn profiler(pid: u32, program: &str, started: u64) -> discovery::DiscoveredProfiler {
        discovery::DiscoveredProfiler {
            pid,
            socket_path: std::path::PathBuf::from(format!("/tmp/hew-profilers-{pid}.sock")),
            started,
            program: program.to_owned(),
        }
    }

    #[cfg(unix)]
    #[test]
    fn invalid_pid_returns_error() {
        let error = connect_with(&cli(&[42]), |_| None, || panic!("unexpected scan"), 1_000)
            .expect_err("invalid --pid should fail");

        assert_eq!(error, ConnectError::NoProfilerForPid(42));
        let msg = error.to_string();
        assert!(
            msg.contains("No profiler found for PID 42"),
            "unexpected message: {msg}"
        );
        assert!(msg.contains("--list"), "error should suggest --list: {msg}");
    }

    #[cfg(unix)]
    #[test]
    fn multiple_pids_connect_in_requested_order_and_deduplicate() {
        let mut looked_up = Vec::new();
        let session = connect_with(
            &cli(&[202, 101, 202]),
            |pid| {
                looked_up.push(pid);
                Some(profiler(pid, "worker", 900))
            },
            || panic!("unexpected scan"),
            1_000,
        )
        .expect("multiple PIDs should connect");

        assert_eq!(looked_up, vec![202, 101]);
        assert!(session.is_multi_node());
        assert_eq!(session.configured_nodes(), 2);
        assert_eq!(session.active_node(), "worker (PID 202)");
    }

    #[cfg(unix)]
    #[test]
    fn missing_pid_in_selection_reports_that_pid() {
        let error = connect_with(
            &cli(&[101, 202]),
            |pid| (pid == 101).then(|| profiler(pid, "worker", 900)),
            || panic!("unexpected scan"),
            1_000,
        )
        .expect_err("a missing PID should fail the selection");

        assert_eq!(error, ConnectError::NoProfilerForPid(202));
    }

    #[cfg(unix)]
    #[test]
    fn ambiguous_profilers_return_error() {
        let error = connect_with(
            &cli(&[]),
            |_| panic!("unexpected pid lookup"),
            || vec![profiler(101, "alpha", 900), profiler(202, "beta", 980)],
            1_000,
        )
        .expect_err("ambiguous auto-discovery should fail");

        assert_eq!(
            error,
            ConnectError::MultipleProfilers(vec![
                AmbiguousProfiler {
                    pid: 101,
                    program: "alpha".to_owned(),
                    uptime_secs: 100,
                },
                AmbiguousProfiler {
                    pid: 202,
                    program: "beta".to_owned(),
                    uptime_secs: 20,
                },
            ]),
        );
        let msg = error.to_string();
        assert!(
            msg.contains("--pid 101") && msg.contains("alpha"),
            "should list first profiler: {msg}"
        );
        assert!(
            msg.contains("--pid 202") && msg.contains("beta"),
            "should list second profiler: {msg}"
        );
        assert!(msg.contains("--list"), "error should suggest --list: {msg}");
        assert!(msg.contains("--pid"), "error should suggest --pid: {msg}");
    }

    #[cfg(unix)]
    #[test]
    fn no_profilers_returns_waiting_session() {
        // Zero discovered profilers → observer starts in waiting mode.
        let session = connect_with(
            &cli(&[]),
            |_| panic!("unexpected pid lookup"),
            Vec::new,
            1_000,
        )
        .expect("zero profilers should not fail — waiting mode");

        assert!(
            session.is_waiting(),
            "should be in waiting mode when no profilers found"
        );
    }

    #[cfg(unix)]
    #[test]
    fn single_profiler_auto_connects() {
        let session = connect_with(
            &cli(&[]),
            |_| panic!("unexpected pid lookup"),
            || vec![profiler(55, "myapp", 900)],
            1_000,
        )
        .expect("single profiler should auto-connect");

        assert!(
            !session.is_waiting(),
            "should not be in waiting mode with one profiler"
        );
    }

    #[test]
    fn explicit_addr_deduplicates_multi_node_targets() {
        let session = connect(&Options {
            addr: Some("alpha:6060".to_owned()),
            pid: Vec::new(),
            list: false,
            node: vec![
                "beta:6061".to_owned(),
                "alpha:6060".to_owned(),
                "gamma:6062".to_owned(),
                "beta:6061".to_owned(),
            ],
            refresh_ms: 1_000,
            demo: false,
        })
        .expect("explicit --addr should connect");

        assert!(session.is_multi_node());
        assert_eq!(session.configured_nodes(), 3);
        assert_eq!(session.active_node(), "alpha:6060");
    }
}
