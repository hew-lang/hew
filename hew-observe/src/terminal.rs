//! `hew observe` in a terminal.

use std::fmt;
use std::io;
use std::io::IsTerminal as _;
use std::path::Path;
use std::time::{Duration, Instant};
#[cfg(unix)]
use std::time::{SystemTime, UNIX_EPOCH};

use crate::engine::client::ClientError;
#[cfg(unix)]
use crate::engine::discovery;
use crate::engine::program::{read_recording, Launch};
use crate::engine::session::Session;
#[cfg(unix)]
use crate::tui::pick::{Answer, Choice, Picker};
use crate::tui::{demo, keys, ui, view::App};
use crossterm::event::{self, Event, KeyEventKind};
use crossterm::terminal::{
    disable_raw_mode, enable_raw_mode, EnterAlternateScreen, LeaveAlternateScreen,
};
use crossterm::ExecutableCommand as _;
use ratatui::backend::CrosstermBackend;
use ratatui::Terminal;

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
    #[cfg(unix)]
    NoProfilerForPid(u32),
    #[cfg(unix)]
    MultipleProfilers(Vec<AmbiguousProfiler>),
    ClientInit(ClientError),
}

impl PartialEq for ConnectError {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            #[cfg(unix)]
            (Self::NoProfilerForPid(lhs), Self::NoProfilerForPid(rhs)) => lhs == rhs,
            #[cfg(unix)]
            (Self::MultipleProfilers(lhs), Self::MultipleProfilers(rhs)) => lhs == rhs,
            (Self::ClientInit(lhs), Self::ClientInit(rhs)) => lhs.to_string() == rhs.to_string(),
            #[cfg(unix)]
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
            #[cfg(unix)]
            Self::NoProfilerForPid(pid) => write!(
                f,
                "process {pid} has no profiler: start the program with HEW_PPROF=auto \
                 or `hew run --profile`, or see `hew observe --list`"
            ),
            #[cfg(unix)]
            Self::MultipleProfilers(profilers) => {
                write!(f, "several programs are running; choose one with --pid:")?;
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
                write!(f, "{error}")
            }
        }
    }
}

impl std::error::Error for ConnectError {}

/// What an observer without a program argument shows.
#[derive(Debug)]
enum Target {
    Session(Box<Session>),
    /// Any of these running programs, or the package.
    #[cfg(unix)]
    Choose(Vec<discovery::DiscoveredProfiler>),
    /// The package.
    Start,
}

impl From<Session> for Target {
    fn from(session: Session) -> Self {
        Self::Session(Box::new(session))
    }
}

/// How the observer ended.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Outcome {
    Closed,
    /// The person has nothing running, or chose the package: the caller builds
    /// and starts it.
    StartPackage,
}

/// Resolve which profiler(s) to connect to. `package` can be started here.
fn connect(cli: &Options, package: bool) -> Result<Target, ConnectError> {
    if cli.demo {
        return Ok(demo::session().into());
    }

    // Explicit --addr: TCP mode (backward compatible).
    if let Some(addr) = &cli.addr {
        let mut addrs = vec![addr.clone()];
        for n in &cli.node {
            if !addrs.contains(n) {
                addrs.push(n.clone());
            }
        }
        return Session::tcp(&addrs)
            .map(Target::from)
            .map_err(ConnectError::ClientInit);
    }

    // Unix socket discovery (--pid, auto-discover).
    #[cfg(unix)]
    {
        connect_with(
            cli,
            package,
            discovery::find_by_pid,
            discovery::scan_profilers,
        )
    }

    // Non-unix fallback: no discovery available, use TCP default.
    #[cfg(not(unix))]
    {
        let _ = &cli.pid; // suppress unused warning
        if package {
            return Ok(Target::Start);
        }
        eprintln!(
            "note: automatic discovery is not available on this platform — \
             use --addr host:port to specify the profiler address (falling back to localhost:6060)"
        );
        Session::tcp(&["localhost:6060".to_owned()])
            .map(Target::from)
            .map_err(ConnectError::ClientInit)
    }
}

#[cfg(unix)]
fn connect_with<FindByPid, ScanProfilers>(
    cli: &Options,
    package: bool,
    find_by_pid: FindByPid,
    scan_profilers: ScanProfilers,
) -> Result<Target, ConnectError>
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
            return Ok(Session::unix(&profiler.socket_path, &profiler.program).into());
        }
        let targets = profilers
            .into_iter()
            .map(|profiler| {
                let label = format!("{} (PID {})", profiler.program, profiler.pid);
                (profiler.socket_path, label)
            })
            .collect::<Vec<_>>();
        return Ok(Session::unix_multi(&targets).into());
    }

    let profilers = scan_profilers();
    Ok(match profilers.as_slice() {
        [] if package => Target::Start,
        // Wait: another scan picks a program up when it appears.
        [] => Session::waiting().into(),
        [only] if !package => Session::discovered(&only.socket_path, &only.program).into(),
        _ => Target::Choose(profilers),
    })
}

/// Let the person choose among `profilers` and `package`. `None` quits.
#[cfg(unix)]
fn choose(
    profilers: &[discovery::DiscoveredProfiler],
    package: Option<&str>,
) -> Result<Option<Target>, Box<dyn std::error::Error>> {
    let now = unix_now_secs();
    if !io::stdout().is_terminal() {
        let ambiguous = profilers.iter().map(|profiler| AmbiguousProfiler {
            pid: profiler.pid,
            program: profiler.program.clone(),
            uptime_secs: now.saturating_sub(profiler.started),
        });
        return Err(ConnectError::MultipleProfilers(ambiguous.collect()).into());
    }
    let mut choices: Vec<Choice> = profilers
        .iter()
        .map(|profiler| Choice {
            name: profiler.program.clone(),
            running: Some((profiler.pid, now.saturating_sub(profiler.started))),
        })
        .collect();
    choices.extend(package.map(|name| Choice {
        name: name.to_owned(),
        running: None,
    }));
    let mut picker = Picker::new(choices);
    let _screen = TerminalSession::enter()?;
    let mut terminal = Terminal::new(CrosstermBackend::new(io::stdout()))?;
    loop {
        terminal.draw(|frame| picker.draw(frame))?;
        match input_within(Duration::from_secs(1))? {
            Input::None => continue,
            Input::Closed => return Ok(None),
            Input::Ready => {}
        }
        let Event::Key(key) = event::read()? else {
            continue;
        };
        if key.kind == KeyEventKind::Release {
            continue;
        }
        match picker.handle(key) {
            Answer::Pending => {}
            Answer::Quit => return Ok(None),
            Answer::Chosen(at) => {
                return Ok(Some(profilers.get(at).map_or(Target::Start, |chosen| {
                    Session::unix(&chosen.socket_path, &chosen.program).into()
                })));
            }
        }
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
    #[cfg(unix)]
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
            #[cfg(unix)]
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

/// Show a running program, or list them without a terminal. `package` names
/// the program that the caller could start instead.
///
/// # Errors
/// Returns connection or terminal errors after restoring the terminal state.
pub fn run(cli: &Options, package: Option<&str>) -> Result<Outcome, Box<dyn std::error::Error>> {
    if cli.list {
        #[cfg(unix)]
        list_profilers();
        #[cfg(not(unix))]
        println!("Discovery is not available on this platform. Use --addr host:port.");
        return Ok(Outcome::Closed);
    }

    let target = match connect(cli, package.is_some())? {
        #[cfg(unix)]
        Target::Choose(profilers) => match choose(&profilers, package)? {
            Some(target) => target,
            None => return Ok(Outcome::Closed),
        },
        target => target,
    };
    let Target::Session(session) = target else {
        return Ok(Outcome::StartPackage);
    };
    require_terminal()?;
    show(cli, *session)?;
    Ok(Outcome::Closed)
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
    let _terminal = TerminalSession::enter()?;
    run_app(cli, session)
}

/// Restore the terminal on both successful exit and I/O failure.
struct TerminalSession;

impl TerminalSession {
    fn enter() -> io::Result<Self> {
        enable_raw_mode()?;
        let session = Self;
        io::stdout().execute(EnterAlternateScreen)?;
        Ok(session)
    }
}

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
        let error = connect_with(&cli(&[42]), true, |_| None, || panic!("unexpected scan"))
            .expect_err("invalid --pid should fail");

        assert_eq!(error, ConnectError::NoProfilerForPid(42));
        let msg = error.to_string();
        assert!(
            msg.contains("process 42 has no profiler") && msg.contains("HEW_PPROF=auto"),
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
            false,
            |pid| {
                looked_up.push(pid);
                Some(profiler(pid, "worker", 900))
            },
            || panic!("unexpected scan"),
        )
        .expect("multiple PIDs should connect");
        let session = session_of(session);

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
            false,
            |pid| (pid == 101).then(|| profiler(pid, "worker", 900)),
            || panic!("unexpected scan"),
        )
        .expect_err("a missing PID should fail the selection");

        assert_eq!(error, ConnectError::NoProfilerForPid(202));
    }

    fn session_of(target: Target) -> Session {
        let Target::Session(session) = target else {
            panic!("no session: {target:?}");
        };
        *session
    }

    #[cfg(unix)]
    #[test]
    fn several_programs_without_a_terminal_are_listed_with_their_pids() {
        let message = ConnectError::MultipleProfilers(vec![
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
        ])
        .to_string();
        for part in ["--pid 101  alpha  (up 100s)", "--pid 202  beta  (up 20s)"] {
            assert!(message.contains(part), "{part}: {message}");
        }
    }

    /// What `running` programs and a package to start lead to.
    #[cfg(unix)]
    fn target(running: &[&str], package: bool) -> Target {
        let programs = (101..).zip(running);
        let found = programs
            .map(|(pid, name)| profiler(pid, name, 900))
            .collect();
        connect_with(
            &cli(&[]),
            package,
            |_| panic!("unexpected pid lookup"),
            || found,
        )
        .expect("a target")
    }

    #[cfg(unix)]
    #[test]
    fn a_package_starts_unless_something_else_could_be_meant() {
        assert!(matches!(target(&[], true), Target::Start));
        assert!(matches!(target(&["web"], true), Target::Choose(found) if found.len() == 1));
        assert!(matches!(target(&["web", "db"], false), Target::Choose(found) if found.len() == 2));
    }

    #[cfg(unix)]
    #[test]
    fn outside_a_package_the_only_program_is_attached_or_waited_for() {
        assert!(session_of(target(&[], false)).is_waiting());
        let session = session_of(target(&["web"], false));
        assert!(!session.is_waiting() && session.is_attached());
        assert_eq!(session.active_node(), "web");
    }

    #[test]
    fn explicit_addr_deduplicates_multi_node_targets() {
        let options = Options {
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
        };
        let session = session_of(connect(&options, true).expect("explicit --addr should connect"));

        assert!(session.is_multi_node());
        assert_eq!(session.configured_nodes(), 3);
        assert_eq!(session.active_node(), "alpha:6060");
    }
}
