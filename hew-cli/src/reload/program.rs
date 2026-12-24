//! The running program, the compiler feeding it, and the loop between them.

use std::collections::BTreeSet;
use std::io::{BufRead, BufReader, Write};
use std::os::unix::net::{UnixListener, UnixStream};
use std::path::{Path, PathBuf};
use std::sync::mpsc;
use std::time::{Duration, Instant};

use hew_cabi::reload::RELOAD_CONTROL_ENV;
use hew_codegen_rs::physical::{reload_slots, ExecutableOptions, ReloadPlan};
use notify::{RecursiveMode, Watcher};

use super::change::{Change, History, Replacement, Version};
use super::outline::Outline;
use super::LiveArgs;
use crate::failure::{self, Failure, Kind};
use crate::process::{LiveChild, ProgramEnd};
use crate::{compile, link, target, DiagChannel};

/// How long a burst of file events, such as an editor's save, takes to end.
const SETTLE: Duration = Duration::from_millis(50);

/// How long the program has to start or to load a patch.
const REPLY_LIMIT: Duration = Duration::from_secs(10);

pub(crate) fn run(args: &LiveArgs) {
    let selection = crate::members::MemberArgs {
        package: args.package.iter().cloned().collect(),
        workspace: false,
    };
    let resolved = selection
        .select(args.input.as_deref())
        .and_then(|member| {
            let member = member.and_then(|members| members.into_iter().next());
            crate::package::resolve(
                member.as_deref().or(args.input.as_deref()),
                args.common.dependency_policy(),
            )
        })
        .unwrap_or_else(|failure| failure::exit_with(&failure));
    let end = match Session::new(args, resolved.source()).and_then(|mut session| session.run()) {
        Ok(end) => end,
        Err(failure) => failure::exit_with(&failure),
    };
    crate::process::exit_as_program(end);
}

fn say(message: &str) {
    eprintln!("hew live: {message}");
}

fn command_failure(message: impl std::fmt::Display) -> Failure {
    Failure::new(Kind::Command, message)
}

/// The sources to watch and how to compile them.
struct Compiler {
    input: PathBuf,
    target: target::TargetSpec,
    options: compile::CompileOptions,
    opt_level: hew_codegen_rs::OptLevel,
    /// Directories holding a source of the last version that compiled.
    directories: BTreeSet<PathBuf>,
}

/// A program version lowered for this machine, before its objects exist.
struct Lowered {
    physical: hew_mir::VerifiedPhysicalModule,
    inputs: crate::native_link::ProgramInputs,
    version: Version,
}

impl Compiler {
    fn lower(&mut self, history: Option<&History>) -> Result<Lowered, DiagChannel> {
        self.options.handler_order = history.map(History::handler_order).unwrap_or_default();
        let mut outline = Outline::default();
        let (physical, inputs, _) = crate::lower_program_to_physical(
            &self.input,
            &self.target,
            &self.options,
            &mut |program| outline = Outline::of(program),
        )?;
        let slots = reload_slots(&physical)
            .map_err(|error| failure::report_channel(&command_failure(error)))?;
        self.directories = inputs
            .sources
            .iter()
            .filter_map(|source| source.parent())
            .map(|parent| {
                if parent.as_os_str().is_empty() {
                    PathBuf::from(".")
                } else {
                    parent.to_path_buf()
                }
            })
            .collect();
        Ok(Lowered {
            physical,
            inputs,
            version: Version { outline, slots },
        })
    }

    fn emit(
        &self,
        lowered: &Lowered,
        output: &Path,
        plan: &ReloadPlan,
    ) -> Result<PathBuf, DiagChannel> {
        let name = output
            .file_name()
            .and_then(|name| name.to_str())
            .unwrap_or("program");
        let artefacts = crate::emit_module_for_target(
            &lowered.physical,
            name,
            output.parent().unwrap_or_else(|| Path::new(".")),
            &self.target,
            false,
            false,
            self.opt_level,
            false,
            Some(&self.input),
            None,
            ExecutableOptions {
                link_units: false,
                node_support: self.options.node_support.mask(),
                reload: Some(plan),
            },
        )?;
        artefacts.native_obj_path.ok_or_else(|| {
            failure::report_channel(&command_failure("the compiler produced no object"))
        })
    }

    /// Link the program. Returns whether it holds code from native packages.
    fn program(&self, lowered: &Lowered, output: &Path) -> Result<bool, DiagChannel> {
        let object = self.emit(lowered, output, &ReloadPlan::default())?;
        let native =
            crate::link_program_native(&lowered.inputs, &self.target, false, self.opt_level)?;
        let mut libraries = native.libraries(&[]);
        let has_native_code = !libraries.is_empty();
        if has_native_code {
            libraries.push(link::export_program_symbols(&self.target).to_owned());
        }
        let output = output.to_str().ok_or_else(|| {
            failure::report_channel(&Failure::new(Kind::File, "output path is not valid UTF-8"))
        })?;
        link::link_executable_with_hew_lib(
            &[object],
            output,
            &self.target,
            &libraries,
            false,
            None,
            &self.options.link,
        )
        .map_err(|error| failure::report_channel(&error))?;
        Ok(has_native_code)
    }

    fn patch(
        &self,
        lowered: &Lowered,
        output: &Path,
        plan: &ReloadPlan,
        has_native_code: bool,
    ) -> Result<(), DiagChannel> {
        let object = self.emit(lowered, output, plan)?;
        link::link_reload_patch(&object, output, &self.target, has_native_code)
            .map_err(|error| failure::report_channel(&error))
    }
}

/// The child process and the versions loaded into it.
struct Running {
    child: LiveChild,
    control: Option<BufReader<UnixStream>>,
    history: History,
    has_native_code: bool,
}

impl Running {
    /// Load the patch at `path`. Returns how many live actors it reached.
    fn load(&mut self, path: &Path) -> Result<usize, String> {
        let control = self
            .control
            .as_mut()
            .ok_or("the program did not start listening for changes")?;
        writeln!(control.get_mut(), "{}", path.display()).map_err(|error| error.to_string())?;
        let mut reply = String::new();
        control
            .read_line(&mut reply)
            .map_err(|error| error.to_string())?;
        match reply.trim_end().split_once(' ') {
            Some(("ok", actors)) => actors.parse().map_err(|_| reply.clone()),
            Some((_, reason)) => Err(reason.to_owned()),
            None => Err("the program ended".to_owned()),
        }
    }
}

struct Session<'a> {
    args: &'a LiveArgs,
    compiler: Compiler,
    directory: crate::run_temp::RunTempDir,
    listener: UnixListener,
    /// Programs and patches built so far, which names their directories. A
    /// loaded file is never written again.
    builds: u32,
    running: Option<Running>,
    /// Whether the sources on disk are ahead of the program.
    behind: bool,
    events: mpsc::Receiver<notify::Event>,
    watcher: notify::RecommendedWatcher,
    watched: BTreeSet<PathBuf>,
    keys: mpsc::Receiver<String>,
    _signals: crate::signal::RunSignals,
}

impl<'a> Session<'a> {
    fn new(args: &'a LiveArgs, input: PathBuf) -> Result<Self, Failure> {
        let target = target::TargetSpec::from_requested(None)
            .map_err(|error| Failure::new(Kind::Usage, error))?;
        let options = compile::CompileOptions {
            link: link::LinkOptions {
                runtime: link::RuntimeLink::Dynamic,
                ..link::LinkOptions::default()
            },
            ..args.common.base_compile_options()
        };
        link::validate_link_options(&target, &options.link)
            .map_err(|error| Failure::new(Kind::Usage, error))?;
        let signals = crate::signal::RunSignals::install().map_err(command_failure)?;
        let directory = crate::run_temp::create("live").map_err(|error| {
            Failure::new(Kind::File, format!("cannot create temp dir: {error}"))
        })?;
        let listener = UnixListener::bind(directory.path().join("control")).map_err(|error| {
            Failure::new(
                Kind::File,
                format!("cannot listen for the program: {error}"),
            )
        })?;
        listener.set_nonblocking(true).map_err(command_failure)?;
        let (sender, events) = mpsc::channel();
        let watcher = notify::recommended_watcher(move |event: notify::Result<notify::Event>| {
            if let Ok(event) = event {
                let _ = sender.send(event);
            }
        })
        .map_err(|error| Failure::new(Kind::File, format!("cannot watch files: {error}")))?;
        let (typed, keys) = mpsc::channel();
        std::thread::spawn(move || {
            for line in std::io::stdin().lines() {
                let Ok(line) = line else { return };
                if typed.send(line).is_err() {
                    return;
                }
            }
        });
        let source_directory = input
            .parent()
            .filter(|parent| !parent.as_os_str().is_empty())
            .map_or_else(|| PathBuf::from("."), Path::to_path_buf);
        Ok(Self {
            args,
            compiler: Compiler {
                input,
                target,
                options,
                opt_level: hew_codegen_rs::OptLevel::from_cli_str(&args.opt_level)
                    .unwrap_or(hew_codegen_rs::OptLevel::O2),
                directories: BTreeSet::from([source_directory]),
            },
            directory,
            listener,
            builds: 0,
            running: None,
            behind: false,
            events,
            watcher,
            watched: BTreeSet::new(),
            keys,
            _signals: signals,
        })
    }

    fn run(&mut self) -> Result<ProgramEnd, Failure> {
        self.watch()?;
        self.start()?;
        let mut changed: Option<Instant> = None;
        loop {
            if let Some(end) = crate::process::take_pending_interrupt() {
                return Ok(self.stop(end));
            }
            if let Some(running) = &mut self.running {
                if let Some(status) = running.child.try_wait().map_err(command_failure)? {
                    self.running = None;
                    say(&format!(
                        "the program ended ({status}). Save a change to run it again; Ctrl-C quits."
                    ));
                }
            }
            if let Ok(line) = self.keys.try_recv() {
                if matches!(line.trim(), "r" | "restart") {
                    self.restart()?;
                    changed = None;
                }
            }
            match self.events.recv_timeout(SETTLE) {
                Ok(event) if crate::watch::relevant_change(&event, false).is_some() => {
                    changed = Some(Instant::now());
                }
                Ok(_) | Err(mpsc::RecvTimeoutError::Timeout) => {}
                Err(mpsc::RecvTimeoutError::Disconnected) => {
                    return Err(Failure::new(Kind::File, "the file watcher stopped"));
                }
            }
            // Other files in the directory may change without a pause.
            if changed.is_some_and(|last| last.elapsed() >= SETTLE) {
                changed = None;
                if self.running.is_some() {
                    self.update()?;
                } else {
                    self.start()?;
                }
            }
        }
    }

    /// Watch every directory the program's sources are in.
    fn watch(&mut self) -> Result<(), Failure> {
        for directory in &self.compiler.directories {
            if self.watched.contains(directory) {
                continue;
            }
            self.watcher
                .watch(directory, RecursiveMode::NonRecursive)
                .map_err(|error| {
                    Failure::new(
                        Kind::File,
                        format!("cannot watch {}: {error}", directory.display()),
                    )
                })?;
            self.watched.insert(directory.clone());
        }
        Ok(())
    }

    /// Compile the program and start it from `main`.
    fn start(&mut self) -> Result<(), Failure> {
        let started = Instant::now();
        let Ok(lowered) = self.compiler.lower(None) else {
            say("waiting for a change that compiles.");
            return Ok(());
        };
        self.watch()?;
        let executable = self
            .build_directory()?
            .join(crate::run_temp::program_stem(&self.compiler.input));
        let Ok(has_native_code) = self.compiler.program(&lowered, &executable) else {
            say("waiting for a change that builds.");
            return Ok(());
        };
        let mut command = std::process::Command::new(&executable);
        command
            .args(&self.args.program_args)
            .env(RELOAD_CONTROL_ENV, self.directory.path().join("control"));
        if self.args.profile && std::env::var_os("HEW_PPROF").is_none() {
            command.env("HEW_PPROF", crate::default_profile_endpoint());
        }
        say(&format!(
            "running {} (built in {}). Save a change to replace its code; Ctrl-C quits.",
            crate::display_relative_to_cwd(&self.compiler.input).display(),
            seconds(started)
        ));
        let mut child = LiveChild::spawn(&mut command).map_err(command_failure)?;
        let control = self.accept(&mut child)?;
        self.behind = false;
        self.running = Some(Running {
            child,
            control,
            history: History::started(lowered.version),
            has_native_code,
        });
        Ok(())
    }

    fn build_directory(&mut self) -> Result<PathBuf, Failure> {
        self.builds += 1;
        let directory = self.directory.path().join(self.builds.to_string());
        std::fs::create_dir(&directory).map_err(|error| Failure::new(Kind::File, error))?;
        Ok(directory)
    }

    /// The program's connection, or none if it ended before making one.
    fn accept(&self, child: &mut LiveChild) -> Result<Option<BufReader<UnixStream>>, Failure> {
        let limit = Instant::now() + REPLY_LIMIT;
        while Instant::now() < limit {
            match self.listener.accept() {
                Ok((control, _)) => {
                    control
                        .set_nonblocking(false)
                        .and_then(|()| control.set_read_timeout(Some(REPLY_LIMIT)))
                        .map_err(command_failure)?;
                    return Ok(Some(BufReader::new(control)));
                }
                Err(error) if error.kind() == std::io::ErrorKind::WouldBlock => {
                    if child.try_wait().map_err(command_failure)?.is_some() {
                        return Ok(None);
                    }
                    std::thread::sleep(Duration::from_millis(1));
                }
                Err(error) => return Err(command_failure(error)),
            }
        }
        Ok(None)
    }

    fn restart(&mut self) -> Result<(), Failure> {
        self.running = None;
        self.start()
    }

    /// Bring the running program up to the sources on disk.
    fn update(&mut self) -> Result<(), Failure> {
        let started = Instant::now();
        let directory = self.build_directory()?;
        let Some(running) = &mut self.running else {
            return Ok(());
        };
        let Ok(lowered) = self.compiler.lower(Some(&running.history)) else {
            self.behind = true;
            say("not applied. The program keeps running its last version.");
            return Ok(());
        };
        match running.history.compare(&lowered.version) {
            Change::Nothing => {
                if std::mem::take(&mut self.behind) {
                    say("the source matches the running program again.");
                }
            }
            Change::Restart(reasons) => {
                self.behind = true;
                let reasons = join(&reasons);
                if self.args.restart {
                    say(&format!("restarting, because {reasons}."));
                    return self.restart();
                }
                say(&format!(
                    "not applied, because {reasons}. The program keeps running its last version. \
                     Type r and Enter to restart it with fresh state."
                ));
            }
            Change::Replace(replacement) => {
                let generation = running.history.generation();
                let plan = ReloadPlan {
                    generation,
                    redirects: replacement.redirects.clone(),
                };
                let path = directory.join("change");
                let native = running.has_native_code;
                let loaded = match self.compiler.patch(&lowered, &path, &plan, native) {
                    Ok(()) => running.load(&path),
                    Err(_) => Err("the change could not be built".to_owned()),
                };
                match loaded {
                    Ok(actors) => {
                        running.history.push(lowered.version);
                        self.behind = false;
                        say(&report(&replacement, actors, started));
                    }
                    Err(error) => {
                        self.behind = true;
                        say(&format!(
                            "not applied: {error}. The program keeps running its last version. \
                             Type r and Enter to restart it with fresh state."
                        ));
                    }
                }
            }
        }
        self.watch()
    }

    /// Let the program shut down its own way, however long that takes, and end
    /// as it does. A second request kills it, as the program itself announces.
    fn stop(&mut self, end: ProgramEnd) -> ProgramEnd {
        let Some(mut running) = self.running.take() else {
            return end;
        };
        if let ProgramEnd::Signalled(signal) = end {
            running.child.signal(signal);
        }
        while crate::process::take_pending_interrupt().is_none() {
            if let Ok(Some(status)) = running.child.try_wait() {
                return ProgramEnd::of(status);
            }
            std::thread::sleep(Duration::from_millis(10));
        }
        end
    }
}

fn seconds(started: Instant) -> String {
    format!("{:.2} s", started.elapsed().as_secs_f64())
}

fn join(items: &[String]) -> String {
    match items {
        [] => String::new(),
        [only] => only.clone(),
        [first, second] => format!("{first} and {second}"),
        [rest @ .., last] => format!("{}, and {last}", rest.join(", ")),
    }
}

fn report(replacement: &Replacement, actors: usize, started: Instant) -> String {
    let kept = match actors {
        0 => String::new(),
        1 => "; 1 running actor kept its state".to_owned(),
        count => format!("; {count} running actors kept their state"),
    };
    let waiting = if replacement.waiting.is_empty() {
        String::new()
    } else {
        format!(
            " A restart is needed to pick up {}: type r and Enter.",
            join(&replacement.waiting)
        )
    };
    format!(
        "applied {} in {}{kept}.{waiting}",
        join(&replacement.changed),
        seconds(started)
    )
}
