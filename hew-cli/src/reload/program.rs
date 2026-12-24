//! The running program, the compiler feeding it, and the loop between them.

use std::collections::{BTreeMap, BTreeSet};
use std::io::{BufRead, BufReader, ErrorKind, Write};
use std::os::unix::net::{UnixListener, UnixStream};
use std::path::{Path, PathBuf};
use std::sync::mpsc;
use std::time::{Duration, Instant};

use hew_cabi::reload::RELOAD_CONTROL_ENV;
use hew_codegen_rs::physical::{metadata_schemas, reload_slots, ExecutableOptions, ReloadPlan};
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

/// After how many changes without effect a file no longer causes a compile.
const IDLE_CHANGES: u32 = 3;

pub(crate) fn run(args: &LiveArgs) {
    let selection = crate::members::MemberArgs {
        package: args.package.iter().cloned().collect(),
        workspace: false,
    };
    let resolved = selection
        .select_in(args.input.as_deref(), crate::members::Scope::Program)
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
    /// The package the program is in, whose generators run before a compile.
    package: Option<PathBuf>,
    /// This package and those beside it that generate sources.
    generators: BTreeSet<PathBuf>,
    /// Files a generator may read without its manifest saying so.
    undeclared: BTreeSet<PathBuf>,
    /// Every file the last compile read or looked for, and what the native
    /// code of the program was built from.
    files: BTreeSet<PathBuf>,
    /// When the last compile began to read them.
    read_at: std::time::SystemTime,
}

/// The native code linked into the program, which a patch cannot replace.
#[derive(Debug, Default, PartialEq, Eq)]
struct Native {
    /// The packages it is from, each with its `[native]` section.
    packages: Vec<(PathBuf, String)>,
    /// Digests of the files it was built from.
    files: BTreeMap<PathBuf, Option<u64>>,
}

impl Native {
    fn packages(inputs: &crate::native_link::ProgramInputs) -> Vec<(PathBuf, String)> {
        inputs
            .native_packages()
            .map(|(root, manifest)| (root.to_path_buf(), format!("{:?}", manifest.native)))
            .collect()
    }

    /// The files that may be at fault when the native code of `inputs` does
    /// not build.
    fn sources(inputs: &crate::native_link::ProgramInputs) -> BTreeSet<PathBuf> {
        const EXTENSIONS: [&str; 16] = [
            "c", "cc", "cpp", "cxx", "h", "hh", "hpp", "hxx", "inc", "m", "mm", "s", "S", "asm",
            "rs", "toml",
        ];
        let mut sources = BTreeSet::new();
        for (root, manifest) in inputs.native_packages() {
            let declared = manifest.native.iter().flat_map(|native| &native.sources);
            sources.extend(declared.map(|source| watched_path(&root.join(source))));
            let files = hew_pkg::generate::package_files(root, &[]).unwrap_or_default();
            sources.extend(files.into_iter().filter(|file| {
                file.extension()
                    .and_then(|extension| extension.to_str())
                    .is_some_and(|extension| EXTENSIONS.contains(&extension))
            }));
        }
        sources
    }

    fn changed(&self, inputs: &crate::native_link::ProgramInputs) -> bool {
        self.packages != Self::packages(inputs)
            || self
                .files
                .iter()
                .any(|(path, before)| digest(path) != *before)
    }
}

fn digest(path: &Path) -> Option<u64> {
    use std::hash::{DefaultHasher, Hash, Hasher};
    let content = std::fs::read(path).ok()?;
    let mut hasher = DefaultHasher::new();
    content.hash(&mut hasher);
    Some(hasher.finish())
}

/// `path` as file events name it, also when the file itself is missing.
fn watched_path(path: &Path) -> PathBuf {
    let directory = path
        .parent()
        .filter(|parent| !parent.as_os_str().is_empty())
        .unwrap_or(Path::new("."));
    match (directory.canonicalize(), path.file_name()) {
        (Ok(directory), Some(name)) => directory.join(name),
        _ => path.to_path_buf(),
    }
}

/// A program version lowered for this machine, before its objects exist.
struct Lowered {
    physical: hew_mir::VerifiedPhysicalModule,
    inputs: crate::native_link::ProgramInputs,
    version: Version,
}

impl Compiler {
    fn lower(
        &mut self,
        common: &crate::args::CommonBuildArgs,
        history: Option<&History>,
    ) -> Result<Lowered, DiagChannel> {
        let before = std::mem::take(&mut self.files);
        self.read_at = std::time::SystemTime::now();
        if let Some(package) = &self.package {
            let (prepared, generators) = crate::generate::refresh(package);
            self.generators = generators;
            let inputs = crate::generate::inputs(&self.generators);
            self.files.extend(inputs.declared);
            self.undeclared = inputs.undeclared;
            if let Err(error) = prepared {
                self.files.extend(before);
                return Err(failure::report_channel(&command_failure(error)));
            }
        }
        let overlays = common.source_overlay.iter();
        self.files
            .extend(overlays.map(|overlay| watched_path(&overlay.input)));
        match common.overlaid_documents() {
            Ok(documents) => self.options.documents = documents,
            Err(error) => {
                self.files.extend(before);
                return Err(failure::report_channel(&Failure::new(Kind::File, error)));
            }
        }
        self.options.handler_order = history.map(History::handler_order).unwrap_or_default();
        let library: Vec<_> = compile::frontend_options(&self.target, &self.options)
            .std_roots()
            .iter()
            .filter_map(|root| root.join("std").canonicalize().ok())
            .collect();
        let mut outline = Outline::default();
        let mut read = BTreeMap::new();
        let lowered = crate::lower_program_to_physical(
            &self.input,
            &self.target,
            &self.options,
            &mut |program, inputs| {
                if let Some(program) = program {
                    outline = Outline::of(program);
                }
                read = inputs
                    .into_iter()
                    .map(|input| (watched_path(&input.path), input.sha256))
                    .filter(|(path, _)| !library.iter().any(|root| path.starts_with(root)))
                    .collect();
            },
        );
        self.files.extend(read.keys().cloned());
        if lowered.is_err() {
            // The compile may have stopped before it came to a file that is
            // needed again once the error is fixed.
            self.files.extend(before);
        }
        let (physical, inputs, _) = lowered?;
        // The outline holds what Hew sources say, and `Native` what manifests
        // do.
        read.retain(|path, _| {
            path.extension()
                .is_none_or(|extension| extension != "hew" && extension != "toml")
        });
        outline.files = read;
        let slots = reload_slots(&physical)
            .map_err(|error| failure::report_channel(&command_failure(error)))?;
        let metadata = metadata_schemas(&physical);
        Ok(Lowered {
            physical,
            inputs,
            version: Version {
                outline,
                slots,
                metadata,
            },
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

    fn program(&self, lowered: &Lowered, output: &Path) -> Result<Native, DiagChannel> {
        let object = self.emit(lowered, output, &ReloadPlan::default())?;
        let native =
            crate::link_program_native(&lowered.inputs, &self.target, false, self.opt_level)?;
        let mut libraries = native.libraries(&[]);
        let packages = Native::packages(&lowered.inputs);
        if !packages.is_empty() {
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
        let files = native
            .dependencies
            .iter()
            .filter(|path| {
                path.file_name()
                    .is_none_or(|name| name != hew_pkg::project::MANIFEST_FILE)
            })
            .map(|path| (watched_path(path), digest(path)))
            .collect();
        Ok(Native { packages, files })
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

/// What a loaded change found in the program.
struct Reached {
    /// How many live actors run new code.
    actors: usize,
    /// Actor types that a crash left without an actor.
    crashed: Vec<String>,
}

/// The child process and the versions loaded into it.
struct Running {
    child: LiveChild,
    control: Option<BufReader<UnixStream>>,
    history: History,
    native: Native,
}

impl Running {
    /// Load the patch at `path`.
    fn load(&mut self, path: &Path) -> Result<Reached, String> {
        let mut control = self
            .control
            .take()
            .ok_or("the program no longer listens for changes")?;
        let mut reply = String::new();
        let answered = writeln!(control.get_mut(), "{}", path.display())
            .and_then(|()| control.read_line(&mut reply));
        if let Err(error) = answered {
            // A late answer would be taken for the next one, so the connection
            // ends here.
            return Err(match error.kind() {
                ErrorKind::WouldBlock | ErrorKind::TimedOut => format!(
                    "the program did not answer within {} s. It may still load this change, \
                     and takes no more of them",
                    REPLY_LIMIT.as_secs()
                ),
                _ => "the program stopped listening for changes".to_owned(),
            });
        }
        match reply.trim_end().split_once(' ') {
            Some(("ok", reached)) => {
                self.control = Some(control);
                let (actors, crashed) = reached.split_once(' ').unwrap_or((reached, ""));
                Ok(Reached {
                    actors: actors.parse().map_err(|_| reply.clone())?,
                    crashed: crashed
                        .split('\t')
                        .filter(|name| !name.is_empty())
                        .map(str::to_owned)
                        .collect(),
                })
            }
            Some((_, reason)) => {
                self.control = Some(control);
                Err(reason.to_owned())
            }
            None => Err("the program stopped listening for changes".to_owned()),
        }
    }

    /// Whether the program is ending, once it no longer listens.
    fn ended(&mut self) -> Result<Option<std::process::ExitStatus>, Failure> {
        let limit = Instant::now() + Duration::from_secs(1);
        while self.control.is_none() && Instant::now() < limit {
            if let Some(status) = self.child.try_wait().map_err(command_failure)? {
                return Ok(Some(status));
            }
            std::thread::sleep(Duration::from_millis(10));
        }
        Ok(None)
    }
}

struct Session<'a> {
    args: &'a LiveArgs,
    compiler: Compiler,
    directory: crate::run_temp::RunTempDir,
    /// Where the programs' sockets are, when the names in `directory` are too
    /// long for one.
    sockets: Option<crate::run_temp::RunTempDir>,
    /// Programs and patches built so far, which names their directories. A
    /// loaded file is never written again.
    builds: u32,
    running: Option<Running>,
    /// Whether the sources on disk are ahead of the program.
    behind: bool,
    events: mpsc::Receiver<notify::Event>,
    watcher: notify::RecommendedWatcher,
    watched: BTreeSet<PathBuf>,
    /// The package directory, when everything below it is watched.
    watched_tree: Option<PathBuf>,
    /// Whether a file changed after a compile read it and before its directory
    /// was watched.
    missed: bool,
    /// The undeclared generator files that changed since the last compile.
    suspects: BTreeSet<PathBuf>,
    /// How many of their latest changes in a row made no difference. The
    /// program itself may keep writing to such a file.
    idle: BTreeMap<PathBuf, u32>,
    keys: mpsc::Receiver<String>,
    signals: crate::signal::RunSignals,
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
            ..args.common.options_before_overlays()
        };
        link::validate_link_options(&target, &options.link)
            .map_err(|error| Failure::new(Kind::Usage, error))?;
        let signals = crate::signal::RunSignals::install().map_err(command_failure)?;
        let directory = crate::run_temp::create("live").map_err(|error| {
            Failure::new(Kind::File, format!("cannot create temp dir: {error}"))
        })?;
        // The address of a socket holds about 100 bytes of path.
        let sockets = if directory.path().as_os_str().len() > 80 {
            let short = crate::run_temp::create_in(Path::new("/tmp"), "live");
            Some(short.map_err(|error| {
                Failure::new(Kind::File, format!("cannot create temp dir: {error}"))
            })?)
        } else {
            None
        };
        let (sender, events) = mpsc::channel();
        let watcher = notify::recommended_watcher(move |event: notify::Result<notify::Event>| {
            if let Ok(event) = event {
                let _ = sender.send(event);
            }
        })
        .map_err(|error| Failure::new(Kind::File, format!("cannot watch files: {error}")))?;
        let (typed, keys) = mpsc::channel();
        std::thread::spawn(move || read_keys(&typed));
        let package = crate::generate::package_root(Some(&input))
            .map_err(|error| Failure::new(Kind::File, error))?;
        let files = BTreeSet::from([watched_path(&input)]);
        Ok(Self {
            args,
            compiler: Compiler {
                input,
                target,
                options,
                opt_level: hew_codegen_rs::OptLevel::from_cli_str(&args.opt_level)
                    .unwrap_or(hew_codegen_rs::OptLevel::O2),
                package,
                generators: BTreeSet::new(),
                undeclared: BTreeSet::new(),
                files,
                read_at: std::time::SystemTime::now(),
            },
            directory,
            sockets,
            builds: 0,
            running: None,
            behind: false,
            events,
            watcher,
            watched: BTreeSet::new(),
            watched_tree: None,
            missed: false,
            suspects: BTreeSet::new(),
            idle: BTreeMap::new(),
            keys,
            signals,
        })
    }

    fn run(&mut self) -> Result<ProgramEnd, Failure> {
        self.watch();
        self.start()?;
        let mut changed: Option<Instant> = None;
        loop {
            let requests = self.signals.take();
            if requests.termination().is_some() {
                return Ok(self.stop(requests));
            }
            if requests.quits > 0 {
                self.ask_for_report();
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
                    self.start()?;
                    changed = None;
                }
            }
            match self.events.recv_timeout(SETTLE) {
                Ok(event) if self.is_change(&event) => {
                    changed = Some(Instant::now());
                }
                Ok(_) | Err(mpsc::RecvTimeoutError::Timeout) => {}
                Err(mpsc::RecvTimeoutError::Disconnected) => {
                    return Err(Failure::new(Kind::File, "the file watcher stopped"));
                }
            }
            if std::mem::take(&mut self.missed) {
                changed = Some(Instant::now());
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

    /// Whether `event` is about something the program is built from.
    fn is_change(&mut self, event: &notify::Event) -> bool {
        use notify::EventKind::{Create, Modify, Remove};
        if !matches!(event.kind, Create(_) | Modify(_) | Remove(_)) {
            return false;
        }
        // A directory that is gone takes its watch with it.
        self.watched
            .retain(|directory| directory.is_dir() && !event.paths.contains(directory));
        let undeclared: Vec<_> = event
            .paths
            .iter()
            .filter(|path| self.is_suspect(path))
            .cloned()
            .collect();
        self.suspects.extend(undeclared.iter().cloned());
        let roots: Vec<_> = self.watched_tree.iter().cloned().collect();
        crate::watch::relevant_change(event, &roots, false).is_some()
            || !undeclared.is_empty()
            || event.paths.iter().any(|path| {
                self.compiler
                    .files
                    .iter()
                    .any(|file| file == path || (path.is_dir() && file.starts_with(path)))
            })
            || (!self.compiler.generators.is_empty()
                && matches!(
                    event.kind,
                    Create(_) | Modify(notify::event::ModifyKind::Name(_))
                )
                && {
                    let inputs = crate::generate::inputs(&self.compiler.generators);
                    event.paths.iter().any(|path| {
                        inputs.declared.contains(path)
                            || (inputs.undeclared.contains(path)
                                && !self.compiler.undeclared.contains(path))
                    })
                })
    }

    /// Whether a change to `path`, which a generator may read without its
    /// manifest saying so, is worth a compile.
    fn is_suspect(&self, path: &Path) -> bool {
        self.compiler.undeclared.contains(path)
            && self.idle.get(path).is_none_or(|idle| *idle < IDLE_CHANGES)
    }

    /// Watch the package, where a missing module may appear, and the directory
    /// of every file outside it that the program is built from.
    fn watch(&mut self) {
        if let (Some(package), None) = (&self.compiler.package, &self.watched_tree) {
            // A tree too large to watch leaves the directories below.
            if self
                .watcher
                .watch(package, RecursiveMode::Recursive)
                .is_ok()
            {
                self.watched_tree = Some(package.clone());
            }
        }
        let native = self
            .running
            .iter()
            .flat_map(|running| &running.native.files);
        let files: Vec<_> = native.map(|(path, _)| path.clone()).collect();
        self.compiler.files.extend(files);
        // A directory that does not exist yet appears in one that does.
        let directories: BTreeSet<_> = self
            .compiler
            .files
            .iter()
            .chain(&self.compiler.undeclared)
            .filter_map(|file| file.ancestors().skip(1).find(|path| path.is_dir()))
            .collect();
        for directory in directories {
            if self.watched.contains(directory)
                || self
                    .watched_tree
                    .as_ref()
                    .is_some_and(|tree| directory.starts_with(tree))
            {
                continue;
            }
            if let Err(error) = self.watcher.watch(directory, RecursiveMode::NonRecursive) {
                say(&format!(
                    "cannot watch {}: {error}. Save a file elsewhere to apply an edit there.",
                    directory.display()
                ));
            }
            self.watched.insert(directory.to_path_buf());
            self.missed |= self.compiler.files.iter().any(|file| {
                file.starts_with(directory)
                    && file
                        .metadata()
                        .and_then(|file| file.modified())
                        .is_ok_and(|modified| modified >= self.compiler.read_at)
            });
        }
    }

    /// Compile the program and run it from `main`, in place of the one running
    /// now. A program that does not build replaces nothing.
    fn start(&mut self) -> Result<(), Failure> {
        let started = Instant::now();
        self.suspects.clear();
        let building = self.building();
        let lowered = self.compiler.lower(&self.args.common, None);
        self.watch();
        let directory = self.build_directory()?;
        let executable = directory.join(crate::run_temp::program_stem(&self.compiler.input));
        let built =
            lowered.and_then(
                |lowered| match self.compiler.program(&lowered, &executable) {
                    Ok(native) => Ok((lowered.version, native)),
                    Err(error) => {
                        self.compiler.files.extend(Native::sources(&lowered.inputs));
                        Err(error)
                    }
                },
            );
        drop(building);
        if crate::signal::pending_terminations().is_some() {
            return Ok(());
        }
        let Ok((version, native)) = built else {
            if self.running.is_some() {
                self.behind = true;
                say("not restarted. The program keeps running its last version.");
            } else {
                say("waiting for a change that compiles.");
            }
            self.watch();
            return Ok(());
        };
        self.running = None;
        // Each program has its own socket, which goes away once it is used.
        // Copies the program starts of itself inherit the name.
        let sockets = self.sockets.as_ref().unwrap_or(&self.directory);
        let socket = sockets.path().join(format!("c{}", self.builds));
        let listener = UnixListener::bind(&socket)
            .and_then(|listener| listener.set_nonblocking(true).map(|()| listener))
            .map_err(|error| {
                Failure::new(
                    Kind::File,
                    format!("cannot listen for the program: {error}"),
                )
            })?;
        let mut command = std::process::Command::new(&executable);
        command
            .args(&self.args.program_args)
            .env(RELOAD_CONTROL_ENV, &socket);
        if self.args.profile && std::env::var_os("HEW_PPROF").is_none() {
            command.env("HEW_PPROF", crate::default_profile_endpoint());
        }
        say(&format!(
            "running {} (built in {}). Save a change to replace its code; Ctrl-C quits.",
            crate::display_relative_to_cwd(&self.compiler.input).display(),
            seconds(started)
        ));
        let mut child = LiveChild::spawn(&mut command).map_err(command_failure)?;
        let control = accept(&listener, &mut child)?;
        let _ = std::fs::remove_file(&socket);
        self.behind = false;
        self.running = Some(Running {
            child,
            control,
            history: History::started(version),
            native,
        });
        self.watch();
        Ok(())
    }

    /// Act on Ctrl-C while the caller compiles, until the result is dropped.
    fn building(&self) -> Building {
        let program = self.running.as_ref().map(|running| running.child.id());
        Building::start(self.directories(), program)
    }

    fn directories(&self) -> Vec<PathBuf> {
        [Some(&self.directory), self.sockets.as_ref()]
            .into_iter()
            .flatten()
            .map(|directory| directory.path().to_path_buf())
            .collect()
    }

    fn build_directory(&mut self) -> Result<PathBuf, Failure> {
        self.builds += 1;
        let directory = self.directory.path().join(self.builds.to_string());
        std::fs::create_dir(&directory).map_err(|error| Failure::new(Kind::File, error))?;
        Ok(directory)
    }

    /// Bring the running program up to the sources on disk.
    fn update(&mut self) -> Result<(), Failure> {
        let started = Instant::now();
        let directory = self.build_directory()?;
        let suspects = std::mem::take(&mut self.suspects);
        let building = self.building();
        let Some(running) = &mut self.running else {
            return Ok(());
        };
        let lowered = self
            .compiler
            .lower(&self.args.common, Some(&running.history));
        drop(building);
        if crate::signal::pending_terminations().is_some() {
            return Ok(());
        }
        let Ok(lowered) = lowered else {
            self.behind = true;
            say("not applied. The program keeps running its last version.");
            self.watch();
            return Ok(());
        };
        let change = if running.native.changed(&lowered.inputs) {
            Change::Restart(vec!["its native code changed".to_owned()])
        } else {
            running.history.compare(&lowered.version)
        };
        match change {
            Change::Nothing => {
                for path in suspects {
                    *self.idle.entry(path).or_default() += 1;
                }
                if std::mem::take(&mut self.behind) {
                    say("the source matches the running program again.");
                }
            }
            Change::Restart(reasons) => {
                self.behind = true;
                let reasons = join(&reasons);
                if self.args.restart {
                    say(&format!("restarting, because {reasons}."));
                    return self.start();
                }
                say(&format!(
                    "not applied, because {reasons}. The program keeps running its last version. \
                     Type r and Enter to restart it with fresh state."
                ));
            }
            Change::Replace(replacement)
                if self.args.restart && !replacement.waiting.is_empty() =>
            {
                say(&format!(
                    "restarting to pick up {}.",
                    join(&replacement.waiting)
                ));
                return self.start();
            }
            Change::Replace(replacement) => {
                for path in suspects {
                    self.idle.remove(&path);
                }
                return self.apply(lowered, &replacement, &directory.join("change"), started);
            }
        }
        self.watch();
        Ok(())
    }

    /// Build the change that `replacement` describes at `path` and have the
    /// running program load it.
    fn apply(
        &mut self,
        lowered: Lowered,
        replacement: &Replacement,
        path: &Path,
        started: Instant,
    ) -> Result<(), Failure> {
        let building = self.building();
        let Some(running) = &mut self.running else {
            return Ok(());
        };
        let plan = ReloadPlan {
            generation: running.history.generation(),
            redirects: replacement.redirects.clone(),
        };
        let native = !running.native.packages.is_empty();
        let built = self.compiler.patch(&lowered, path, &plan, native);
        drop(building);
        if crate::signal::pending_terminations().is_some() {
            return Ok(());
        }
        let loaded = match built {
            Ok(()) => running.load(path),
            Err(_) => Err("the change could not be built".to_owned()),
        };
        match loaded {
            Ok(reached) => {
                running.history.push(lowered.version);
                self.behind = false;
                say(&report(replacement, reached.actors, started));
                if !reached.crashed.is_empty() {
                    let crashed = join_with(&reached.crashed, "or");
                    if self.args.restart {
                        say(&format!(
                            "restarting, because no {crashed} is running after a crash."
                        ));
                        return self.start();
                    }
                    say(&format!(
                        "no {crashed} is running, because it crashed earlier. \
                         Type r and Enter to restart with fresh state."
                    ));
                }
            }
            Err(error) if self.args.restart => {
                say(&format!("restarting, because {error}."));
                return self.start();
            }
            Err(error) => {
                if let Some(status) = running.ended()? {
                    self.running = None;
                    say(&format!(
                        "the program ended ({status}) before it took the change."
                    ));
                    return self.start();
                }
                self.behind = true;
                let state = if running.control.is_some() {
                    " The program keeps running its last version."
                } else {
                    ""
                };
                say(&format!(
                    "not applied: {error}.{state} \
                     Type r and Enter to restart it with fresh state."
                ));
            }
        }
        self.watch();
        Ok(())
    }

    /// Pass on a request for what holds the program open, which it answers on
    /// the terminal and keeps running.
    fn ask_for_report(&self) {
        if let Some(running) = &self.running {
            running.child.signal(libc::SIGQUIT);
        }
    }

    /// Let the program shut down its own way, however long that takes, and end
    /// as it does. A second request kills it, as the program itself announces.
    fn stop(&mut self, requests: crate::signal::Requests) -> ProgramEnd {
        let end = ProgramEnd::Signalled(requests.termination().unwrap_or(libc::SIGTERM));
        let Some(running) = &mut self.running else {
            return end;
        };
        for (signal, _) in requests.each_termination() {
            running.child.signal(signal);
        }
        // Both may have arrived during a compile.
        if requests.terminations.iter().sum::<usize>() > 1 {
            self.running = None;
            return end;
        }
        loop {
            if let Ok(Some(status)) = running.child.try_wait() {
                self.running = None;
                return ProgramEnd::of(status);
            }
            let requests = self.signals.take();
            if requests.termination().is_some() {
                self.running = None;
                return end;
            }
            if requests.quits > 0 {
                running.child.signal(libc::SIGQUIT);
            }
            std::thread::sleep(Duration::from_millis(10));
        }
    }
}

/// Watches for termination requests while a compile keeps the session busy.
struct Building {
    /// Dropping the sender ends the watch.
    watch: Option<(mpsc::Sender<()>, std::thread::JoinHandle<()>)>,
}

impl Building {
    /// Without a `program`, a request ends the command at once, as nothing has
    /// to shut down. With one, the session passes the first request on once
    /// the compile is over, and a second ends both.
    fn start(directories: Vec<PathBuf>, program: Option<u32>) -> Self {
        let (busy, over) = mpsc::channel::<()>();
        let watch = std::thread::spawn(move || {
            let patience = usize::from(program.is_some());
            while over.recv_timeout(Duration::from_millis(20))
                == Err(mpsc::RecvTimeoutError::Timeout)
            {
                let Some((_, signal)) =
                    crate::signal::pending_terminations().filter(|(count, _)| *count > patience)
                else {
                    continue;
                };
                if let Some(program) = program {
                    // SAFETY: the session reaps the program only after the
                    // compile, so this still names its process group.
                    unsafe { libc::killpg(program.cast_signed(), libc::SIGKILL) };
                }
                for directory in &directories {
                    let _ = std::fs::remove_dir_all(directory);
                }
                crate::process::end_immediately(ProgramEnd::Signalled(signal));
            }
        });
        Self {
            watch: Some((busy, watch)),
        }
    }
}

impl Drop for Building {
    fn drop(&mut self) {
        if let Some((busy, watch)) = self.watch.take() {
            drop(busy);
            let _ = watch.join();
        }
    }
}

/// Send each line typed at the terminal, while this command is in its
/// foreground.
fn read_keys(typed: &mpsc::Sender<String>) {
    // Reading from the background stops the whole command, unless the reader
    // blocks the signal that does it. The read then fails.
    // SAFETY: the set is initialized before use and this changes only the
    // calling thread's mask.
    unsafe {
        let mut signals: libc::sigset_t = std::mem::zeroed();
        libc::sigemptyset(&raw mut signals);
        libc::sigaddset(&raw mut signals, libc::SIGTTIN);
        libc::pthread_sigmask(libc::SIG_BLOCK, &raw const signals, std::ptr::null_mut());
    }
    loop {
        let mut line = String::new();
        match std::io::stdin().read_line(&mut line) {
            Ok(0) => return,
            Ok(_) => {
                if typed.send(line).is_err() {
                    return;
                }
            }
            Err(error) if error.raw_os_error() == Some(libc::EIO) => {
                std::thread::sleep(Duration::from_millis(200));
            }
            Err(_) => return,
        }
    }
}

/// The program's connection, or none if it ended before making one.
fn accept(
    listener: &UnixListener,
    child: &mut LiveChild,
) -> Result<Option<BufReader<UnixStream>>, Failure> {
    let limit = Instant::now() + REPLY_LIMIT;
    while Instant::now() < limit {
        match listener.accept() {
            Ok((control, _)) => {
                control
                    .set_nonblocking(false)
                    .and_then(|()| control.set_read_timeout(Some(REPLY_LIMIT)))
                    .map_err(command_failure)?;
                return Ok(Some(BufReader::new(control)));
            }
            Err(error) if error.kind() == ErrorKind::WouldBlock => {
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

fn seconds(started: Instant) -> String {
    format!("{:.2} s", started.elapsed().as_secs_f64())
}

fn join(items: &[String]) -> String {
    join_with(items, "and")
}

fn join_with(items: &[String], word: &str) -> String {
    match items {
        [] => String::new(),
        [only] => only.clone(),
        [first, second] => format!("{first} {word} {second}"),
        [rest @ .., last] => format!("{}, {word} {last}", rest.join(", ")),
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
    let loops = if replacement.loops.is_empty() {
        String::new()
    } else {
        format!(
            " If a loop in {} is running now, it keeps its earlier code until a restart.",
            join(&replacement.loops)
        )
    };
    format!(
        "applied {} in {}{kept}.{waiting}{loops}",
        join(&replacement.changed),
        seconds(started)
    )
}
