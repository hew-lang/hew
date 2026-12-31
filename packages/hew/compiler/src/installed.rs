//! Compiles with an installed `hew`, which optimizes with LLVM.
//!
//! The worker writes each project to a folder of its own and runs `hew build`
//! there. It leads a process group, so whatever ends the worker also ends the
//! `hew` it started.

use std::path::{Component, Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::{mpsc, OnceLock};

use crate::worker::{reply, send, Request, INSTALLED};
use crate::{folder_of, RUNTIME, WORKER};

/// The folder of this worker, for [`end`] to delete.
static FOLDER: OnceLock<PathBuf> = OnceLock::new();

/// A diagnostic as the built-in compiler reports it.
#[derive(serde::Serialize)]
struct Problem {
    severity: String,
    message: String,
    source_module: String,
    start_offset: u64,
    end_offset: u64,
}

pub(crate) fn serve(hew: &Path, requests: &mpsc::Receiver<Request>) {
    let folder = folder_of(std::process::id());
    // A folder that is there already belongs to someone else.
    if let Err(error) = create_private(&folder) {
        return fail(&format!("{}: {error}", folder.display()));
    }
    let folder = FOLDER.get_or_init(|| folder);
    match needs_this_runtime(hew, folder) {
        Ok(()) => send(&[b"ready\n"]),
        Err(problem) => return fail(&problem),
    }
    for request in requests {
        match build(hew, folder, &request) {
            Ok(built) => reply(built.problems, built.files, &built.module),
            Err(message) => reply(
                vec![Problem {
                    severity: "error".into(),
                    message,
                    source_module: request.entry,
                    start_offset: 0,
                    end_offset: 0,
                }],
                vec![],
                &[],
            ),
        }
    }
}

/// End this process and any compile it runs, and delete its files.
pub(crate) fn end() -> ! {
    if let Some(folder) = FOLDER.get() {
        let _ = std::fs::remove_dir_all(folder);
    }
    // SAFETY: the signal goes to this worker's own process group.
    unsafe { libc::kill(0, libc::SIGKILL) };
    std::process::exit(0)
}

/// Say why the compiler cannot start, in place of `ready`.
fn fail(reason: &str) {
    send(&[reason.replace('\n', " ").as_bytes(), b"\n"]);
    end();
}

fn create_private(folder: &Path) -> std::io::Result<()> {
    use std::os::unix::fs::DirBuilderExt;
    std::fs::DirBuilder::new().mode(0o700).create(folder)
}

/// A program runs only with the runtime it was linked for, and a page gets the
/// one in this program.
fn needs_this_runtime(hew: &Path, folder: &Path) -> Result<(), String> {
    let probe = Request {
        entry: "main.hew".into(),
        paths: vec!["main.hew".into()],
        texts: vec!["fn main() {}".into()],
    };
    let built = build(hew, folder, &probe)?;
    let wanted = section(RUNTIME);
    if wanted.is_some() && section(&built.module) == wanted {
        return Ok(());
    }
    Err(format!(
        "{} is not the Hew release that this package is for ({})",
        hew.display(),
        env!("CARGO_PKG_VERSION")
    ))
}

struct Built {
    problems: Vec<Problem>,
    files: Vec<String>,
    module: Vec<u8>,
}

fn build(hew: &Path, folder: &Path, request: &Request) -> Result<Built, String> {
    let project = folder.join("project");
    let module = folder.join("program.wasm");
    let used = folder.join("program.d");
    for old in [&module, &used] {
        let _ = std::fs::remove_file(old);
    }
    let _ = std::fs::remove_dir_all(&project);
    for (path, text) in request.paths.iter().zip(&request.texts) {
        let inside = Path::new(path)
            .components()
            .all(|part| matches!(part, Component::Normal(_)));
        if path.is_empty() || !inside {
            return Err(format!("invalid project path {path}"));
        }
        write(&project.join(path), text).map_err(|error| format!("{path}: {error}"))?;
    }
    if !request.paths.contains(&request.entry) {
        return Err(format!("no file {}", request.entry));
    }
    let output = Command::new(hew)
        .args(["build", "--offline", "--format", "json"])
        .args(["--target", "wasm32-wasi", "--link=dynamic", "-o"])
        .arg(&module)
        .arg("--emit-deps")
        .arg(&used)
        .arg(&request.entry)
        .current_dir(&project)
        .env_remove(WORKER)
        .env_remove(INSTALLED)
        .env("HEW_HOME", folder.join("home"))
        .stdin(Stdio::null())
        .output()
        .map_err(|error| format!("{}: {error}", hew.display()))?;
    let problems = problems(&output.stdout);
    if output.status.success() {
        let module = std::fs::read(&module).map_err(|error| error.to_string())?;
        let listed = std::fs::read_to_string(&used).unwrap_or_default();
        return Ok(Built {
            problems,
            files: imports(&listed, request),
            module,
        });
    }
    if problems.iter().any(|problem| problem.severity == "error") {
        return Ok(Built {
            problems,
            files: vec![],
            module: vec![],
        });
    }
    let said = String::from_utf8_lossy(&output.stderr);
    Err(match said.trim() {
        "" => format!("hew ended with {}", output.status),
        text => text.to_owned(),
    })
}

fn write(path: &Path, text: &str) -> std::io::Result<()> {
    if let Some(parent) = path.parent() {
        std::fs::create_dir_all(parent)?;
    }
    std::fs::write(path, text)
}

/// The diagnostics in what `hew build --format json` prints.
fn problems(json: &[u8]) -> Vec<Problem> {
    let listed: Vec<serde_json::Value> = serde_json::from_slice(json).unwrap_or_default();
    listed
        .iter()
        .map(|one| {
            let text = |name: &str| one[name].as_str().unwrap_or_default().to_owned();
            Problem {
                severity: text("severity"),
                message: text("message"),
                source_module: text("file"),
                start_offset: one["span"]["start_byte"].as_u64().unwrap_or_default(),
                end_offset: one["span"]["end_byte"].as_u64().unwrap_or_default(),
            }
        })
        .collect()
}

/// The project's files that the first rule of a dependency file names, without
/// the entry.
fn imports(rules: &str, request: &Request) -> Vec<String> {
    let first = rules.replace("\\\n", " ");
    let first = first.lines().next().unwrap_or_default();
    // Make's rules put a backslash before a space in a name.
    let names = first.replace("\\ ", "\0");
    let read: Vec<String> = names
        .split_whitespace()
        .skip(1)
        .map(|name| name.replace('\0', " "))
        .collect();
    request
        .paths
        .iter()
        .filter(|path| **path != request.entry && read.contains(path))
        .filter(|path| {
            Path::new(path)
                .extension()
                .is_some_and(|kind| kind == "hew")
        })
        .cloned()
        .collect()
}

/// The `hew.runtime` section of a module, which names a build of the runtime.
fn section(module: &[u8]) -> Option<&[u8]> {
    let mut rest = module.get(8..)?;
    loop {
        let (&kind, after) = rest.split_first()?;
        let (size, after) = number(after)?;
        let (body, following) = after.split_at_checked(size)?;
        if kind == 0 {
            let (length, named) = number(body)?;
            let (name, payload) = named.split_at_checked(length)?;
            if name == hew_cabi::wasm_side::RUNTIME_SECTION.as_bytes() {
                return Some(payload);
            }
        }
        rest = following;
    }
}

/// An unsigned LEB128 number and what follows it.
fn number(bytes: &[u8]) -> Option<(usize, &[u8])> {
    let mut value = 0_usize;
    for (index, byte) in bytes.iter().enumerate().take(5) {
        value |= usize::from(byte & 0x7f) << (7 * index);
        if byte & 0x80 == 0 {
            return Some((value, &bytes[index + 1..]));
        }
    }
    None
}
