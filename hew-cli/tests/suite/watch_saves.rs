//! `--watch` sees every way an editor saves a source: a new file renamed over
//! it, and a write into the file itself. Each rebuild is identified by its own
//! output, so a missed save fails once `BOUND` passes.

use crate::support;

use std::io::{BufRead, BufReader, Read};
use std::path::Path;
use std::process::{Child, Stdio};
use std::sync::mpsc;
use std::time::{Duration, Instant};

use support::{hew_command, require_codegen};

const BOUND: Duration = Duration::from_mins(2);

struct Watcher {
    child: Child,
    lines: mpsc::Receiver<String>,
}

impl Watcher {
    fn start(directory: &Path, args: &[&str]) -> Self {
        let mut child = hew_command()
            .args(args)
            .current_dir(directory)
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("start watch");
        let (sender, lines) = mpsc::channel();
        let forward = |stream: Box<dyn Read + Send>| {
            let sender = sender.clone();
            std::thread::spawn(move || {
                for line in BufReader::new(stream).lines().map_while(Result::ok) {
                    if sender.send(line).is_err() {
                        break;
                    }
                }
            });
        };
        forward(Box::new(child.stdout.take().unwrap()));
        forward(Box::new(child.stderr.take().unwrap()));
        Self { child, lines }
    }

    fn expect(&self, marker: &str) {
        let deadline = Instant::now() + BOUND;
        let mut seen = String::new();
        while let Ok(line) = self
            .lines
            .recv_timeout(deadline.saturating_duration_since(Instant::now()))
        {
            if line.contains(marker) {
                return;
            }
            seen.push_str(&line);
            seen.push('\n');
        }
        panic!("`{marker}` never appeared:\n{seen}");
    }
}

impl Drop for Watcher {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

fn rename_save(path: &Path, text: &str) {
    let temporary = path.with_extension("hew.tmp");
    std::fs::write(&temporary, text).unwrap();
    std::fs::rename(temporary, path).unwrap();
}

fn in_place_save(path: &Path, text: &str) {
    std::fs::write(path, text).unwrap();
}

/// Save `name` both ways, twice over, then add a module beside it.
fn every_save_reruns(args: &[&str], name: &str, source: impl Fn(&str) -> String) {
    let directory = support::tempdir();
    let path = directory.path().join(name);
    std::fs::write(&path, source("marker_start")).unwrap();
    let watcher = Watcher::start(directory.path(), args);
    watcher.expect("marker_start");

    let saves: [fn(&Path, &str); 5] = [
        rename_save,
        in_place_save,
        rename_save,
        in_place_save,
        rename_save,
    ];
    for (index, save) in saves.into_iter().enumerate() {
        let marker = format!("marker_{index}");
        save(&path, &source(&marker));
        watcher.expect(&marker);
    }

    std::fs::write(
        directory.path().join("added.hew"),
        "pub fn one() -> i64 {\n    1\n}\n",
    )
    .unwrap();
    watcher.expect("added.hew");
}

#[test]
fn check_watch_sees_every_save() {
    // The undefined name is quoted by the diagnostic.
    every_save_reruns(&["check", "--watch", "app.hew"], "app.hew", |marker| {
        format!("fn main() {{\n    println({marker});\n}}\n")
    });
}

#[test]
fn run_watch_sees_every_save() {
    require_codegen();
    every_save_reruns(&["run", "--watch", "app.hew"], "app.hew", |marker| {
        format!("fn main() {{\n    println(\"{marker}\");\n}}\n")
    });
}

#[test]
fn test_watch_sees_every_save() {
    require_codegen();
    every_save_reruns(
        &["test", "--watch", "app_test.hew"],
        "app_test.hew",
        |marker| format!("#[test]\nfn {marker}() {{}}\n"),
    );
}
