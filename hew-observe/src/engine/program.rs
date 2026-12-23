//! A program that the observer started: its output, its end and the recording
//! it leaves.

use std::collections::VecDeque;
use std::fs;
use std::io::{BufRead as _, BufReader, Read};
use std::path::{Path, PathBuf};
use std::process::ExitStatus;
use std::sync::{Arc, Mutex, PoisonError};
use std::thread;

use hew_observe_protocol::{decode_envelope, Recording};

/// Output lines kept.
const KEPT_LINES: usize = 10_000;

/// Where the program's profiler listens.
#[derive(Debug, Clone)]
pub enum Endpoint {
    /// A discovered Unix socket.
    Discovered,
    Tcp(String),
}

/// A started program. Dropping `poll` must end it.
pub struct Launch {
    pub name: String,
    pub pid: u32,
    pub endpoint: Endpoint,
    /// The file that `HEW_OBSERVE_RECORD` names.
    pub recording: PathBuf,
    pub stdout: Box<dyn Read + Send>,
    pub stderr: Box<dyn Read + Send>,
    /// How the program ended, once it has.
    pub poll: Box<dyn FnMut() -> std::io::Result<Option<ExitStatus>>>,
    /// Whether the observer itself was asked to end.
    pub stop: Box<dyn FnMut() -> bool>,
}

impl std::fmt::Debug for Launch {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Launch")
            .field("name", &self.name)
            .field("pid", &self.pid)
            .field("endpoint", &self.endpoint)
            .field("recording", &self.recording)
            .finish_non_exhaustive()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Stream {
    Out,
    Err,
}

#[derive(Debug, Clone)]
pub struct Line {
    /// Its place in the whole output.
    pub number: usize,
    pub stream: Stream,
    pub text: String,
}

/// How a program ended.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum End {
    Exit(i32),
    Signal(i32),
}

impl End {
    fn of(status: ExitStatus) -> Self {
        #[cfg(unix)]
        if let Some(signal) = std::os::unix::process::ExitStatusExt::signal(&status) {
            return Self::Signal(signal);
        }
        Self::Exit(status.code().unwrap_or(-1))
    }
}

#[derive(Debug, Default)]
struct Output {
    lines: VecDeque<Line>,
    count: usize,
}

pub struct Program {
    pub name: String,
    pub pid: u32,
    pub endpoint: Endpoint,
    pub end: Option<End>,
    recording: PathBuf,
    output: Arc<Mutex<Output>>,
    seen: usize,
    poll: Box<dyn FnMut() -> std::io::Result<Option<ExitStatus>>>,
    stop: Box<dyn FnMut() -> bool>,
}

impl std::fmt::Debug for Program {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Program")
            .field("name", &self.name)
            .field("pid", &self.pid)
            .field("end", &self.end)
            .finish_non_exhaustive()
    }
}

impl Program {
    #[must_use]
    pub fn new(launch: Launch) -> Self {
        let output = Arc::new(Mutex::new(Output::default()));
        for (pipe, stream) in [(launch.stdout, Stream::Out), (launch.stderr, Stream::Err)] {
            let output = Arc::clone(&output);
            // Not joined: a descendant may hold the pipe open past the end.
            thread::spawn(move || read_lines(pipe, stream, &output));
        }
        Self {
            name: launch.name,
            pid: launch.pid,
            endpoint: launch.endpoint,
            end: None,
            recording: launch.recording,
            output,
            seen: 0,
            poll: launch.poll,
            stop: launch.stop,
        }
    }

    /// Whether the observer was asked to end, and the program with it.
    pub fn must_stop(&mut self) -> bool {
        (self.stop)()
    }

    /// Look at the program again. Whether its output or its end is news.
    pub fn poll(&mut self) -> bool {
        let mut news = false;
        if self.end.is_none() {
            match (self.poll)() {
                Ok(Some(status)) => self.end = Some(End::of(status)),
                Ok(None) => {}
                Err(_) => self.end = Some(End::Exit(-1)),
            }
            news = self.end.is_some();
        }
        let count = self
            .output
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .count;
        news |= count != self.seen;
        self.seen = count;
        news
    }

    /// The kept output, oldest line first.
    #[must_use]
    pub fn output(&self) -> Vec<Line> {
        let output = self.output.lock().unwrap_or_else(PoisonError::into_inner);
        output.lines.iter().cloned().collect()
    }

    /// The state the program wrote as it ended, if it could.
    #[must_use]
    pub fn recording(&self) -> Option<Recording> {
        read_recording(&self.recording).ok()
    }
}

/// Read a file that a program wrote for `HEW_OBSERVE_RECORD`.
///
/// # Errors
/// When the file cannot be read or is not a recording of this version.
pub fn read_recording(path: &Path) -> Result<Recording, String> {
    let bytes = fs::read(path).map_err(|error| error.to_string())?;
    decode_envelope(&bytes).map_err(|error| error.to_string())
}

fn read_lines(pipe: Box<dyn Read + Send>, stream: Stream, output: &Mutex<Output>) {
    let mut pipe = BufReader::new(pipe);
    let mut bytes = Vec::new();
    loop {
        bytes.clear();
        if !matches!(pipe.read_until(b'\n', &mut bytes), Ok(read) if read > 0) {
            return;
        }
        let text = plain(&String::from_utf8_lossy(&bytes));
        // The profiler's own announcement is not the program's output.
        if stream == Stream::Err && text.starts_with("[hew-pprof] listening on ") {
            continue;
        }
        let mut output = output.lock().unwrap_or_else(PoisonError::into_inner);
        let number = output.count;
        output.count += 1;
        output.lines.push_back(Line {
            number,
            stream,
            text,
        });
        if output.lines.len() > KEPT_LINES {
            output.lines.pop_front();
        }
    }
}

/// `text` without escape sequences and control characters, which would move
/// the cursor of the terminal that shows it.
fn plain(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut chars = text.trim_end_matches(['\n', '\r']).chars().peekable();
    while let Some(c) = chars.next() {
        match c {
            '\t' => out.push_str("    "),
            '\u{1b}' => {
                if chars.next_if_eq(&'[').is_some() {
                    for c in chars.by_ref() {
                        if ('@'..='~').contains(&c) {
                            break;
                        }
                    }
                }
            }
            c if c.is_control() => {}
            c => out.push(c),
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn output_loses_escapes_and_control_characters() {
        assert_eq!(plain("\u{1b}[1;31mred\u{1b}[0m\tx\u{7}\r\n"), "red    x");
    }

    #[test]
    fn output_keeps_the_latest_lines_and_their_places() {
        let text: String = (0..KEPT_LINES + 5)
            .flat_map(|n| [n.to_string(), "\n".to_owned()])
            .collect();
        let output = Mutex::new(Output::default());
        read_lines(Box::new(std::io::Cursor::new(text)), Stream::Out, &output);
        let output = output.into_inner().unwrap();
        assert_eq!(output.lines.len(), KEPT_LINES);
        assert_eq!(
            (output.lines[0].number, output.lines[0].text.as_str()),
            (5, "5")
        );
    }
}
