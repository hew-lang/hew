//! `hew agent mcp`: the command line as Model Context Protocol tools over
//! stdin and stdout.
//!
//! Each tool is one command, and its input schema comes from the same clap
//! definition that parses the command line. A call runs `hew` with
//! `HEW_FORMAT=json` and returns what it printed, so a tool never behaves
//! differently from the command it names.
//!
//! The server speaks the current protocol, where every request carries its
//! version, and the older ones that open with `initialize`.

use rustc_hash::FxHashMap as HashMap;
use std::collections::hash_map::Entry;
use std::ffi::OsString;
use std::fmt::Write as _;
use std::io::{BufRead as _, Read as _, Write as _};
use std::process::{Child, Command as Process, Stdio};
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};

use clap::{Arg, Command};
use serde_json::{json, Map, Value};

use super::effects::{self, Effects};
use super::{
    possible_values, shared_flag_sets, takes_many, takes_value, visible_args, visible_subcommands,
    SharedFlags,
};

/// The protocol version whose requests each carry their own version.
const CURRENT: &str = "2026-07-28";
/// Versions that open with an `initialize` handshake, newest first.
const HANDSHAKE: &[&str] = &["2025-11-25", "2025-06-18", "2025-03-26", "2024-11-05"];
const VERSION_FIELD: &str = "io.modelcontextprotocol/protocolVersion";

const PARSE_ERROR: i64 = -32700;
const INVALID_REQUEST: i64 = -32600;
const METHOD_NOT_FOUND: i64 = -32601;
const INVALID_PARAMS: i64 = -32602;
const UNSUPPORTED_VERSION: i64 = -32022;

/// Tools never change while the server runs.
const CACHE_MS: u64 = 3_600_000;

/// How long a cancelled command has to stop by itself.
#[cfg(unix)]
const STOP_GRACE: std::time::Duration = std::time::Duration::from_secs(2);

const POLL: std::time::Duration = std::time::Duration::from_millis(10);

const INSTRUCTIONS: &str = "\
Tools that build, check, run and test Hew programs, and explain the language. \
Start with `agent_context` for the project, `check` after an edit, and \
`explain` for an error code, keyword or standard library name. Set `directory` \
to work on a project elsewhere.";

/// One command offered as a tool.
struct Tool {
    name: String,
    /// The command path after `hew`.
    path: Vec<String>,
    command: Command,
    effects: Effects,
}

pub fn cmd_mcp(root: &Command) {
    let server = Arc::new(Server {
        tools: tools(root),
        shared: shared_flag_sets(),
        running: Mutex::new(HashMap::default()),
        output: Mutex::new(std::io::stdout()),
    });
    let mut calls = Vec::new();
    for line in std::io::stdin().lock().lines() {
        let Ok(line) = line else { break };
        if line.trim().is_empty() {
            continue;
        }
        match serde_json::from_str::<Value>(&line) {
            Ok(message) => calls.extend(server.receive(&message)),
            Err(error) => server.send(&failure(
                &Value::Null,
                PARSE_ERROR,
                &error.to_string(),
                None,
            )),
        }
    }
    // The client is gone, so nothing will read what a running command prints.
    server.stop_all();
    for call in calls {
        let _ = call.join();
    }
}

struct Server {
    tools: Vec<Tool>,
    shared: Vec<SharedFlags>,
    /// Commands in progress, by the request that started them.
    running: Mutex<HashMap<String, Arc<Mutex<Call>>>>,
    output: Mutex<std::io::Stdout>,
}

/// A tool call, known from the moment its request arrives so that a
/// cancellation reaches it before its command has started.
#[derive(Default)]
struct Call {
    cancelled: bool,
    child: Option<Child>,
}

impl Server {
    /// Answer one message. A tool call runs on its own thread, so a slow
    /// command does not hold up a cancellation or another call.
    fn receive(self: &Arc<Self>, message: &Value) -> Option<std::thread::JoinHandle<()>> {
        let id = message.get("id").cloned();
        let Some(method) = message.get("method").and_then(Value::as_str) else {
            // A response needs no answer: this server asks nothing.
            if message.get("result").is_none() && message.get("error").is_none() {
                self.send(&failure(
                    &Value::Null,
                    INVALID_REQUEST,
                    "not a JSON-RPC request",
                    None,
                ));
            }
            return None;
        };
        let params = message.get("params").cloned().unwrap_or(Value::Null);
        let Some(id) = id else {
            if method == "notifications/cancelled" {
                if let Some(request) = params.get("requestId") {
                    self.stop(&request.to_string());
                }
            }
            return None;
        };
        if method == "tools/call" {
            if let Err(error) = version(&params) {
                self.send(&failure(
                    &id,
                    UNSUPPORTED_VERSION,
                    "Unsupported protocol version",
                    Some(error),
                ));
                return None;
            }
            let call = Arc::new(Mutex::new(Call::default()));
            let key = id.to_string();
            let fresh = match lock(&self.running).entry(key.clone()) {
                Entry::Occupied(_) => false,
                Entry::Vacant(entry) => {
                    entry.insert(Arc::clone(&call));
                    true
                }
            };
            if !fresh {
                self.send(&failure(
                    &id,
                    INVALID_REQUEST,
                    "a call with this id is still running",
                    None,
                ));
                return None;
            }
            let server = Arc::clone(self);
            return Some(std::thread::spawn(move || {
                let answer = server.call(&id, &params, &call);
                // A cancelled request has left the map and gets no response,
                // even if a later request took its id.
                let current = {
                    let mut running = lock(&server.running);
                    let current = running
                        .get(&key)
                        .is_some_and(|running| Arc::ptr_eq(running, &call));
                    if current {
                        running.remove(&key);
                    }
                    current
                };
                if current {
                    server.send(&answer);
                }
            }));
        }
        self.send(&self.answer(&id, method, &params));
        None
    }

    fn answer(&self, id: &Value, method: &str, params: &Value) -> Value {
        if let Err(error) = version(params) {
            return failure(
                id,
                UNSUPPORTED_VERSION,
                "Unsupported protocol version",
                Some(error),
            );
        }
        match method {
            "initialize" => success(id, &handshake(params)),
            "ping" => success(id, &json!({})),
            "server/discover" => {
                let mut result = cacheable(json!({
                    "supportedVersions": supported(),
                    "capabilities": { "tools": {} },
                    "instructions": INSTRUCTIONS,
                }));
                result["_meta"] = json!({ "io.modelcontextprotocol/serverInfo": server_info() });
                success(id, &result)
            }
            "tools/list" => {
                let tools: Vec<Value> = self
                    .tools
                    .iter()
                    .map(|tool| tool.describe(&self.shared))
                    .collect();
                success(id, &cacheable(json!({ "tools": tools })))
            }
            _ => failure(id, METHOD_NOT_FOUND, &format!("no method `{method}`"), None),
        }
    }

    fn call(&self, id: &Value, params: &Value, call: &Mutex<Call>) -> Value {
        let name = params
            .get("name")
            .and_then(Value::as_str)
            .unwrap_or_default();
        let Some(tool) = self.tools.iter().find(|tool| tool.name == name) else {
            return failure(id, INVALID_PARAMS, &format!("no tool `{name}`"), None);
        };
        let empty = Map::new();
        let arguments = params
            .get("arguments")
            .and_then(Value::as_object)
            .unwrap_or(&empty);
        let (text, failed) = tool
            .command_line(arguments, &self.shared)
            .and_then(|line| run(call, &line))
            .unwrap_or_else(|error| (error, true));
        success(
            id,
            &json!({
                "resultType": "complete",
                "content": [{ "type": "text", "text": text }],
                "isError": failed,
            }),
        )
    }

    fn stop(&self, request: &str) {
        let running = lock(&self.running).remove(request);
        if let Some(call) = running {
            std::thread::spawn(move || end(&call));
        }
    }

    fn stop_all(&self) {
        let running: Vec<_> = lock(&self.running).drain().collect();
        std::thread::scope(|scope| {
            for (_, call) in &running {
                scope.spawn(|| end(call));
            }
        });
    }

    fn send(&self, message: &Value) {
        let mut output = lock(&self.output);
        // A closed pipe means the client is gone; reading stdin ends next.
        let _ = writeln!(output, "{message}");
        let _ = output.flush();
    }
}

/// Run `hew` and return what it printed and whether it failed.
fn run(call: &Mutex<Call>, line: &[OsString]) -> Result<(String, bool), String> {
    let (mut stdout, mut stderr) = {
        let mut call = lock(call);
        if call.cancelled {
            return Err("cancelled".to_string());
        }
        let mut child = std::env::current_exe()
            .and_then(|hew| {
                Process::new(hew)
                    .args(line)
                    .env("HEW_FORMAT", "json")
                    .env("NO_COLOR", "1")
                    .stdin(Stdio::null())
                    .stdout(Stdio::piped())
                    .stderr(Stdio::piped())
                    .spawn()
            })
            .map_err(|error| format!("cannot start hew: {error}"))?;
        let pipes = (
            child.stdout.take().expect("stdout is piped"),
            child.stderr.take().expect("stderr is piped"),
        );
        call.child = Some(child);
        pipes
    };
    let errors = std::thread::spawn(move || {
        let mut bytes = Vec::new();
        let _ = stderr.read_to_end(&mut bytes);
        bytes
    });
    let mut output = Vec::new();
    let _ = stdout.read_to_end(&mut output);
    let errors = errors.join().unwrap_or_default();
    // A command can close its output and run on, so leave the lock free for a
    // cancellation while waiting.
    let status = loop {
        let polled = poll(&mut lock(call));
        match polled {
            Ok(None) => std::thread::sleep(POLL),
            Ok(Some(status)) => break Ok(status),
            Err(error) => break Err(error),
        }
    };

    let mut text = String::from_utf8_lossy(&output).into_owned();
    let errors = String::from_utf8_lossy(&errors);
    if !errors.trim().is_empty() {
        if !text.is_empty() {
            text.push('\n');
        }
        text.push_str(errors.trim_end());
    }
    let failed = match status {
        Ok(status) if status.success() => false,
        Ok(status) => {
            let _ = write!(text, "\n({status})");
            true
        }
        Err(error) => {
            let _ = write!(text, "\n(cannot read the exit status: {error})");
            true
        }
    };
    Ok((text, failed))
}

fn poll(call: &mut Call) -> std::io::Result<Option<std::process::ExitStatus>> {
    call.child
        .as_mut()
        .expect("the command has started")
        .try_wait()
}

/// Cancel a call. Its command is asked to stop, which `hew run` passes on to
/// the program, and is ended if it has not after a moment.
fn end(call: &Mutex<Call>) {
    let mut held = lock(call);
    held.cancelled = true;
    if held.child.is_none() {
        return;
    }
    #[cfg(unix)]
    {
        if !matches!(poll(&mut held), Ok(None)) {
            return;
        }
        let pid = held.child.as_ref().map(Child::id).unwrap_or_default();
        // SAFETY: `kill` only sends a signal. The child was running a moment
        // ago and only a holder of this lock reaps it, so the pid is its.
        unsafe { libc::kill(pid.cast_signed(), libc::SIGTERM) };
        drop(held);
        let deadline = std::time::Instant::now() + STOP_GRACE;
        while std::time::Instant::now() < deadline {
            if !matches!(poll(&mut lock(call)), Ok(None)) {
                return;
            }
            std::thread::sleep(POLL);
        }
        held = lock(call);
    }
    if let Some(child) = &mut held.child {
        let _ = child.kill();
    }
}

fn lock<T>(mutex: &Mutex<T>) -> MutexGuard<'_, T> {
    mutex.lock().unwrap_or_else(PoisonError::into_inner)
}

fn supported() -> Vec<&'static str> {
    std::iter::once(CURRENT)
        .chain(HANDSHAKE.iter().copied())
        .collect()
}

/// Refuse a request that names a version this server does not speak. Older
/// clients name theirs in `initialize` instead.
fn version(params: &Value) -> Result<(), Value> {
    match params
        .pointer("/_meta")
        .and_then(|meta| meta.get(VERSION_FIELD))
    {
        Some(version) if version != CURRENT => Err(json!({
            "supported": supported(),
            "requested": version,
        })),
        _ => Ok(()),
    }
}

fn handshake(params: &Value) -> Value {
    let requested = params.get("protocolVersion").and_then(Value::as_str);
    let agreed = HANDSHAKE
        .iter()
        .find(|version| Some(**version) == requested)
        .unwrap_or(&HANDSHAKE[0]);
    json!({
        "protocolVersion": agreed,
        "capabilities": { "tools": {} },
        "serverInfo": server_info(),
        "instructions": INSTRUCTIONS,
    })
}

fn server_info() -> Value {
    json!({ "name": "hew", "version": env!("CARGO_PKG_VERSION") })
}

fn cacheable(mut result: Value) -> Value {
    result["resultType"] = json!("complete");
    result["ttlMs"] = json!(CACHE_MS);
    result["cacheScope"] = json!("public");
    result
}

fn success(id: &Value, result: &Value) -> Value {
    json!({ "jsonrpc": "2.0", "id": id, "result": result })
}

fn failure(id: &Value, code: i64, message: &str, data: Option<Value>) -> Value {
    let mut error = json!({ "code": code, "message": message });
    if let Some(data) = data {
        error["data"] = data;
    }
    json!({ "jsonrpc": "2.0", "id": id, "error": error })
}

/// Every visible command an agent can run by itself.
fn tools(root: &Command) -> Vec<Tool> {
    fn visit(command: &Command, path: &mut Vec<String>, tools: &mut Vec<Tool>) {
        for sub in visible_subcommands(command) {
            path.push(sub.get_name().to_string());
            if let Some(effects) = effects::of(path).filter(|effects| !effects.needs_person) {
                tools.push(Tool {
                    name: path.join("_").replace('-', "_"),
                    path: path.clone(),
                    command: sub.clone(),
                    effects,
                });
            }
            visit(sub, path, tools);
            path.pop();
        }
    }
    let mut tools = Vec::new();
    visit(root, &mut Vec::new(), &mut tools);
    tools
}

/// The input property for an argument: `--dry-run` is `dry_run`.
fn property(arg: &Arg) -> String {
    arg.get_long()
        .unwrap_or_else(|| arg.get_id().as_str())
        .replace('-', "_")
}

impl Tool {
    /// The arguments a call can set. Output is always JSON where the command
    /// has it, so that choice of `--format` is left out.
    fn arguments(&self) -> impl Iterator<Item = &Arg> {
        visible_args(&self.command).filter(|arg| {
            !(arg.get_long() == Some("format")
                && possible_values(arg).iter().any(|value| value == "json"))
                && arg.get_long() != Some("watch")
        })
    }

    fn describe(&self, shared: &[SharedFlags]) -> Value {
        let taken: Vec<&SharedFlags> = shared
            .iter()
            .filter(|set| set.taken_by(&self.command))
            .collect();
        let mut properties = Map::new();
        properties.insert(
            "directory".into(),
            json!({ "type": "string", "description": "Directory to run in, as with `hew -C`" }),
        );
        let mut required = Vec::new();
        for arg in self.arguments() {
            // The flags every compiling command shares would triple the size
            // of this list; `flags` still accepts them.
            if taken
                .iter()
                .any(|set| set.ids().any(|id| arg.get_id() == id))
            {
                continue;
            }
            if arg.is_required_set() {
                required.push(property(arg));
            }
            properties.insert(property(arg), argument_schema(arg));
        }
        if !taken.is_empty() {
            let names: Vec<&str> = taken.iter().map(|set| set.name).collect();
            properties.insert(
                "flags".into(),
                json!({
                    "type": "array",
                    "items": { "type": "string" },
                    "description": format!(
                        "More command-line flags: the {} that `agent_schema` lists",
                        names.join(" and ")
                    ),
                }),
            );
        }
        json!({
            "name": self.name,
            "description": self.description(),
            "inputSchema": {
                "type": "object",
                "properties": properties,
                "required": required,
                "additionalProperties": false,
            },
            "annotations": {
                "readOnlyHint": self.effects.writes.is_empty() && !self.effects.runs_code,
                "openWorldHint": !self.effects.network.is_empty() || self.effects.runs_code,
            },
        })
    }

    fn description(&self) -> String {
        let mut text = self
            .command
            .get_about()
            .map(ToString::to_string)
            .unwrap_or_default();
        text = format!(
            "{} (`hew {}`).",
            text.trim_end_matches('.'),
            self.path.join(" ")
        );
        if !self.effects.writes.is_empty() {
            let _ = write!(text, " Writes: {}.", self.effects.writes);
        }
        text
    }

    /// The command line for a call's arguments, or what is wrong with them.
    fn command_line(
        &self,
        arguments: &Map<String, Value>,
        shared: &[SharedFlags],
    ) -> Result<Vec<OsString>, String> {
        let taken: Vec<&SharedFlags> = shared
            .iter()
            .filter(|set| set.taken_by(&self.command))
            .collect();
        let mut line: Vec<OsString> = Vec::new();
        if let Some(directory) = arguments.get("directory") {
            let directory = scalar("directory", directory)?;
            line.push(format!("-C={directory}").into());
        }
        line.extend(self.path.iter().map(OsString::from));
        let known: Vec<&Arg> = self.arguments().collect();
        let allows_flags = !taken.is_empty();
        for name in arguments.keys() {
            if name == "directory" {
                continue;
            }
            if name == "flags" {
                if !allows_flags {
                    return Err(format!("`{}` does not accept `flags`", self.name));
                }
                continue;
            }
            if !known.iter().any(|arg| property(arg) == *name) {
                let mut names: Vec<String> = known.iter().map(|arg| property(arg)).collect();
                names.push("directory".into());
                if allows_flags {
                    names.push("flags".into());
                }
                return Err(format!(
                    "`{}` has no argument `{name}`; it takes {}",
                    self.name,
                    names.join(", ")
                ));
            }
        }
        for arg in known.iter().filter(|arg| !arg.is_positional()) {
            let Some(value) = arguments.get(&property(arg)) else {
                continue;
            };
            let flag = arg
                .get_long()
                .map(|long| format!("--{long}"))
                .or_else(|| arg.get_short().map(|short| format!("-{short}")))
                .unwrap_or_default();
            if takes_value(arg) {
                for value in values(&property(arg), value)? {
                    line.push(format!("{flag}={value}").into());
                }
            } else {
                match value {
                    Value::Bool(true) => line.push(flag.into()),
                    Value::Bool(false) | Value::Null => {}
                    _ => return Err(format!("`{}` must be true or false", property(arg))),
                }
            }
        }
        if let Some(flags) = arguments.get("flags") {
            let flags = values("flags", flags)?;
            validate_shared_flags(&flags, &taken, &self.name)?;
            line.extend(flags.into_iter().map(OsString::from));
        }
        let mut separated = false;
        for arg in known.iter().filter(|arg| arg.is_positional()) {
            let Some(value) = arguments.get(&property(arg)) else {
                continue;
            };
            for value in values(&property(arg), value)? {
                // After `--`, a value that starts with a dash is not a flag.
                if !separated && (arg.is_last_set() || value.starts_with('-')) {
                    line.push("--".into());
                    separated = true;
                }
                line.push(value.into());
            }
        }
        Ok(line)
    }
}

fn validate_shared_flags(
    flags: &[String],
    taken: &[&SharedFlags],
    tool_name: &str,
) -> Result<(), String> {
    let allowed: Vec<&Arg> = taken
        .iter()
        .flat_map(|set| visible_args(&set.args))
        .collect();
    let mut index = 0;
    while index < flags.len() {
        let entry = &flags[index];
        if entry == "--" {
            return Err("`--` is not allowed in `flags`".to_string());
        }
        if entry.starts_with("--watch") {
            return Err("`--watch` never ends, so a tool cannot use it".to_string());
        }
        if entry == "-C" || entry.starts_with("-C=") {
            return Err("use the `directory` argument instead of `-C` in `flags`".to_string());
        }
        let matched = if let Some(long_part) = entry.strip_prefix("--") {
            let (name, has_eq) = long_part
                .split_once('=')
                .map_or((long_part, false), |(n, _)| (n, true));
            allowed
                .iter()
                .find(|arg| arg.get_long() == Some(name))
                .map(|arg| (arg, has_eq))
        } else if entry.starts_with('-') && entry.len() >= 2 {
            let mut chars = entry[1..].chars();
            let short = chars.next().expect("length >= 2");
            let rest = chars.as_str();
            let has_inline = !rest.is_empty();
            allowed
                .iter()
                .find(|arg| arg.get_short() == Some(short))
                .map(|arg| (arg, has_inline))
        } else {
            None
        };
        let Some((arg, has_inline_value)) = matched else {
            return Err(format!(
                "flag `{entry}` is not in the shared flags accepted by `{tool_name}`"
            ));
        };
        if takes_value(arg) {
            if !has_inline_value {
                index += 1;
                if index >= flags.len() {
                    return Err(format!("flag `{entry}` requires a value"));
                }
            }
        } else if has_inline_value {
            return Err(format!("flag `{entry}` does not take a value"));
        }
        index += 1;
    }
    Ok(())
}

fn argument_schema(arg: &Arg) -> Value {
    let mut schema = if takes_value(arg) {
        let mut one = json!({ "type": "string" });
        let choices = possible_values(arg);
        if !choices.is_empty() {
            one["enum"] = json!(choices);
        }
        if takes_many(arg) {
            json!({ "type": "array", "items": one })
        } else {
            one
        }
    } else {
        json!({ "type": "boolean" })
    };
    if let Some(help) = arg.get_help() {
        schema["description"] = json!(help.to_string());
    }
    schema
}

fn values(name: &str, value: &Value) -> Result<Vec<String>, String> {
    match value {
        Value::Null => Ok(Vec::new()),
        Value::Array(items) => items.iter().map(|item| scalar(name, item)).collect(),
        other => Ok(vec![scalar(name, other)?]),
    }
}

fn scalar(name: &str, value: &Value) -> Result<String, String> {
    match value {
        Value::String(text) => Ok(text.clone()),
        Value::Number(number) => Ok(number.to_string()),
        Value::Bool(flag) => Ok(flag.to_string()),
        _ => Err(format!("`{name}` must be text")),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tool(name: &str) -> Tool {
        tools(&crate::help::hew_command())
            .into_iter()
            .find(|tool| tool.name == name)
            .unwrap_or_else(|| panic!("no tool `{name}`"))
    }

    fn line(name: &str, arguments: &Value) -> Result<Vec<String>, String> {
        let arguments = arguments.as_object().expect("object").clone();
        tool(name)
            .command_line(&arguments, &shared_flag_sets())
            .map(|line| {
                line.into_iter()
                    .map(|part| part.into_string().expect("text"))
                    .collect()
            })
    }

    #[test]
    fn a_call_becomes_the_command_a_person_would_type() {
        assert_eq!(
            line(
                "fix",
                &json!({ "directory": "app", "dry_run": true, "package": ["a", "b"] })
            ),
            Ok(["-C=app", "fix", "--dry-run", "--package=a", "--package=b"]
                .map(String::from)
                .to_vec())
        );
        assert_eq!(
            line("explain", &json!({ "topic": "-x" })),
            Ok(["explain", "--", "-x"].map(String::from).to_vec())
        );
        assert_eq!(
            line("check", &json!({ "input": "a.hew", "flags": ["--locked"] })),
            Ok(["check", "--locked", "a.hew"].map(String::from).to_vec())
        );
        let error = line("check", &json!({ "inputs": "a.hew" })).expect_err("unknown argument");
        assert!(error.contains("no argument `inputs`"), "{error}");
        let error = line("check", &json!({ "flags": ["--watch"] })).expect_err("endless");
        assert!(error.contains("--watch"), "{error}");
        let error = line("check", &json!({ "flags": ["-C", "/tmp"] })).expect_err("directory flag");
        assert!(error.contains("-C"), "{error}");
        let error = line("check", &json!({ "flags": ["--unknown"] })).expect_err("unknown flag");
        assert!(error.contains("not in the shared flags"), "{error}");
        let error = line("check", &json!({ "flags": ["--"] })).expect_err("separator");
        assert!(error.contains("`--`"), "{error}");
        let error = line("explain", &json!({ "flags": ["--locked"] }))
            .expect_err("flags omitted from schema");
        assert!(error.contains("does not accept `flags`"), "{error}");
    }

    #[test]
    fn a_call_cancelled_before_it_starts_runs_nothing() {
        let call = Mutex::new(Call::default());
        end(&call);
        assert_eq!(
            run(&call, &["version".into()]),
            Err("cancelled".to_string())
        );
        assert!(lock(&call).child.is_none());
    }

    #[test]
    fn commands_that_need_a_person_are_not_tools() {
        let names: Vec<String> = tools(&crate::help::hew_command())
            .into_iter()
            .map(|tool| tool.name)
            .collect();
        for absent in [
            "pkg_publish",
            "pkg_login",
            "lsp",
            "observe",
            "agent_mcp",
            "debug",
        ] {
            assert!(!names.iter().any(|name| name == absent), "{absent}");
        }
        for present in ["check", "agent_context", "query_refs", "pkg_search"] {
            assert!(names.iter().any(|name| name == present), "{present}");
        }
    }
}
