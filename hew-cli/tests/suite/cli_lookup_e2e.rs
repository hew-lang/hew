//! The commands that look things up: `hew explain` for the language and its
//! library, `hew query` for a program, and `hew agent` for tools.

use crate::support;

use std::io::{BufRead as _, BufReader, Write as _};
use std::path::PathBuf;
use std::process::{Output, Stdio};

use serde_json::{json, Value};
use support::{hew_command, require_codegen};

const SHAPES: &str = "\
/// The area of a square.
pub fn area(side: i64) -> i64 {
    side * side
}

pub type Box {
    side: i64;
}

impl Box {
    pub fn size(self) -> i64 {
        area(self.side)
    }
}
";

const MAIN: &str = "\
import app.shapes;

fn report(n: i64) {
    println(shapes.area(n));
}

fn main() {
    report(2);
    let area = shapes.Box { side: 3 };
    println(area.size());
}
";

struct Project {
    root: tempfile::TempDir,
}

impl Project {
    fn new() -> Self {
        let project = Self {
            root: support::tempdir(),
        };
        project.write(
            "hew.toml",
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
        );
        project.write("shapes.hew", SHAPES);
        project.write("main.hew", MAIN);
        project
    }

    fn path(&self, relative: &str) -> PathBuf {
        self.root.path().join(relative)
    }

    fn write(&self, relative: &str, text: &str) {
        std::fs::write(self.path(relative), text).unwrap();
    }

    fn command(&self, args: &[&str]) -> std::process::Command {
        let mut command = hew_command();
        command
            .args(args)
            .current_dir(self.root.path())
            .env("HEW_HOME", self.path("home"))
            .env_remove("HEW_FORMAT");
        command
    }

    fn run(&self, args: &[&str]) -> Output {
        support::run_bounded_command(self.command(args), format!("hew {}", args.join(" ")))
    }

    fn text(&self, args: &[&str]) -> String {
        let output = self.run(args);
        support::assert_success(&output, &args.join(" "));
        String::from_utf8(output.stdout).unwrap()
    }

    fn json(&self, args: &[&str]) -> Value {
        let mut args = args.to_vec();
        args.extend(["--format", "json"]);
        serde_json::from_str(&self.text(&args)).unwrap()
    }

    /// The position of the `nth` (from 0) `word` in `file`, as `hew query`
    /// takes it.
    fn at(&self, file: &str, word: &str, nth: usize) -> String {
        let source = std::fs::read_to_string(self.path(file)).unwrap();
        let offset = source.match_indices(word).nth(nth).unwrap().0;
        let line = source[..offset].matches('\n').count() + 1;
        let column = offset - source[..offset].rfind('\n').map_or(0, |end| end + 1) + 1;
        format!("{file}:{line}:{column}")
    }

    /// Send lines to `hew agent mcp` and return its replies by id.
    fn mcp(&self, messages: &[Value]) -> Vec<Value> {
        let mut child = self
            .command(&["agent", "mcp"])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let mut input = child.stdin.take().unwrap();
        for message in messages {
            writeln!(input, "{message}").unwrap();
        }
        // Closing the input cancels the calls still in progress.
        let expected = messages.iter().filter(|m| m.get("id").is_some()).count();
        let replies = BufReader::new(child.stdout.take().unwrap())
            .lines()
            .take(expected)
            .map(|line| serde_json::from_str(&line.unwrap()).unwrap())
            .collect();
        drop(input);
        let status = child.wait().unwrap();
        assert!(status.success(), "{status:?}");
        replies
    }
}

/// `file:line:column` of every place in a JSON list.
fn places(list: &Value) -> Vec<String> {
    list.as_array()
        .unwrap()
        .iter()
        .map(|place| {
            format!(
                "{}:{}:{}",
                place["file"].as_str().unwrap(),
                place["line"],
                place["column"]
            )
        })
        .collect()
}

fn reply(replies: &[Value], id: u64) -> &Value {
    replies
        .iter()
        .find(|reply| reply["id"] == id)
        .unwrap_or_else(|| panic!("no reply to {id} in {replies:?}"))
}

#[test]
fn references_cross_files_and_skip_namesakes() {
    let project = Project::new();
    // `let area` in main.hew only shares the function's spelling.
    let function = vec![
        project.at("main.hew", "area", 0),
        project.at("shapes.hew", "area", 1),
        project.at("shapes.hew", "area", 2),
    ];
    for cursor in &function {
        let answer = project.json(&["query", "refs", cursor]);
        assert_eq!(answer["schema"], "hew.query/1");
        assert_eq!(
            places(&answer["references"]),
            function,
            "from {cursor}: {answer}"
        );
    }
    let method = project.json(&["query", "refs", &project.at("shapes.hew", "size", 0)]);
    assert_eq!(
        places(&method["references"]),
        [
            project.at("main.hew", "size", 0),
            project.at("shapes.hew", "size", 0)
        ]
    );
}

const COUNTER: &str = "\
pub const LIMIT: i64 = 10;

pub actor Counter {
    var count: i64 = 0;
    receive fn bump(by: i64) -> i64 {
        count = count + by;
        count
    }
}

pub type Reading { value: i64; }

pub trait Show { fn show(self) -> string; }

impl Show for Reading {
    fn show(self) -> string { \"reading\" }
}

pub fn shown<T: Show>(item: T) -> string { item.show() }

pub fn double(n: i64) -> i64 { n * 2 }

pub fn idle() -> i64 { 0 }
";

#[test]
fn references_to_a_trait_method_include_what_implements_it() {
    let project = Project::new();
    project.write("counter.hew", COUNTER);
    let answer = project.json(&["query", "refs", &project.at("counter.hew", "show", 0)]);
    // The third match is the start of `shown`.
    let every = [0, 1, 3].map(|nth| project.at("counter.hew", "show", nth));
    assert_eq!(places(&answer["references"]), every, "{answer}");
    assert_eq!(answer["unresolved"], json!([]), "{answer}");
}

const COUNTER_USES: &str = "\
import app.counter;

fn main() {
    let c = spawn counter.Counter;
    let first = match c.bump(3) { .Ok(n) => n, .Err(_) => 0 };
    println(f\"{first} {c.bump(by: 1).is_ok()} {counter.LIMIT}\");
    let reading = counter.Reading { value: 1 };
    let counter.Reading { value } = reading;
    println(f\"{value} {counter.shown(reading)}\");
    let doubled: Vec<i64> = [1, 2].iter().map(counter.double).collect();
    println(f\"{doubled.len()}\");
}
";

fn counter_project() -> Project {
    let project = Project::new();
    project.write("counter.hew", COUNTER);
    project.write("uses.hew", COUNTER_USES);
    project
}

fn caller_names(answer: &Value) -> Vec<&str> {
    answer["function"]["callers"]
        .as_array()
        .unwrap_or_else(|| panic!("{answer}"))
        .iter()
        .map(|peer| peer["name"].as_str().unwrap())
        .collect()
}

#[test]
fn handler_calls_and_uses_in_strings_are_found() {
    let project = counter_project();
    let handler = project.at("counter.hew", "bump", 0);
    for (declaration, uses) in [
        (
            &handler,
            vec![
                handler.clone(),
                project.at("uses.hew", "bump", 0),
                project.at("uses.hew", "bump", 1),
            ],
        ),
        (
            &project.at("counter.hew", "LIMIT", 0),
            vec![
                project.at("counter.hew", "LIMIT", 0),
                project.at("uses.hew", "LIMIT", 0),
            ],
        ),
        (
            &project.at("counter.hew", "by", 0),
            vec![
                project.at("counter.hew", "by", 0),
                project.at("counter.hew", "by;", 0),
                project.at("uses.hew", "by", 0),
            ],
        ),
        (
            &project.at("counter.hew", "value", 0),
            vec![
                project.at("counter.hew", "value", 0),
                project.at("uses.hew", "value", 0),
                project.at("uses.hew", "value", 1),
            ],
        ),
    ] {
        let answer = project.json(&["query", "refs", declaration]);
        assert_eq!(places(&answer["references"]), uses, "{answer}");
        assert_eq!(answer["unresolved"], json!([]), "{answer}");
    }
    let calls = project.json(&["query", "calls", &handler]);
    assert_eq!(caller_names(&calls), ["main"]);
    assert_eq!(
        calls["function"]["callers"][0]["calls"]
            .as_array()
            .unwrap()
            .len(),
        2
    );
    assert_eq!(calls["unresolved"], json!([]));
}

#[test]
fn an_incomplete_answer_says_so() {
    let project = counter_project();
    // The checker does not know what `lost` is, so neither call has a callee.
    project.write(
        "broken.hew",
        "fn broken() {\n    let lost = missing();\n    println(f\"{lost.idle()} {lost.bump(1)}\");\n}\n",
    );
    let handler = project.at("counter.hew", "bump", 0);
    let guess = project.at("broken.hew", "bump", 0);
    for question in ["refs", "calls"] {
        let answer = project.json(&["query", question, &handler]);
        assert_eq!(places(&answer["unresolved"]), [guess.as_str()], "{answer}");
        let output = project.run(&["query", question, &handler]);
        support::assert_success(&output, question);
        let note = String::from_utf8_lossy(&output.stderr);
        assert!(note.contains("can be incomplete"), "{note}");
        assert!(note.contains(&guess), "{note}");
    }
    let idle = project.at("counter.hew", "idle", 0);
    let calls = project.text(&["query", "calls", &idle]);
    assert!(
        calls.contains("none that the compiler can confirm"),
        "{calls}"
    );
}

#[test]
fn calls_that_go_through_a_trait_or_a_value_are_not_denied() {
    let project = counter_project();
    // `shown` reaches this method through its trait.
    let method = project.json(&["query", "calls", &project.at("counter.hew", "show", 1)]);
    assert_eq!(method["function"]["name"], "Reading.show");
    assert!(caller_names(&method).is_empty());
    assert_eq!(
        places(&method["unresolved"]),
        [project.at("counter.hew", "show()", 0)]
    );
    // `double` is handed to `map`, which calls it.
    let double = project.json(&["query", "calls", &project.at("counter.hew", "double", 0)]);
    assert_eq!(
        places(&double["unresolved"]),
        [project.at("uses.hew", "double)", 0)]
    );
}

#[test]
fn an_own_method_that_an_impl_uses_can_be_called_through_the_trait() {
    let project = Project::new();
    project.write(
        "item.hew",
        "pub trait Read { fn read(self) -> i64; }\n\
         pub trait Seek { fn read(self) -> i64; fn seek(self) -> i64; }\n\
         pub type Item { v: i64; }\n\
         impl Item { pub fn read(self) -> i64 { self.v } }\n\
         impl Read for Item {}\n\
         pub fn both<T: Read>(t: T) -> i64 { t.read() }\n\
         pub fn other<T: Seek>(t: T) -> i64 { t.read() }\n",
    );
    let calls = project.json(&["query", "calls", &project.at("item.hew", "read", 2)]);
    assert!(caller_names(&calls).is_empty());
    assert_eq!(
        places(&calls["unresolved"]),
        [project.at("item.hew", "read", 3)]
    );
}

#[test]
fn answers_leave_out_what_only_shares_the_name() {
    let project = Project::new();
    project.write(
        "bag.hew",
        "pub type Bag { items: Vec<i64>; }\n\
         impl Bag { pub fn len(self) -> i64 { self.items.len() } }\n\
         pub fn by() -> i64 { 1 }\n\
         pub fn free(by: i64) -> i64 { by }\n\
         pub fn size(bag: Bag) -> i64 { let len = bag.len(); len + \"ab\".len() }\n",
    );
    let calls = project.json(&["query", "calls", &project.at("bag.hew", "len", 0)]);
    assert_eq!(caller_names(&calls), ["size"]);
    assert_eq!(calls["unresolved"], json!([]), "{calls}");
    let by = project.at("bag.hew", "by", 0);
    let refs = project.json(&["query", "refs", &by]);
    assert_eq!(places(&refs["references"]), [by.as_str()]);
    assert_eq!(refs["unresolved"], json!([]), "{refs}");
}

#[test]
fn uses_under_an_import_alias_are_found() {
    let project = Project::new();
    project.write(
        "sums.hew",
        "pub fn total(a: i64) -> i64 { a }\npub type Pair { x: i64; }\n",
    );
    project.write(
        "aliased.hew",
        "import app.sums.{total as sum, Pair as Two};\n\
         fn add() -> i64 { let two = Two { x: 1 }; sum(two.x) }\n",
    );
    let uses = [
        project.at("aliased.hew", "total", 0),
        project.at("aliased.hew", "sum,", 0),
        project.at("aliased.hew", "sum(", 0),
        project.at("sums.hew", "total", 0),
    ];
    for cursor in &uses {
        let refs = project.json(&["query", "refs", cursor]);
        assert_eq!(places(&refs["references"]), uses, "{refs}");
        let calls = project.json(&["query", "calls", cursor]);
        assert_eq!(caller_names(&calls), ["add"], "{calls}");
    }
    let refs = project.json(&["query", "refs", &project.at("sums.hew", "Pair", 0)]);
    assert_eq!(places(&refs["references"]).len(), 4, "{refs}");
}

#[test]
fn a_builtin_call_is_not_a_use_of_its_namesake() {
    let project = Project::new();
    project.write(
        "nap.hew",
        "actor Cat { receive fn sleep() -> i64 { 1 } }\n\
         fn rest() { sleep(1ms); }\n\
         fn wake() { let c = spawn Cat; let _ = c.sleep(); }\n",
    );
    let handler = project.at("nap.hew", "sleep", 0);
    let calls = project.json(&["query", "calls", &handler]);
    assert_eq!(caller_names(&calls), ["wake"], "{calls}");
    let builtin = project.at("nap.hew", "sleep", 1);
    let refs = project.json(&["query", "refs", &builtin]);
    assert_eq!(places(&refs["references"]), [builtin.as_str()], "{refs}");

    project.write(
        "round.hew",
        "pub enum Shape { Circle { radius: i64; } Dot; }\n\
         fn radius() -> i64 { 3 }\n\
         fn size(s: Shape) -> i64 { match s { .Circle { radius: r } => r, .Dot => radius() } }\n",
    );
    let refs = project.json(&["query", "refs", &project.at("round.hew", "radius", 1)]);
    let expected = [1, 3].map(|n| project.at("round.hew", "radius", n));
    assert_eq!(places(&refs["references"]), expected, "{refs}");
}

#[test]
fn a_supervisor_parameter_can_be_filled_through_wiring() {
    let project = Project::new();
    project.write(
        "pools.hew",
        "actor Base { receive fn a() -> i64 { 1 } }\n\
         supervisor Inner(peer: Base) { strategy: one_for_one; child k: Base; }\n\
         supervisor Outer { strategy: one_for_one; child b: Base; \
         child i: Inner wired_to: { peer: b }; }\n",
    );
    let refs = project.json(&["query", "refs", &project.at("pools.hew", "peer", 0)]);
    assert_eq!(
        places(&refs["unresolved"]),
        [project.at("pools.hew", "peer", 1)],
        "{refs}"
    );
}

#[test]
fn names_that_are_keywords_elsewhere_are_found() {
    let project = Project::new();
    project.write(
        "gate.hew",
        "actor Gate { receive fn entry(state: i64) -> i64 { state } }\n\
         fn pass() { let g = spawn Gate; let _ = g.entry(state: 1); }\n",
    );
    let calls = project.json(&["query", "calls", &project.at("gate.hew", "entry", 0)]);
    assert_eq!(caller_names(&calls), ["pass"], "{calls}");
    let refs = project.json(&["query", "refs", &project.at("gate.hew", "state", 0)]);
    assert_eq!(places(&refs["references"]).len(), 3, "{refs}");
}

#[test]
fn definition_hover_and_calls_follow_a_qualified_call() {
    let project = Project::new();
    let cursor = project.at("main.hew", "area", 0);
    let declared = project.at("shapes.hew", "area", 1);
    assert!(project
        .text(&["query", "def", &cursor])
        .starts_with(&declared));
    assert!(project
        .text(&["query", "hover", &declared])
        .contains("The area of a square."));

    let calls = project.json(&["query", "calls", &cursor]);
    let names = |side: &str| -> Vec<String> {
        calls["function"][side]
            .as_array()
            .unwrap_or_else(|| panic!("{calls}"))
            .iter()
            .map(|peer| peer["name"].as_str().unwrap().to_string())
            .collect()
    };
    assert_eq!(names("callers"), ["report", "Box.size"]);
    assert!(names("callees").is_empty());
}

#[test]
fn symbols_are_found_by_name_and_listed_by_file() {
    let project = Project::new();
    let named = project.text(&["query", "symbols", "--name", "SIZ"]);
    assert_eq!(
        named,
        format!("method Box.size  {}\n", project.at("shapes.hew", "size", 0))
    );
    let outline = project.text(&["query", "symbols", "shapes.hew"]);
    assert!(outline.contains("function area"), "{outline}");
    assert!(!outline.contains("main.hew"), "{outline}");
}

#[test]
fn a_position_that_is_not_there_is_a_usage_error() {
    let project = Project::new();
    for position in ["main.hew", "main.hew:99:1", "main.hew:1:99"] {
        let output = project.run(&["query", "def", position]);
        assert_eq!(output.status.code(), Some(2), "{position}");
        assert!(String::from_utf8_lossy(&output.stderr).contains("E_USAGE"));
    }
}

#[test]
fn explain_covers_codes_lints_keywords_and_the_library() {
    let project = Project::new();
    for (topic, kind) in [
        ("E_USAGE", "error"),
        ("dead_code", "lint"),
        ("select", "keyword"),
        ("std.encoding.json", "module"),
        ("Vec.push", "method"),
    ] {
        let answer = project.json(&["explain", topic]);
        assert_eq!(answer["schema"], "hew.explain/1");
        assert_eq!(answer["kind"], kind, "{topic}: {answer}");
    }
    let several = project.text(&["explain", "parse"]);
    assert!(several.contains("std.encoding.value.parse"), "{several}");
    let found = project.text(&["explain", "--search", "semantic version"]);
    assert!(found.contains("std.text.semver"), "{found}");

    let missing = project.run(&["explain", "Vec.psuh"]);
    assert_eq!(missing.status.code(), Some(2));
    assert!(String::from_utf8_lossy(&missing.stderr).contains("Vec.push"));
}

#[test]
fn agent_context_describes_the_package() {
    let project = Project::new();
    let context: Value = serde_json::from_str(&project.text(&["agent", "context"])).unwrap();
    assert_eq!(context["schema"], "hew.context/1");
    assert_eq!(context["packages"][0]["name"], "app");
    let files: Vec<&str> = context["packages"][0]["files"]
        .as_array()
        .unwrap()
        .iter()
        .map(|file| file["path"].as_str().unwrap())
        .collect();
    assert_eq!(files, ["main.hew", "shapes.hew"]);
}

#[test]
fn agent_init_keeps_the_rest_of_the_file() {
    let project = Project::new();
    project.write("AGENTS.md", "# House rules\n\nBe kind.\n");
    assert_eq!(
        project.run(&["agent", "init", "--check"]).status.code(),
        Some(1)
    );
    project.text(&["agent", "init"]);
    let first = std::fs::read_to_string(project.path("AGENTS.md")).unwrap();
    assert!(first.starts_with("# House rules\n\nBe kind.\n"), "{first}");
    assert!(first.contains("hew agent"), "{first}");
    project.text(&["agent", "init", "--check"]);
    project.text(&["agent", "init"]);
    assert_eq!(
        std::fs::read_to_string(project.path("AGENTS.md")).unwrap(),
        first
    );
}

#[test]
fn new_projects_have_no_agent_instructions() {
    let project = Project::new();
    project.text(&["new", "fresh"]);
    assert!(project.path("fresh/hew.toml").exists());
    assert!(!project.path("fresh/AGENTS.md").exists());
}

#[test]
fn mcp_serves_commands_as_tools() {
    require_codegen();
    let project = Project::new();
    project.write("broken.hew", "fn main() {\n    println(nope);\n}\n");
    let replies = project.mcp(&[
        json!({"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {
            "protocolVersion": "2025-06-18", "capabilities": {},
            "clientInfo": {"name": "test", "version": "1"}}}),
        json!({"jsonrpc": "2.0", "method": "notifications/initialized"}),
        json!({"jsonrpc": "2.0", "id": 2, "method": "tools/list"}),
        json!({"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {
            "name": "check", "arguments": {"input": "broken.hew"}}}),
        json!({"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {
            "name": "run", "arguments": {}}}),
        json!({"jsonrpc": "2.0", "id": 5, "method": "no/such"}),
    ]);
    assert_eq!(
        reply(&replies, 1)["result"]["protocolVersion"],
        "2025-06-18"
    );
    let tools: Vec<&str> = reply(&replies, 2)["result"]["tools"]
        .as_array()
        .unwrap()
        .iter()
        .map(|tool| tool["name"].as_str().unwrap())
        .collect();
    for expected in ["check", "run", "explain", "query_refs", "agent_context"] {
        assert!(tools.contains(&expected), "{expected} missing: {tools:?}");
    }
    for needs_a_person in ["login", "pkg_login", "pkg_publish", "lsp", "observe"] {
        assert!(!tools.contains(&needs_a_person), "{needs_a_person}");
    }
    let checked = &reply(&replies, 3)["result"];
    assert_eq!(checked["isError"], true, "{checked}");
    assert!(checked["content"][0]["text"]
        .as_str()
        .unwrap()
        .contains("nope"));
    let ran = &reply(&replies, 4)["result"];
    assert_eq!(ran["isError"], false, "{ran}");
    assert!(ran["content"][0]["text"].as_str().unwrap().contains("4\n9"));
    assert_eq!(reply(&replies, 5)["error"]["code"], -32601);
}

#[test]
fn mcp_refuses_a_second_call_with_an_id_in_use_and_still_ends() {
    require_codegen();
    let project = Project::new();
    project.write("wait.hew", "fn main() {\n    sleep(10m);\n}\n");
    let mut child = project
        .command(&["agent", "mcp"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let mut input = child.stdin.take().unwrap();
    let call = json!({"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {
        "name": "run", "arguments": {"input": "wait.hew"}}});
    writeln!(input, "{call}\n{call}").unwrap();
    let mut output = BufReader::new(child.stdout.take().unwrap()).lines();
    let refused: Value = serde_json::from_str(&output.next().unwrap().unwrap()).unwrap();
    assert_eq!(refused["error"]["code"], -32600, "{refused}");
    drop(input);
    assert!(child.wait().unwrap().success());
    assert!(output.next().is_none(), "a cancelled call was answered");
}

#[test]
fn compiler_method_documentation_follows_the_checked_receiver() {
    let project = Project::new();
    project.write(
        "main.hew",
        "fn main() { let m: HashMap<string, i64> = HashMap.new(); println(m.is_empty()); }",
    );
    let cursor = project.at("main.hew", "is_empty", 0);
    let hover = project.text(&["query", "hover", &cursor]);
    let page = project.text(&["explain", "HashMap.is_empty"]);
    let builtins = support::repo_root().join("std/builtins.hew");
    project.text(&["doc", "--format", "markdown", builtins.to_str().unwrap()]);
    let reference = std::fs::read_to_string(project.path("doc/builtins.md")).unwrap();
    let description = hew_types::check::compiler_methods()
        .into_iter()
        .find(|(ty, _)| ty.named_builtin() == Some(hew_types::BuiltinType::HashMap))
        .unwrap()
        .1
        .into_iter()
        .find(|(name, _)| name == "is_empty")
        .unwrap()
        .1
        .doc_comment
        .unwrap();
    assert!(!description.is_empty());
    for signature in [
        "downgrade(self) -> Weak<T>",
        "upgrade(self) -> Option<Rc<T>>",
        "step_by(self, step: T) -> Range<T>",
        "try_to_i32(self) -> Option<i32>",
        "wrapping_as_i8(self) -> i8",
        "saturating_as_i8(self) -> i8",
    ] {
        assert!(reference.contains(signature), "{signature}");
    }
    for text in [page, hover, reference] {
        assert!(text.contains("is_empty(self) -> bool"));
        assert!(text.contains(&description));
    }
}
