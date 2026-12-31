//! `/api/actors` says what each actor's turn is doing. The program prints the
//! same document from inside a handler, which keeps its caller waiting, until
//! the test has read a state it expects. The handler prints each time it
//! resumes from a call, after another turn has run on its worker.

use crate::support;

use std::io::{BufRead, BufReader};
use std::process::{Command, Stdio};

use serde_json::Value;
use support::{describe_output, hew_command, require_codegen, tempdir};

const SOURCE: &str = r#"
extern "C" {
    fn hew_debug_dump_actors() -> *const u8;
    fn puts(text: *const u8) -> i32;
}

actor Sleeper {
    receive fn nap() {
        sleep(1h);
    }
}

actor Pinger {
    receive fn ping() -> i64 {
        1
    }
}

actor Db {
    let pinger: Pinger;
    receive fn query(_id: i64) -> i64 {
        loop {
            // The turn parks for the reply, and the pinger's turn runs on
            // the same worker before this one resumes to print.
            let _ = pinger.ping();
            unsafe { puts(hew_debug_dump_actors()) };
            sleep(1ms);
        }
    }
}

actor Api {
    let db: Db;
    receive fn get(id: i64) -> i64 {
        match db.query(id) {
            .Ok(value) => value,
            .Err(_) => -1,
        }
    }
}

fn main() {
    let sleeper = spawn Sleeper;
    let _ = mailbox(sleeper).nap();
    let db = spawn Db { pinger: spawn Pinger };
    let api = spawn Api { db: db };
    let _ = api.get(7);
}
"#;

fn actor<'a>(actors: &'a [Value], name: &str) -> &'a Value {
    actors
        .iter()
        .find(|actor| actor["actor_type"] == name)
        .unwrap_or_else(|| panic!("no {name} in {actors:?}"))
}

#[test]
fn actors_report_their_handler_wait_and_the_actor_waited_for() {
    require_codegen();
    let dir = tempdir();
    let source = dir.path().join("activity.hew");
    std::fs::write(&source, SOURCE).unwrap();
    let binary = hew_testutil::compiled_binary_path(dir.path(), "activity");
    let built = hew_command()
        .arg("build")
        .arg(&source)
        .arg("-o")
        .arg(&binary)
        .output()
        .expect("invoke hew build");
    assert!(built.status.success(), "{}", describe_output(&built));

    let mut program = Command::new(&binary)
        .env("HEW_PROF_OUTPUT", "flat")
        .env("HEW_WORKERS", "1")
        .env_remove("HEW_PPROF")
        .current_dir(dir.path())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .expect("start the program");
    let actors = BufReader::new(program.stdout.take().unwrap())
        .lines()
        .map(|line| serde_json::from_str::<Vec<Value>>(&line.unwrap()).expect("actor document"))
        // `Db` starts its query before `Api` has parked to wait for the answer.
        .find(|actors| {
            ["Api", "Sleeper"].iter().all(|name| {
                actors.iter().any(|actor| {
                    actor["actor_type"] == *name && actor["activity"]["kind"] == "waiting"
                })
            })
        });
    program.kill().expect("stop the program");
    program.wait().expect("reap the program");
    let actors = actors.expect("the program ended before both callers waited");

    let db = actor(&actors, "Db");
    assert_eq!(db["state"], "running");
    assert_eq!(db["activity"]["kind"], "running");
    assert_eq!(db["activity"]["handler"], "Db.query");
    assert_eq!(db["activity"]["wait"], Value::Null);
    assert_eq!(db["activity"]["waiting_for"], serde_json::json!([]));

    let api = actor(&actors, "Api");
    assert_eq!(api["state"], "suspended");
    assert_eq!(api["activity"]["kind"], "waiting");
    assert_eq!(api["activity"]["handler"], "Api.get");
    assert_eq!(api["activity"]["wait"], "reply");
    assert_eq!(
        api["activity"]["waiting_for"],
        serde_json::json!([db["origin"]["identity"]])
    );

    let sleeper = actor(&actors, "Sleeper");
    assert_eq!(sleeper["state"], "suspended");
    assert_eq!(sleeper["activity"]["handler"], "Sleeper.nap");
    assert_eq!(sleeper["activity"]["waiting_for"], serde_json::json!([]));
    let number = |value: &Value| value.as_str().unwrap().parse::<u64>().unwrap();
    let left = number(&sleeper["activity"]["wakes_in_ns"]);
    assert!(left <= 3_600_000_000_000, "{left}");
    for actor in [db, api, sleeper] {
        number(&actor["activity"]["elapsed_ns"]);
    }
}
