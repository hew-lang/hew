//! Suspending operations share one shape: every ask converges on a single
//! release, and result materialization and handle release are module-level
//! thunks emitted once per type rather than expanded at each site.

use super::*;

const TWO_ASKS: &str = r"
actor Counter {
    var seen: i64 = 0;
    receive fn next() -> i64 {
        seen = seen + 1;
        seen
    }
}

fn main() {
    let c = spawn Counter;
    let first = match c.next() {
        .Ok(value) => value,
        .Err(_) => 0,
    };
    let second = match c.next() {
        .Ok(value) => value,
        .Err(_) => 0,
    };
    println(first + second);
    sleep(1ms);
    stop(c);
    stopped(c);
}
";

fn ir_of(source: &str) -> String {
    let physical = physical(source);
    let ctx = Context::create();
    let module = llvm(&ctx, &physical);
    module.verify().unwrap();
    module.print_to_string().to_string()
}

#[test]
fn a_refused_string_result_drains_without_a_child_suspension() {
    let ir = ir_of(
        r#"actor Probe {
        receive fn ready() -> i64 { 1 }
    }

    fn main() {
        let probe = spawn Probe;
        let _ = probe.ready();
        let text = "ready";
        println(text[1..4]);
    }"#,
    );
    let ramp = function(&ir, "@\"__hew_main_body$resume\"(");
    assert!(ramp.contains("@hew_budget_publish_value("));
    assert!(ramp.contains("call void @__hew_release_displaced("));
    assert!(function(&ir, "@__hew_release_displaced(").contains("@hew_release_sync("));
    assert!(!ramp.contains("@__hew_release_handle_cursor("));
}

#[test]
fn ordinary_displaced_collection_and_rc_updates_drain_without_a_child_suspension() {
    let ir = ir_of(
        r#"actor Probe {
        receive fn ready() -> i64 { 1 }
    }

    fn main() {
        let probe = spawn Probe;
        let _ = probe.ready();
        var items: Vec<string> = ["a", "b"];
        items.set(0, "c");
        var table: HashMap<string, string> = HashMap.new();
        table.insert("k", "v1");
        table.insert("k", "v2");
        let _removed = table.remove("k");
        var names: HashSet<string> = HashSet.new();
        let _ = names.insert("x");
        let _ = names.insert("x");
        let _ = names.remove("x");
        let shared = Rc.new("s1");
        shared.set("s2");
        println(items[0]);
    }"#,
    );
    let ramp = function(&ir, "@\"__hew_main_body$resume\"(");
    assert!(ramp.contains("call void @__hew_release_displaced("));
    assert!(function(&ir, "@__hew_release_displaced(").contains("@hew_release_sync("));
    assert!(!ramp.contains("@__hew_release_handle_cursor("));
}

#[test]
fn resource_displaced_update_keeps_the_cursor_release_path() {
    let ir = ir_of(
        r#"#[resource]
    type Ticket {
        id: i64;
    }

    impl Ticket {
        fn close(consume self) {
            println(self.id);
        }
    }

    actor Probe {
        receive fn ready() -> i64 { 1 }
    }

    fn main() {
        let probe = spawn Probe;
        let _ = probe.ready();
        var items: Vec<Ticket> = Vec.new();
        items.push(Ticket { id: 1 });
        items.set(0, Ticket { id: 2 });
    }"#,
    );
    let ramp = function(&ir, "@\"__hew_main_body$resume\"(");
    assert!(ramp.contains("@__hew_release_handle_cursor("));
}

#[test]
fn bulk_clear_in_a_resumable_caller_keeps_the_cursor_release_path() {
    let ir = ir_of(
        r#"actor Probe {
        receive fn ready() -> i64 { 1 }
    }

    fn main() {
        let probe = spawn Probe;
        let _ = probe.ready();
        var items: Vec<string> = ["a", "b"];
        items.clear();
        var table: HashMap<string, string> = HashMap.new();
        table.insert("k", "v");
        table.clear();
        var names: HashSet<string> = HashSet.new();
        let _ = names.insert("x");
        names.clear();
    }"#,
    );
    let ramp = function(&ir, "@\"__hew_main_body$resume\"(");
    assert_eq!(
        ramp.matches("@__hew_release_handle_cursor(").count(),
        3,
        "Vec.clear, HashMap.clear, and HashSet.clear keep quantum-split cursor draining"
    );
}

#[test]
fn value_layout_sets_direct_drop_flag_only_for_ordinary_types() {
    let ir = ir_of(
        r#"#[resource]
    type Ticket {
        id: i64;
    }

    impl Ticket {
        fn close(consume self) {
            println(self.id);
        }
    }

    fn main() {
        var names: Vec<string> = ["a"];
        names.set(0, "b");
        var tickets: Vec<Ticket> = Vec.new();
        tickets.push(Ticket { id: 1 });
        tickets.set(0, Ticket { id: 2 });
    }"#,
    );
    // `HewValueLayout` fields 2 and 3 are `ownership_kind` and `release_flags`.
    // String descriptor (`ownership_kind = String`) must carry `release_flags = 1`
    // (`DIRECT_DROP`), while the `#[resource]` `Ticket` descriptor
    // (`ownership_kind = LayoutManaged`) must carry `release_flags = 0`.
    let vec_descriptors: Vec<&str> = ir
        .lines()
        .filter(|line| line.contains("@__hew_vector_element_layout_") && line.contains(" = "))
        .collect();
    let string_pair = format!(
        "i8 {}, i8 {},",
        hew_cabi::vec::HewTypeOwnershipKind::String as u8,
        hew_cabi::value::HewValueLayout::DIRECT_DROP
    );
    let resource_pair = format!(
        "i8 {}, i8 0,",
        hew_cabi::vec::HewTypeOwnershipKind::LayoutManaged as u8
    );
    assert!(
        vec_descriptors
            .iter()
            .any(|line| line.contains(&string_pair)),
        "expected string vector layout with `{string_pair}` in:\n{}",
        vec_descriptors.join("\n")
    );
    assert!(
        vec_descriptors
            .iter()
            .any(|line| line.contains(&resource_pair)),
        "expected resource vector layout with `{resource_pair}` in:\n{}",
        vec_descriptors.join("\n")
    );
}

/// The text of the one function whose definition names `symbol`.
fn function<'a>(ir: &'a str, symbol: &str) -> &'a str {
    let start = ir
        .lines()
        .scan(0, |offset, line| {
            let at = *offset;
            *offset += line.len() + 1;
            Some((at, line))
        })
        .find(|(_, line)| line.starts_with("define ") && line.contains(symbol))
        .map(|(at, _)| at)
        .unwrap_or_else(|| panic!("no definition of {symbol}"));
    let end = ir[start..].find("\n}\n").unwrap();
    &ir[start..start + end]
}

/// Two asks of one handler share one result thunk and one handle-release
/// thunk, and each ask site calls them instead of carrying the drain loop
/// and the `ActorError` switch.
#[test]
fn asks_of_one_handler_share_result_and_release_thunks() {
    let ir = ir_of(TWO_ASKS);
    let ramp = function(&ir, "@\"__hew_main_body$resume\"(");
    assert_eq!(
        ramp.matches("call void @__hew_ask_result_").count(),
        2,
        "each ask calls the result thunk once"
    );
    assert_eq!(
        ramp.matches("call ptr @__hew_release_handle_actor_call")
            .count(),
        2,
        "each ask drains its call through the shared thunk once"
    );
    for inline in ["ask.error.case", "release.operation.poll"] {
        assert!(!ramp.contains(inline), "{inline} is expanded at a site");
    }
    // The thunk bodies are emitted once, and only they poll the cleanup.
    assert_eq!(
        ir.matches("define internal void @__hew_ask_result_")
            .count(),
        1
    );
    assert_eq!(
        ir.matches("define internal ptr @__hew_release_handle_actor_call(")
            .count(),
        1
    );
    assert_eq!(
        ir.lines()
            .filter(|line| line.starts_with("@__hew_ask_error_tags_"))
            .count(),
        1,
        "the ActorError tags live in one constant table"
    );
    assert!(
        function(&ir, "@__hew_release_handle_actor_call(").contains("@hew_actor_call_cleanup_poll"),
        "the drain lives in the thunk"
    );
}

/// Every ask has exactly one release block: its completed, cancelled, cycle
/// and failed exits converge there, so one suspension drains the call.
#[test]
fn every_ask_converges_its_exits_on_one_release() {
    let ir = ir_of(TWO_ASKS);
    let ramp = function(&ir, "@\"__hew_main_body$resume\"(");
    let releases = ramp
        .lines()
        .filter(|line| line.starts_with("ask.release") && !line.contains(".from."))
        .count();
    assert_eq!(releases, 2, "one release per ask site");
}
