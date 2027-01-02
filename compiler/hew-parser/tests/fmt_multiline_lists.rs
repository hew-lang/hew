use hew_parser::fmt::{fidelity, format_source};

fn assert_layout(source: &str) {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let formatted = format_source(source, &parsed.program);
    assert_eq!(formatted, source);
    fidelity::check(source, &formatted).expect("layout preserves tokens and comments");
    let reparsed = hew_parser::parse(&formatted);
    assert_eq!(format_source(&formatted, &reparsed.program), formatted);
}

#[test]
fn multiline_record_arrays_keep_one_item_per_line() {
    assert_layout(
        "fn main() {\n    let invalid = [\n        restart.Backoff { initial: 0ns, maximum: 1s },\n        restart.Backoff { initial: 0ns - 1ns, maximum: 1s },\n        restart.Backoff { initial: 2s, maximum: 1s },\n    ];\n}\n",
    );
}

#[test]
fn compact_lists_stay_compact() {
    assert_layout("fn main() {\n    let values = [1, 2, 3];\n    println(values.len());\n}\n");
}

#[test]
fn empty_braces_close_against_their_opener() {
    assert_layout(
        "type Empty {\n}\n\ntype P {\n    x: i64;\n}\n\nenum Step {\n    Moved { by: i64; }\n}\n\nfn main() {\n    let e = Empty {};\n    let Empty {} = e;\n    let step = Step.Moved { by: 1 };\n    match step {\n        .Moved {} => println(0),\n    }\n    let kept = Empty { /* none yet */ };\n    let p = P { x: 1 /* the only field */ };\n    println(p.x);\n}\n",
    );
}

#[test]
fn type_arguments_do_not_join_a_multiline_list() {
    assert_layout(
        "fn main() {\n    g(\n        first,\n        make<A, B>(x),\n    );\n    let a = [\n        make<A, B>(x),\n        y,\n    ];\n    let p = P {\n        a: make<A, B>(x),\n        b: x as Map<K, V>,\n    };\n    g(\n        a < b,\n        c > d,\n    );\n}\n",
    );
}
