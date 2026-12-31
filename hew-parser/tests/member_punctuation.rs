use hew_parser::{fmt::format_source, parse, ParseDiagnosticKind, Severity};

const CURRENT: &str = r#"
#[wire] type Packet { label: string @1; count: i64 @2; reserved @4, @5; }
type Point { x: i64; y: i64; }
impl Point { fn total(point: Point) -> i64 { point.x + point.y } }
enum Reply { Ready; Value { label: string; count: i64; } Failed(string); }
actor Counter {
    var count: i64 = 0;
    let label: string = "counter";
    mailbox { capacity: 64; overflow: drop_new; }
    receive fn bump() { count += 1; }
}
machine Flow {
    events { Start; Data { bytes: bytes; code: i64; } }
    emits { Start; Data; }
    state Idle;
    state Busy { count: i64; entry { let n = 1; } exit { let n = 2; } }
    on Start: Idle => Busy { count: 1 }
    on Data { payload }: Busy => Idle;
    default { state }
}
actor Worker { receive fn work() {} }
supervisor App {
    strategy: one_for_one;
    intensity: 5 within 60s;
    child worker: Worker restart: permanent stop: 5s;
}
fn main() {
    let point = Point { x: 1, y: 2 };
    match Reply.Ready {
        .Ready => { println("ready"); },
        .Failed(reason) => println(reason),
        _ => println("other"),
    }
}
"#;

#[test]
fn declaration_members_and_arms_round_trip() {
    let parsed = parse(CURRENT);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let formatted = format_source(CURRENT, &parsed.program);
    let reparsed = parse(&formatted);
    assert!(
        reparsed.errors.is_empty(),
        "{:?}\n{formatted}",
        reparsed.errors
    );
    assert_eq!(format_source(&formatted, &reparsed.program), formatted);
    assert!(formatted.contains("count: i64 = 0;"));
    assert!(formatted.contains(".Ready => {"));
    assert!(!formatted.contains("},\n"));
}

#[test]
fn retired_marks_report_recoverable_kinds_at_exact_sites() {
    let cases = [
        (
            "type P { x: i64, }",
            ",",
            ParseDiagnosticKind::MemberTerminator,
        ),
        (
            "type P { x: i64 }",
            "",
            ParseDiagnosticKind::MemberTerminator,
        ),
        (
            "enum E { Value { x: i64; }, }",
            ",",
            ParseDiagnosticKind::SeparatorAfterBody,
        ),
        (
            "actor A { name: string; }",
            "name",
            ParseDiagnosticKind::ActorFieldBinding,
        ),
        (
            "fn main() { let p = P { x: 1; y: 2 }; }",
            ";",
            ParseDiagnosticKind::ListSeparator,
        ),
        (
            "fn main() { match 1 { 1 => { 2 }; _ => 3, } }",
            ";",
            ParseDiagnosticKind::SeparatorAfterBody,
        ),
    ];
    for (source, mark, kind) in cases {
        let parsed = parse(source);
        let error = parsed
            .errors
            .iter()
            .find(|error| error.kind == kind)
            .unwrap_or_else(|| panic!("{source}: {:?}", parsed.errors));
        assert_eq!(error.severity, Severity::Error);
        assert!(error.hint.is_some());
        if !mark.is_empty() {
            assert_eq!(
                &source[error.span.clone()],
                if kind == ParseDiagnosticKind::ActorFieldBinding {
                    ""
                } else {
                    mark
                }
            );
        }
    }
}

#[test]
fn mailbox_preserves_written_bounds_and_policy() {
    for clause in [
        "",
        "mailbox unbounded;",
        "mailbox 256;",
        "mailbox { capacity: 256; }",
        "mailbox burst + 1;",
        "mailbox { capacity: queue; waiters: burst * 2; }",
        "mailbox { capacity: 256; waiters: 32; }",
        "mailbox { capacity: 256; waiters: 32; overflow: block; }",
        "mailbox { capacity: 1; waiters: 0; overflow: coalesce(id); fallback: fail; }",
        "mailbox { capacity: 2147483647; waiters: 2147483647; }",
    ] {
        let source = format!("actor A {{ {clause} receive fn run(id: i64) {{ let unbounded = id; let waiters = unbounded; }} }}");
        let parsed = parse(&source);
        assert!(parsed.errors.is_empty(), "{clause}: {:?}", parsed.errors);
        for word in ["waiters", "unbounded"] {
            let markers = parsed
                .contextual_keyword_starts
                .iter()
                .filter(|start| source[**start..].starts_with(word))
                .count();
            assert_eq!(
                markers,
                usize::from(clause.contains(word)),
                "{word} in {clause}"
            );
        }
        let formatted = format_source(&source, &parsed.program);
        let written = formatted
            .lines()
            .find(|line| line.trim_start().starts_with("mailbox"));
        assert_eq!(written.map(str::trim).unwrap_or_default(), clause);
        let reparsed = parse(&formatted);
        assert!(reparsed.errors.is_empty(), "{:?}", reparsed.errors);
        assert_eq!(formatted, format_source(&formatted, &reparsed.program));
    }
}

#[test]
fn mailbox_rejects_duplicate_or_invalid_bounds() {
    for (clause, message) in [
        ("1; mailbox 2", "duplicate"),
        ("1; mailbox unbounded", "duplicate"),
        ("unbounded; mailbox 1", "duplicate"),
        ("", "capacity"),
        ("0", "capacity"),
        ("-1", "capacity"),
        ("2147483648", "capacity"),
        ("4294967296", "capacity"),
        ("1 waiters 0", "block"),
        ("unbounded overflow fail", "block"),
        ("1 overflow fail", "block"),
    ] {
        let parsed = parse(&format!("actor A {{ mailbox {clause}; }}"));
        assert!(
            parsed
                .errors
                .iter()
                .any(|err| err.severity == Severity::Error && err.message.contains(message)),
            "{clause}: {:?}",
            parsed.errors
        );
    }
}

#[test]
fn mailbox_fields_are_keyed_and_order_independent() {
    let source =
        "actor A { mailbox { fallback: fail; waiters: 0; overflow: coalesce(id); capacity: 2; } }";
    let parsed = parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    assert!(format_source(source, &parsed.program)
        .contains("mailbox { fallback: fail; waiters: 0; overflow: coalesce(id); capacity: 2; }"));
    for clause in [
        "{}",
        "{ capacity: 1; };",
        "{ capacity: 1 }",
        "{ capacity: 1; capacity: 2; }",
        "{ capacity: 1; waiters: 2; waiters: 1; }",
        "{ capacity: 1; overflow: fail; overflow: block; }",
        "{ capacity: 1; overflow: coalesce(id); fallback: fail; fallback: fail; }",
        "{ capacity: 1; waiters: -1; }",
        "{ capacity: 1; waiters: 2147483648; }",
        "{ capacity: 1; limit: 3; }",
        "{ capacity: 1; overflow: block; fallback: drop_new; }",
    ] {
        let parsed = parse(&format!("actor A {{ mailbox {clause} }}"));
        assert!(
            parsed
                .errors
                .iter()
                .any(|err| err.severity == Severity::Error),
            "{clause}"
        );
    }
}

#[test]
fn unknown_mailbox_policies_point_to_the_name() {
    for (clause, name) in [
        ("overflow: discard;", "discard"),
        ("overflow: coalesce(id); fallback: block;", "block"),
    ] {
        let source = format!("actor A {{ mailbox {{ capacity: 1; {clause} }} }}");
        let parsed = parse(&source);
        let [error] = parsed.errors.as_slice() else {
            panic!("{clause}: {:?}", parsed.errors);
        };
        assert_eq!(error.severity, Severity::Error);
        assert_eq!(&source[error.span.clone()], name);
    }
}

#[test]
fn mailbox_fidelity_keeps_comments_and_key_order() {
    let source =
        "actor Worker { mailbox {\n// no parking\nwaiters: 0;\ncapacity: size * 2; // burst\n} }";
    let parsed = parse(source);
    assert!(parsed.errors.is_empty());
    let first = hew_parser::fmt::format_checked(source, &parsed.program).unwrap();
    let second = hew_parser::fmt::format_checked(&first, &parse(&first).program).unwrap();
    assert_eq!(first, second);
}

/// A mistake in one member is one error, and the members after it still count.
#[test]
fn a_misplaced_member_part_is_one_error() {
    let declares_all = "receive fn work() {} } fn main() {}";
    for (source, message) in [
        (
            format!("actor A {{ mailbox {{ capacity: 3; capacity: 4; }} {declares_all}"),
            "duplicate mailbox field `capacity`",
        ),
        (
            format!("actor A {{ mailbox {{ size: 4; capacity: 3; }} {declares_all}"),
            "unknown mailbox field `size`",
        ),
        (
            "type P { a: i64 @1; b: i64; } fn main() {}".to_string(),
            "a field number belongs to a `#[wire]` type",
        ),
        (
            "type P { a: Option<i64> optional; b: i64; } fn main() {}".to_string(),
            "a field modifier belongs to a `#[wire]` type",
        ),
        (
            "#[note] import other; fn main() {}".to_string(),
            "unknown attribute `#[note]`",
        ),
        (
            "#[note] macro m { () => expr { 0 }  } fn main() {}".to_string(),
            "unknown attribute `#[note]`",
        ),
    ] {
        let parsed = parse(&source);
        assert_eq!(parsed.errors.len(), 1, "{source}\n{:#?}", parsed.errors);
        assert!(
            parsed.errors[0].message.contains(message),
            "{source}\n{:#?}",
            parsed.errors
        );
        assert!(parsed.program.items.len() >= 2, "{source}");
    }
}

#[test]
fn patterns_and_reads_of_unnamed_fields_round_trip() {
    let source = "type Span(i64, i64);\n\nfn main() {\n    var s = Span(1, 2);\n    let Span(a, _) = s;\n    match s {\n        Span(0, _) => println(a),\n        shapes.Span(b, 1..5) => println(b),\n    }\n    s.0 = s.1;\n}\n";
    assert_eq!(format_source(source, &parse(source).program), source);
}
