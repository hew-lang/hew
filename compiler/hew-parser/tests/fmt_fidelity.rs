//! Formatter fidelity for each place a comment can sit, and negative
//! controls proving the oracle rejects moved comments, reordered members and
//! changed programs.

use hew_parser::fmt::fidelity::{check, FidelityError};
use hew_parser::fmt::format_source;
use hew_parser::parse;

/// Format `source` and require a faithful, fixed-point reprint.
fn assert_faithful(source: &str) {
    let parsed = parse(source);
    assert!(
        parsed.errors.is_empty(),
        "fixture must parse: {:?}\n{source}",
        parsed.errors
    );
    let formatted = format_source(source, &parsed.program);
    if let Err(e) = check(source, &formatted) {
        panic!("{e}\n--- source ---\n{source}\n--- formatted ---\n{formatted}");
    }
    let again = format_source(&formatted, &parse(&formatted).program);
    assert_eq!(
        again, formatted,
        "formatting is not a fixed point for {source}"
    );
}

#[test]
fn machine_guards_keep_grouping_and_comments() {
    for guard in [
        "(a || b >= state.n) && b > 1",
        "((a || b >= state.n)) && b > 1",
        "(a /* choice */ || b >= state.n) && b > 1",
        "a || (b >= state.n && b > 1)",
    ] {
        let source = format!(
            "machine M {{ events {{ Go {{ a: bool; b: i64; }} }} state Off {{ n: i64; }} state On {{ n: i64; }} on Go {{ a, b }}: Off => On when {guard} {{ n: b }} default {{ state }} }}\n"
        );
        assert_faithful(&source);
    }
    // `when` also remains a valid contextual function name.
    assert_faithful(
        "fn when(a: bool) -> bool { a }\nfn main() { let x = when((true || false) && true); }\n",
    );
}

#[test]
fn if_chains_and_constant_groups_keep_comments_and_spacing() {
    let source = "fn band(range: f64) -> i64 {\n    if range > 480.0 { 2 } else if range < 150.0 { 0 } else { 1 }\n}\n\nconst A: f64 = 1.0;\nconst B: f64 = 2.0;\n// A comment.\nconst C: f64 = 3.0;\n\nconst D: f64 = 4.0;\n";
    assert_faithful(source);
    let formatted = format_source(source, &parse(source).program);
    assert!(
        formatted.contains("} else if range < 150.0 {\n        0\n    } else {\n        1\n    }"),
        "{formatted}"
    );
    assert!(formatted.contains("const A: f64 = 1.0;\nconst B: f64 = 2.0;\n// A comment.\nconst C: f64 = 3.0;\n\nconst D: f64 = 4.0;"), "{formatted}");
}

#[test]
fn raw_macro_line_endings_stay_verbatim() {
    for source in [
        "p!(\r)",
        "p!(\r\r\n)",
        "p!(/* keep\r\r\nthis */)",
        "fn main() { let s = r\"keep\r\r\nthis\"; }",
        "p!(\r)\r\n",
        "p!(/* keep\rthis */\r)",
        "p!(\r\n/// doc\r\n1)",
        "p!(r\"keep\rthis\"\r)",
        "fn main() { let s = stringify!(p!(\r)); }",
        "fn main() { let s = stringify!(m.stringify!(\r)); }",
        "macro p { (\r$x:expr) => expr {\r$x } }",
        "macro after { (\r$x:expr) => expr {\r$x } }",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn raw_macro_line_endings_are_program_content() {
    for (source, changed) in [
        ("p!(\r1)", "p!(\n2)\n"),
        ("p!(\r1)", "p!(\n1)\n"),
        ("p!(\r\r\n1)", "p!(\n1)\n"),
        (
            "fn main() { let s = r\"keep\r\r\nthis\"; }",
            "fn main() { let s = r\"keep\nthis\"; }",
        ),
        ("p!(r\"keep\rthis\"\r)", "p!(r\"keep\nthis\"\n)\n"),
        ("p!(/* keep\rthis */\r)", "p!(/* keep\nthis */\n)\n"),
        ("p!(\r/* before */1)", "p!(\n1/* before */)\n"),
    ] {
        assert!(check(source, changed).is_err(), "{source:?} -> {changed:?}");
    }
}

#[test]
fn doc_comment_carriage_returns_round_trip() {
    for source in [
        "//!\r",
        "//! text\r\n",
        "//! text\r\r\n",
        "/// text\r\nfn main() {}\r\n",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn explicit_discards_keep_their_spelling() {
    assert_faithful("fn main() {\n    let s = \"hello\";\n    _ = s;\n    let _ = s;\n}\n");
    assert_faithful("fn main() { let values = gen { _ = 1; yield 2; }; }\n");
    assert_faithful("fn main() { _ /* discard */ = 1; let /* binding */ _ = 2; }\n");
}

#[test]
fn issue_repro_keeps_comment_in_main_and_hook_before_handler() {
    assert_faithful(
        "actor W {\n    var n: i64;\n    #[on(start)]\n    fn started() {\n        println(\"s\");\n    }\n    receive fn boom() {\n        panic(\"x\");\n    }\n}\n\nfn main() {\n    let w = spawn W { n: 1 };\n    // note about the next line\n    let _ = w.boom();\n}\n",
    );
}

// Keep the original comments, including adjacent and trailing comments, in
// every seed so inserting another comment also exercises their ordering.
const COMMENT_SEEDS: &[&str] = &[
    "#[wire]\nenum Kind { Plain @ /* tag */ 1; }\n",
    "machine M { state Outer { initial /* child */ state Inner; } }\n",
    r"fn f(a: i64, b: i64) -> i64 {
    a + b
}

fn main() {
    let x = f(
        1, // first
        // before second
        2,
    );
    println(x);
}
",
    r"fn main() {
    let xs = [
        1, // one
        // two next
        2,
    ];
    println(xs.len());
}
",
    r"type P {
    x: i64;
    y: i64;
}

fn main() {
    let p = P {
        x: 1, // the x
        // the y
        y: 2,
    };
    println(p.x);
}
",
    r#"fn main() {
    let v = 3;
    match v {
        // zero case
        0 => println("zero"), // trailing zero
        // other
        _ => {
            // inside arm
            println("other");
        }
    }
}
"#,
    r"fn main() {
    let a = 1;
    println(a);
    // dangling before close
}

// between items

fn other() {
    // only a comment
}
",
    r"fn main() {
    let a = 1
        // continued
        + 2;
    println(a);
}
",
    r#"fn main() {
    let a = 1;
    if a > 0 {
        println("pos");
    // about the else
    } else {
        // negative
        println("neg");
    }
}
"#,
    r"fn f(
    a: i64, // first param
    // second param
    b: i64,
) -> i64 {
    a + b
}

fn main() {
    println(f(1, 2));
}
",
    r#"enum Colour {
    // warm
    Red; // hot
    // cool
    Blue;
    // trailing inside
}

fn main() {
    let c = Colour.Red;
    match c {
        .Red => println("r"),
        .Blue => println("b"),
    }
}
"#,
    r#"actor W {
    var n: i64; // count
    // hook next
    #[on(start)]
    // between attr and fn
    fn started() {
        println("s");
    }
    // handler
    receive fn boom() {
        panic("x");
    }
    // end of actor
}

fn main() {
    let w = spawn W { n: 1 };
    // note about the next line
    let _ = w.boom();
}
"#,
    r"fn main() {
    let xs = [1, 2, 3];
    let n = xs
        // count them
        .len();
    println(n);
}
",
    r"fn main() {
    let f = |x: i64| {
        // inside lambda
        x + 1
    };
    println(f(1));
}
",
    r#"trait Shape {
    // area first
    fn area(self) -> i64;
    // then name
    fn name(self) -> string;
    // end of trait
}

type Sq {
    s: i64;
}

impl Shape for Sq {
    // area impl
    fn area(self) -> i64 {
        self.s * self.s
    }

    fn name(self) -> string {
        "sq"
    }
    // end of impl
}

fn main() {
    let q = Sq { s: 2 };
    println(q.area());
}
"#,
    r"fn main() {
    let a = /* inline */ 1;
    println(a /* after */);
}
",
    r"fn main() {
    let x: Option<i64> = .Some(1);
    let .Some(v) = x else {
        // bail
        return;
    };
    println(v);
}
",
    "#[max_heap(64 kb)]\nactor A {\n    receive fn go() {}\n}\n\n#[resource]\n#[opaque]\ntype H {}\n\n\
         fn main() {\n    let a = 0x04;\n    let b = 1_000;\n    let c = 3000ms;\n    let d = \"\\u{3000}\";\n    let e = 1.0e30;\n}\n",
    r#"import r"helpers.hew";"#,
    r#"import r"" as empty;"#,
    r#"import r"modules\helpers.hew" as helpers;"#,
    r#"import r"modules\" as modules;"#,
    r#"import r"modules\n\u{41}.hew";"#,
    r#"import r"modules/*literal*/file//name.hew";"#,
    r#"import "modules/quoted\"name.hew" as helpers;"#,
    r#"import "modules\\helpers.hew";"#,
    "import r\"modules\r\nhelpers.hew\";\r\n",

    "import /* path */ r\"helpers.hew\" /* alias */ as /* name */ helpers /* end */; // trailing\n\
             import r\"other.hew\";\n",
    "import // path\n    r\"helpers.hew\" // alias\n    as // name\n    helpers // end\n    ;\n",
    "import /* path */ \"helpers.hew\" /* alias */ as /* name */ helpers /* end */; // trailing\n\
             import r\"other.hew\";\n",
    "import // path\n    \"helpers.hew\" // alias\n    as // name\n    helpers // end\n    ;\n",
    "actor A {\n    let name: string;\n    receive fn go() {}\n}\n\nfn main() {\n    loop {\n        match 1 {\n            1 => break,\n            _ => continue,\n        }\n    }\n}\n",
    "//! Module doc.\n\n#[resource]\n/// Doc after the attribute.\ntype H {}\n\n\
         /// Doc before the attribute.\n#[test]\nfn t() {}\n\n\
         actor A {\n    #[on(start)]\n    /// Hook doc.\n    fn started() {}\n}\n",
    "type Pair {\n    // the left side\n    left: i64;\n    /// The right side.\n    right: i64; // trailing\n    // end of record\n}\n\nfn main() {}\n",
    "type Counter {\n    n: i64;\n}\n\nimpl Counter {\n    fn get(c: Counter) -> i64 {\n        c.n\n    }\n    // after the last method\n}\n\nfn main() {}\n",
    "type E {\n    code: i64;\n}\n\nimpl Error for E {}\n\nimpl Display for E {\n    // nothing yet\n}\n\nfn main() {}\n",
    "#[serial(case = \"camelCase\")]\ntype Account {\n    user_id: i64;\n    #[serial(key = \"type\")]\n    kind: string;\n    #[serial(skip)]\n    cached: Option<f64>;\n}\n\n#[wire]\nenum Event {\n    Joined(string) @1;\n    Moved { x: i64; } @2;\n    Left @3;\n}\n\nfn main() {}\n",
    "#[wire]\ntype Message {\n    // the id\n    id: i32 @1; // first\n    text: string @2;\n    // end of message\n}\n\n#[wire]\nenum Kind {\n    // plain\n    Plain @0;\n    Rich @1;\n    // end of kind\n}\n\nfn main() {}\n",
    r"#[wire]
type Packet<T> where T: Serializable {
    // inferred after fixed and reserved numbers
    value: T; // payload
    reserved @2;
    fixed: i64 @1;
}

#[wire]
enum Choice<T> {
    Empty; // inferred
    Fixed @0;
    reserved @2;
    Value(T);
    Named { value: T; }
}
",
    r"fn f(a: i64, b: i64) -> i64 {
    a + b
}

fn main() {
    let x = f(
        1,
        2, // last arg
    );
    let xs = [
        1,
        2, // last element
    ];
    println(x + xs.len());
}
",
    r"fn f(
    a: i64,
    b: i64, // last param
) -> i64 {
    a + b
}

type P {
    x: i64;
    y: i64;
}

fn main() {
    let p = P {
        x: 1,
        y: 2, // last field
    };
    println(f(p.x, p.y));
}
",
    r#"fn main() {
    let a = 1;
    if a > 0 {
        println("pos");
    }
    // about the else
    else {
        println("neg");
    }
}
"#,
    r#"fn main() {
    var c = 3;
    while c > 0 /* still going */ {
        c = c - 1;
    }
    for i in 0..3 /* three */ {
        println(i);
    }
    if c == 0 /* done */ {
        println("done");
    }
}
"#,
    r"fn f(a: i64) /* returns */ -> i64 {
    a
}

fn g<T>(x: T) -> T // generic
where
    T: Clone, // needs clone
{
    x
}

fn main() {
    println(f(1));
}
",
    r"import std.fs; // files
// the next import
import std.{
    // time next
    time,
};

fn main() {}
",
    r#"fn main() {
    let v = 3;
    match v {
        1 // one
        | 2 => println("small"),
        n if n > 10 // big
        => println("big"),
        _ // anything
        => println("other"),
    }
}
"#,
    r"type P {
    x: i64;
    y: i64;
}

fn f(b: P) -> P {
    P { ..b /* rest */, x: 1 }
}

fn main() {
    println(f(P { x: 0, y: 0 }).y);
}
",
    r"fn main() {
    let a = 1 // a note
    ;
    let c = a /* mid */ ;
    println(a + c);
}
",
    r"fn f() -> i64 {
    1
}

fn main() {
    let x = f(
        // nothing to pass
    );
    let xs: Vec<i64> = [
        // empty for now
    ];
    println(x + xs.len());
}
",
    r"actor Ping {
    receive fn ping() {}
}

supervisor App {
    // restart one at a time
    strategy: one_for_one;
    // the only child
    child a: Ping;
}

fn main() {}
",
    r"machine Door {
    // Input-event vocabulary
    events {
        Open;
        Close;
    }
    state Closed;
    state Opened;
    on Open: Closed => Opened; // opens it
    on Close: Opened => Closed;
    // nothing else
    default { state }
}

fn main() {}
",
    r#"machine Session {
    events {
        Open;
        Authed;
        Close;
    }

    emits {
        Trace { text: string; }
    }

    state Closed;
    state Kicked;

    state Live {
        entry {
            emit Trace { text: "Live.entry" };
        }
        exit {
            emit Trace { text: "Live.exit" };
        }
        initial state Authing;
        state Active;

        on Close: _ => Closed;
    }

    on Open: Closed => Live; // enters Authing
    on Authed: Authing => Active; // no composite hook
    on Close: Active => Kicked; // beats the parent Close rule

    default { state }
}
"#,
];

#[test]
fn comment_seed_programs_are_faithful() {
    for seed in COMMENT_SEEDS {
        assert_faithful(seed);
    }
}

#[cfg(not(target_arch = "wasm32"))]
proptest::proptest! {
    #![proptest_config(proptest::test_runner::Config::with_cases(4))]

    #[test]
    fn comments_at_token_gaps_are_faithful(gap in proptest::arbitrary::any::<proptest::sample::Index>()) {
        for seed in COMMENT_SEEDS {
            let tokens = hew_lexer::lex(seed);
            let at = tokens.get(gap.index(tokens.len() + 1))
                .map_or(seed.len(), |(_, span)| span.start);
            let mut source = (*seed).to_owned();
            source.insert_str(at, " /* gap */ ");
            assert_faithful(&source);
        }
    }
}

#[test]
fn wire_tags_do_not_hide_changed_numbers_or_moved_comments() {
    let source = "#[wire]\ntype Packet {\n    value: i64; // payload\n    fixed: i64 @2;\n}\n";
    let formatted = format_source(source, &parse(source).program);
    assert!(check(source, &formatted).is_ok());
    assert!(matches!(
        check(source, &formatted.replace("fixed: i64 @2", "fixed: i64 @3")),
        Err(FidelityError::AstChanged)
    ));
    let moved = formatted
        .replace("; // payload", ";")
        .replace("fixed: i64 @2;", "fixed: i64 @2; // payload");
    assert!(matches!(
        check(source, &moved),
        Err(FidelityError::TraceChanged { .. })
    ));
}

// The lexer is the one source of comments, so text inside raw strings,
// f-string interpolations and characters is never taken for one.

#[test]
fn comment_after_raw_string_ending_in_backslash_is_kept() {
    assert_faithful("fn main() {\n    let p = r\"C:\\\";\n    // comment\n    println(p);\n}\n");
}

#[test]
fn comment_after_fstring_with_quoted_interpolation_is_kept() {
    assert_faithful(
        "fn main() {\n    let q = f\"{\"\\\"\"}\";\n    // vanishes\n    println(q); // also vanishes\n}\n",
    );
}

#[test]
fn url_inside_fstring_interpolation_is_not_a_comment() {
    let source = "fn g(s: string) -> string {\n    s\n}\n\nfn main() {\n    let u = f\"{g(\"http://x\")}\";\n    // keep me\n    println(u);\n}\n";
    assert_faithful(source);
    let formatted = format_source(source, &parse(source).program);
    assert_eq!(
        formatted.matches("//").count(),
        2,
        "one real comment, one URL"
    );
}

#[test]
fn crlf_source_formats_to_crlf() {
    let source = "fn main() {\r\n    // own\r\n    let a = 1; // trail\r\n    println(a);\r\n}\r\n";
    assert_faithful(source);
    let formatted = format_source(source, &parse(source).program);
    assert!(
        !formatted.replace("\r\n", "").contains('\n'),
        "every line ends in CRLF"
    );
}

#[test]
fn layout_newlines_determine_style_around_verbatim_content() {
    for (source, expected) in [
        ("\r\np!(\n)", "p!(\n)\r\n"),
        ("\np!(\r\n)", "p!(\r\n)\n"),
        ("p!(\r\n)", "p!(\r\n)\n"),
        ("p!(\n)\r\n", "p!(\n)\r\n"),
        ("m.stringify!(\n)\r\n", "m.stringify!(\n)\r\n"),
        (
            "\r\np!(>>=X\np!(>>=Xz X)z X)",
            "p!(>>=X\np!(>>=Xz X)z X)\r\n",
        ),
    ] {
        assert_faithful(source);
        assert_eq!(format_source(source, &parse(source).program), expected);
    }

    for source in [
        "const S: string = r\"first\nsecond\";\r\n",
        "const S: string = r\"first\r\nsecond\";\n",
        "\r\nmacro p { () => expr {\n1 } }",
        "\nmacro p { () => expr {\r\n1 } }",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn mixed_layout_line_endings_follow_the_first_layout_break() {
    for (source, crlf) in [
        ("// first\r\n// second\nfn main() {}\n", true),
        ("// first\n// second\r\nfn main() {}\r\n", false),
        ("//! first\r\n/// second\nfn main() {}\n", true),
        ("//! first\n/// second\r\nfn main() {}\r\n", false),
        ("/* first\r\nsecond\n*/\nfn main() {}\n", true),
        ("/* first\nsecond\r\n*/\r\nfn main() {}\r\n", false),
        ("/* outer\r\n/* inner\n*/ end */\nfn main() {}", true),
        ("/* outer\n/* inner\r\n*/ end */\r\nfn main() {}", false),
    ] {
        assert_faithful(source);
        let formatted = format_source(source, &parse(source).program);
        assert_eq!(
            hew_parser::fmt::fidelity::uses_crlf(&formatted),
            crlf,
            "wrong layout style for {source:?}"
        );
        if crlf {
            assert!(!formatted.replace("\r\n", "").contains('\n'));
        } else {
            assert!(!formatted.contains('\r'));
        }
    }
}

#[test]
fn mixed_line_endings_in_output_are_rejected() {
    let source = "fn main() {\r\n    let a = 1;\r\n}\r\n";
    let mixed = "fn main() {\r\n    let a = 1;\n}\r\n";
    assert!(matches!(
        check(source, mixed),
        Err(FidelityError::LineEnding { .. })
    ));
}

#[test]
fn a_carriage_return_inside_a_comment_is_content() {
    assert_faithful("// one\rtwo\nfn main() {\n    // three\r four\n}\n");
    assert_faithful("// one\rtwo\r\nfn main() {\r\n    // three\r four\r\n}\r\n");
}

#[test]
fn block_comment_delimiters_do_not_overlap() {
    for source in ["/*/\r*/", "/*/\r\n*/", "/* /*/\r*/ */", "/* //\r */"] {
        assert_faithful(source);
    }
}

#[test]
fn repeated_carriage_returns_before_comment_newlines_reach_a_fixed_point() {
    for source in [
        "/*first\n*//**//*second\r\r\n*/",
        "\n/*keep\rthis\r\r\nline*/",
        "\r\n/*keep\rthis\r\r\nline*/",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn a_comment_moved_across_a_separator_is_rejected() {
    let source = "fn f(a: i64, b: i64) -> i64 {\n    a\n}\n\nfn main() {\n    let x = f(1 /* one */, 2);\n}\n";
    let moved = "fn f(a: i64, b: i64) -> i64 {\n    a\n}\n\nfn main() {\n    let x = f(1, /* one */ 2);\n}\n";
    assert!(matches!(
        check(source, moved),
        Err(FidelityError::TraceChanged { .. })
    ));
}

#[test]
fn a_comment_moved_across_an_operator_is_rejected() {
    let source = "fn main() {\n    let x = 1 /* one */ + 2;\n}\n";
    let moved = "fn main() {\n    let x = 1 + /* one */ 2;\n}\n";
    assert!(matches!(
        check(source, moved),
        Err(FidelityError::TraceChanged { .. })
    ));
}

#[test]
fn a_comment_moved_out_of_parentheses_is_rejected() {
    let source = "fn main() {\n    println(1 /* one */);\n}\n";
    let moved = "fn main() {\n    println(1); /* one */\n}\n";
    assert!(matches!(
        check(source, moved),
        Err(FidelityError::TraceChanged { .. })
    ));
}

#[test]
fn a_dropped_grouping_parenthesis_is_rejected() {
    let source = "fn main() {\n    let x = (1 + 2) * 3;\n    let y = (4 + 5);\n}\n";
    let dropped = "fn main() {\n    let x = (1 + 2) * 3;\n    let y = 4 + 5;\n}\n";
    assert!(matches!(
        check(source, dropped),
        Err(FidelityError::TraceChanged { .. })
    ));
}

#[test]
fn a_separator_the_formatter_adds_beside_a_comment_is_accepted() {
    let source = "fn f(a: i64) -> i64 {\n    a\n}\n\nfn main() {\n    let x = f(\n        1 // one\n    );\n}\n";
    let added = "fn f(a: i64) -> i64 {\n    a\n}\n\nfn main() {\n    let x = f(\n        1, // one\n    );\n}\n";
    assert_eq!(check(source, added), Ok(()));
}

#[test]
fn grouping_parentheses_and_empty_argument_lists_are_kept() {
    assert_faithful(
        "actor W {\n    receive fn go() {}\n}\n\nfn main() {\n    let w = spawn W;\n    let x = (1 + 2);\n    let y = -(-(3));\n    println(x + y);\n}\n",
    );
}

#[test]
fn an_empty_supervisor_config_clause_is_kept() {
    for source in [
        "supervisor App() {\n}\n",
        "supervisor App {\n}\n",
        "pub supervisor App<T: Send>() {\n}\n",
    ] {
        assert_eq!(format_source(source, &parse(source).program), source);
    }
    assert_faithful("supervisor App(/* none */) {}\n");
}

#[test]
fn a_record_base_starting_with_a_dot_keeps_its_spread_apart() {
    for source in [
        "const X: C = P { .. .Default, a: 1 };\n",
        "const X: C = P { a, .. .Default };\n",
        "const X: C = P { a: 1, /* rest */ .. .Default };\n",
        "const X: C = P { .. /* rest */ .Default };\n",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn shorthand_fields_of_a_record_suffix_stay_shorthand() {
    let source = "const X: C = f()?<> { a, b: b };\n";
    assert_faithful(source);
    assert_eq!(format_source(source, &parse(source).program), source);
}

#[test]
fn doc_comments_beside_list_items_keep_their_place() {
    for source in [
        "const X: C = {\n    a { ///\n    h }\n};\n",
        "const X: C = {\n    a { h ///\n    }\n};\n",
        "const X: C = {\n    a { h, ///\n    k }\n};\n",
"fn f() {\n    g(\n        /// one\n        a,\n        b, /// two\n    );\n    let v = [\n        /// three\n        a,\n    ];\n}\n",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn doc_comments_before_operators_keep_their_place() {
    for body in [
        "a /// d\n+ b",
        "a // c\n/// d\n+ b",
        "a\n/// d\n// c\n+ b",
        "a? // c\n/// d\n/ b",
        "a\n/// d\n.g()",
        "a // c\n/// d\n.g()",
        "a\n/// d\n.b",
        "a // c\n/// d\nas i64",
        "if a { b }\n/// d\nelse { c }",
    ] {
        assert_faithful(&format!("fn f() -> i64 {{\n{body}\n}}\n"));
    }
}

// ── Negative controls ────────────────────────────────────────────────────

const ACTOR: &str = "actor W {\n    var n: i64;\n\n    // starts it\n    #[on(start)]\n    fn started() {}\n\n    receive fn boom() {}\n}\n";

#[test]
fn a_comment_moved_across_a_token_is_rejected() {
    let moved = "actor W {\n    var n: i64;\n\n    #[on(start)]\n    // starts it\n    fn started() {}\n\n    receive fn boom() {}\n}\n";
    assert!(matches!(
        check(ACTOR, moved),
        Err(FidelityError::TraceChanged { .. })
    ));
}

#[test]
fn reordered_members_are_rejected() {
    let reordered = "actor W {\n    var n: i64;\n\n    receive fn boom() {}\n\n    // starts it\n    #[on(start)]\n    fn started() {}\n}\n";
    assert!(matches!(
        check(ACTOR, reordered),
        Err(FidelityError::TraceChanged { .. })
    ));
}

#[test]
fn a_dropped_comment_is_rejected() {
    let dropped = "actor W {\n    var n: i64;\n\n    #[on(start)]\n    fn started() {}\n\n    receive fn boom() {}\n}\n";
    assert!(matches!(
        check(ACTOR, dropped),
        Err(FidelityError::TraceChanged { .. })
    ));
}

#[test]
fn a_trailing_comment_moved_to_its_own_line_is_rejected() {
    let source = "fn main() {\n    let a = 1; // one\n    let b = 2;\n}\n";
    let own_line = "fn main() {\n    let a = 1;\n    // one\n    let b = 2;\n}\n";
    assert!(matches!(
        check(source, own_line),
        Err(FidelityError::TraceChanged { .. })
    ));
}

#[test]
fn a_comment_moved_out_of_a_block_is_rejected() {
    let source = "fn a() {\n    f();\n    // last\n}\n\nfn b() {}\n";
    let moved = "fn a() {\n    f();\n}\n\n// last\nfn b() {}\n";
    assert!(matches!(
        check(source, moved),
        Err(FidelityError::TraceChanged { .. })
    ));
}

#[test]
fn a_respelled_literal_is_rejected() {
    let source = "fn main() {\n    let a = 0x04;\n}\n";
    let respelled = "fn main() {\n    let a = 4;\n}\n";
    assert!(matches!(
        check(source, respelled),
        Err(FidelityError::TraceChanged { .. })
    ));
}

#[test]
fn a_changed_program_is_rejected() {
    let source = "fn main() {\n    let a = 1;\n}\n";
    let changed = "fn main() {\n    let a = 2;\n}\n";
    assert_eq!(check(source, changed), Err(FidelityError::AstChanged));
}

#[test]
fn output_that_does_not_parse_is_rejected() {
    let source = "fn main() {}\n";
    assert!(matches!(
        check(source, "fn main( {}\n"),
        Err(FidelityError::Reparse(_))
    ));
}

#[test]
fn only_the_record_base_may_move() {
    // D488: base-first is the one written spelling of a record literal.
    let source =
        "type P {\n    x: i64;\n    y: i64;\n}\n\nfn f(b: P) -> P {\n    P { ..b, x: 1 }\n}\n";
    let hoisted =
        "type P {\n    x: i64;\n    y: i64;\n}\n\nfn f(b: P) -> P {\n    P { ..b, x: 1 }\n}\n";
    assert_eq!(check(source, hoisted), Ok(()));
    let source =
        "type P {\n    x: i64;\n    y: i64;\n}\n\nfn f(b: P) -> P {\n    P { x: 1, y: 2 }\n}\n";
    let swapped =
        "type P {\n    x: i64;\n    y: i64;\n}\n\nfn f(b: P) -> P {\n    P { y: 2, x: 1 }\n}\n";
    assert!(check(source, swapped).is_err(), "only the base may move");
}

/// A block-like form at statement start ends its statement at `}`, so the
/// parentheses that make it an operand are load-bearing and must survive
/// formatting, including around a lambda actor.
#[test]
fn parenthesized_statement_blocks_keep_their_parentheses() {
    assert_faithful(
        r"fn f(v: Vec<i64>) -> i64 {
    (unsafe { v })[0]
}

fn g() -> i64 {
    (scope within 1s { 5 } handle failure { 0 }) - 1
}

fn main() {
    (actor |x: i64| {
        println(x * 3);
    }).close();
    ({ 7 }) - 1;
    println(f([1]));
}
",
    );
}

#[test]
fn grouping_parentheses_around_a_pattern_stay() {
    assert_faithful(
        "fn main() {\n    let r: Option<i64> = .None;\n    let x = match r {\n        (.Some((v))) => v,\n        (.None) => 0,\n    };\n    println(x);\n}\n",
    );
}

#[test]
fn an_empty_machine_section_stays() {
    assert_faithful(
        "machine M {\n    events {}\n    emits {}\n    state Done;\n\n    on Tick: Done => Done;\n}\n\nfn main() {}\n",
    );
}

#[test]
fn a_block_arm_continued_by_a_postfix_takes_no_comma() {
    assert_faithful(
        "type P {\n    n: i64;\n}\n\nfn main() {\n    let x: Option<i64> = .None;\n    let y = match x {\n        .Some(v) => {\n            P { n: v }\n        }.n\n        other => 0,\n    };\n    println(y);\n}\n",
    );
}

#[test]
fn a_state_named_like_a_section_is_not_a_section() {
    assert_faithful(
        "machine Gate {\n    events {\n        Go;\n    }\n\n    state Idle;\n    state emits;\n\n    on Go: Idle => emits;\n    on Go: emits => Idle;\n}\n\nfn main() {}\n",
    );
    assert_faithful(
        "machine Gate {\n    state events;\n    state Idle;\n\n    events {\n        Go;\n    }\n\n    on Go: Idle => events;\n    on Go: events => Idle;\n}\n\nfn main() {}\n",
    );
}

#[test]
fn a_lone_carriage_return_outside_a_comment_is_rejected() {
    for source in [
        "fn main() {\n    let x = 1;\n}\n",
        "fn main() {\r\n    let x = 1;\r\n}\r\n",
    ] {
        let stray = source.replacen("1;", "1;\r", 1);
        assert!(
            matches!(check(source, &stray), Err(FidelityError::LineEnding { .. })),
            "{stray:?}"
        );
    }
}

#[test]
fn macro_arguments_are_raw_but_the_qualified_name_is_formatted() {
    let source = "const N: i64 = math\r.\rvalue!(// the macro reads this\r\n  42);\n";
    assert_faithful(source);
    let formatted = format_source(source, &parse(source).program);
    assert!(formatted.contains("math.value!(// the macro reads this\r\n  42)"));
    assert_faithful("math\r.value!(// raw\n42)\n");
    assert_faithful("const N: i64 = probe!(1) + probe!(/* raw */ 2);\n");
}

#[test]
fn adjacent_block_comments_share_the_closing_line() {
    let source = "const N: i64 = /* a\n  b */ /* before */ 1 /* c\n  d */ /* after */;\n";
    assert_faithful(source);
    let formatted = format_source(source, &parse(source).program);
    assert!(formatted.contains("b */ /* before */"));
    assert!(formatted.contains("d */ /* after */"));
}

#[test]
fn grouped_operands_and_types_keep_their_source_delimiters() {
    for source in [
        "const N: i64 = 3 * (1 + 2);",
        "const N: i64 = ((1 + 2 /* grouped */)) * 3;",
        "type Scalar = (i64);",
        "fn echo(x: (i64)) -> ((i64)) { x }",
        "type Holder { values: Vec<(i64)>; }",
        "impl (Counter) {}",
        "type Callback = fn(i64) -> i64;",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn declarations_keep_source_attributes_and_the_written_extern_abi() {
    for source in [
        "#[annotation] const ANSWER: i64 = 42;",
        "#[annotation] type Name = i64;",
        "#[annotation] machine State {}",
        "#[annotation] impl Counter {}",
        "#[annotation] build!()",
        "extern { fn answer() -> i64; }",
        "extern r\"C\" { fn answer() -> i64; }",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn supervisor_clauses_keep_their_place_and_doc_comments() {
    let source = r"actor Ping {
    receive fn ping() {}
}

/// The application tree.
supervisor App {
    /// The first worker.
    child a: Ping;
    /// Restart every child together.
    strategy: one_for_all;
    intensity: 3 within 5s; // a tight budget
    child b: Ping;
}

fn main() {}
";
    assert_faithful(source);
    let formatted = format_source(source, &parse(source).program);
    assert_eq!(formatted, source, "a formatted supervisor changes");
}

#[test]
fn numeric_fields_stay_apart_from_the_digits_before_them() {
    // `0.8` and `t.0.1` would lex the field into a float literal.
    for source in [
        "const I: c = 0.\n8;",
        "const I: c = t.0.\n1;",
        "const I: c = 0x1.2;",
        "const I: c = t.0.1;",
        "const I: c = (t.0).1;",
        "const I: c = 0.lo;",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn a_postfix_operand_keeps_parentheses_that_hold_a_comment() {
    for source in [
        "const I: c = (/**/a).b;",
        "const I: c = (/**/a)[0];",
        "const I: c = (/**/a)(1);",
        "const I: c = (/**/a) as i64;",
        "fn f() { (/**/a).b(); }",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn record_base_comments_keep_their_place() {
    for source in [
        "const I: c = || u {//\n..a};",
        "fn f() { let x = P { /* c */ ..a, b: 2 }; }",
        "fn f() { let x = P { b: 1, /* t */ ..a }; }",
        "fn f() { let x = P {\n    b: 1,\n    // base\n    ..a,\n}; }",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn dots_before_a_leading_dot_operand_stay_two_dots() {
    for source in [
        "const I: c = [.. .o];",
        "const I: c = [a, ..\t.o(1)];",
        "const I: c = n { p, ..\n.o.c } > y;",
        "const I: c = ..\t.o;",
        "const I: c = a.. .o;",
        "const I: c = ..=.o.p;",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn array_lengths_keep_their_written_radix() {
    for source in [
        "impl [W; 07] {}",
        "const X: [i64; 0o17] = y;",
        "fn f(a: [[i64; 0x2]; 1_000]) {}",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn a_numeric_field_split_from_a_float_stays_apart_from_its_receiver() {
    assert_faithful("const i: c = 6.\r4.9;\n");
    assert_faithful("const i: c = 6.\n4.9;\n");
}

#[test]
fn a_comment_after_a_field_dot_stays_after_it() {
    assert_faithful("const i: c = (t.//\n4.4);\n");
    assert_faithful("fn f() { x./* c */y; }\n");
}

#[test]
fn comments_between_empty_closure_pipes_stay_between_them() {
    assert_faithful("const i: c = (|||/**/|o);\n");
    assert_faithful("const i: c = |\n|/**/y;\n");
    assert_faithful("fn f() { let a = actor |/* none */| { 1 }; }\n");
}

#[test]
fn a_comment_before_a_closure_parameter_stays_before_it() {
    assert_faithful("const i: c = (|||/**/y|l);\n");
    assert_faithful("fn f() { let g = |a, /* b */ consume b| a; }\n");
}

#[test]
fn comments_beside_a_token_printed_in_halves_keep_their_place() {
    // `>>` closes two type lists, `||` is an empty closure's pipes.
    assert_faithful("fn f(x: Result<i64, E<R/*c*/>>) {}\n");
    assert_faithful("fn f(x: Result<i64, E<R>>/*c*/) {}\n");
    assert_faithful("fn f() { let g = move /*c*/|| { 1 }; }\n");
    assert_faithful("fn f() { let g = h /*c*/|| 1; }\n");
}

#[test]
fn a_comment_after_a_dropped_separator_keeps_its_place() {
    assert_faithful("fn f() -> i64 { match p { .Some(_) => { b(); s }, ./*c*/None => 0 } }\n");
}

#[test]
fn a_comment_before_a_slice_bracket_stays_inside_it() {
    assert_faithful("fn f() { let a = v[1..2/*c*/]; }\n");
    assert_faithful("fn f() { let a = v[..n //c\n]; }\n");
    assert_faithful("fn f() { let a = v[..2/*c*/]; }\n");
}

#[test]
fn a_written_unit_return_keeps_its_comment() {
    assert_faithful("fn f(g: fn() -> (/*c*/)) {}\n");
    assert_faithful("fn f() { let g: fn() -> () /*c*/ = h; }\n");
}

#[test]
fn comments_stay_with_the_fields_when_a_record_base_moves_first() {
    assert_faithful("fn f() { let b = Point { y: /*c*/10, ..a }; }\n");
    assert_faithful("fn f() { let b = Point { y: 10/*c*/, ..a }; }\n");
    assert_faithful("fn f() {\n    let u = P { value: v + 1//c\n, ..packet };\n}\n");
    assert_faithful("fn f() { let b = Point { y: 10, ..a /*c*/ }; }\n");
}

#[test]
fn a_macro_attribute_prints_as_written() {
    assert_faithful("#[observed\n(\"pending\")]\nfn f() {}\n");
    assert_faithful("#[observed( \"pending\" )]\nfn f() {}\n");
    assert_faithful("#[/*c*/observed(\"x\")]\nfn f() {}\n");
    assert_faithful("#[wrappers./*c*/layer(\"o\")/*d*/]\nfn g() {}\n");
}

#[test]
fn a_comment_after_a_backoff_colon_stays_there() {
    assert_faithful(
        "supervisor Team {\n    backoff: /*c*/restart.exponential(initial: 1h, maximum: 2h);\n    child w: W;\n}\n",
    );
}

#[test]
fn a_comment_between_a_brace_and_else_on_one_line_stays_there() {
    assert_faithful(
        "fn f() { println(if ok {\n        1\n    } /*c*/else {\n        0\n    }); }\n",
    );
}

#[test]
fn select_comments_keep_their_lines() {
    assert_faithful("fn f() { select { () from unit() => println(\"u\"), /*c*/}; }\n");
    assert_faithful("fn f() { select {/*c*/}; }\n");
    assert_faithful(
        "fn f() {\n    select {\n        () from unit() => {\n            1\n        },\n        /*c*/after 1s => {\n            2\n        },\n    };\n}\n",
    );
}

#[test]
fn a_comment_after_a_kept_trailing_comma_stays_after_it() {
    assert_faithful("import x.{a,/*c*/};\n");
}

#[test]
fn a_comment_inside_a_parenthesized_block_value_stays_inside() {
    assert_faithful("fn f() -> i64 {\n    (/*c*/opt ?? fallback)\n}\n");
    assert_faithful("fn f() {\n    (/*c*/g)();\n}\n");
}

#[test]
fn a_comment_after_a_leading_dot_stays_after_it() {
    assert_faithful("const i: c = ||./**/y;\n");
}

#[test]
fn a_record_base_between_fields_keeps_every_comment_in_place() {
    for source in [
        "fn f() { let p = P { a: 1, // one\n ..v, b: 2 }; }\n",
        "fn f() { let p = P { a: 1, ..v, // rest\n b: 2 }; }\n",
        "fn f() { let p = P { a: 1, ..v, // rest\n }; }\n",
        "fn f() { let p = P { a: 1, ..v, b: 2 // two\n }; }\n",
        "fn f() { let p = P { a: 1, /*1*/ b /*2*/, ..v /*3*/, c: 3, /*4*/ d /*5*/, }; }\n",
        "fn f() { g(P { a: 1, ..(v), b: h(1, 2) /*c*/ }, x // d\n ); }\n",
        "const i: c = n { d, ..v, e//\n//\n, d, c }; //\n",
        "const i: c = n { d, ..v//\n//#\n, d, //\n//#\n c };\n",
        "machine M { events { go; } state A { n: i64; m: i64; } state B { n: i64; m: i64; } on go: A => B { n: 1, ..state, /*c*/ m: 2 } }\n",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn a_field_spelled_like_an_exponent_stays_apart_from_an_integer() {
    for source in [
        "const a: i64 = 82\t.e7;\n",
        "const a: i64 = 82 .E1.e2;\n",
        "const a: i64 = 82 .e7();\n",
        "const a: i64 = 82 /* c */ .e7;\n",
        "const a: i64 = 82 .e + 5;\n",
        "const a: i64 = 0x1 .e7;\n",
        "const a: i64 = t.0 .e7;\n",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn a_trailing_comma_in_type_arguments_adds_no_list_item() {
    assert_faithful("const a: i64 = g(b + c<t,>() //x\n - d);\n");
}

#[test]
fn an_open_range_may_end_a_list() {
    for source in [
        "const i: c = n { d: .., };\n",
        "const i: c = n { d: 1.., };\n",
        "const i: c = [1..,];\n",
        "const i: c = n { d: .. };\n",
        "fn f() { match x { 1 => 2.., _ => 3.., } }\n",
    ] {
        assert_faithful(source);
    }
}

#[test]
fn attribute_tokens_stay_apart() {
    for source in [
        "#[x(p. .)]\ng!()\n",
        "#[x(p . . .)]\ng!()\n",
        "#[x(1 . 5)]\ng!()\n",
        "#[x(a : : b)]\ng!()\n",
        "#[x(a.b.c, d: 1)]\ng!()\n",
    ] {
        assert_faithful(source);
    }
}
