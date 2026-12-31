//! Fixed probes complement the seed stream. A trap ends just one probe.
use std::fmt::Write as _;

use super::{Program, DIV_ZERO, MIN_DIV, OVERFLOW};

const INTEGERS: [&str; 10] = [
    "i8", "i16", "i32", "i64", "isize", "u8", "u16", "u32", "u64", "usize",
];
const FLOATS: [&str; 2] = ["f32", "f64"];

fn check(body: &str) -> Program {
    Program {
        source: format!("import std.math;\nfn main() {{\n{body}\n    println(\"passed\");\n}}\n"),
        stdout: "passed\n".into(),
        trap: None,
    }
}

fn limits(ty: &str) -> String {
    let signed = ty.starts_with('i');
    let (width, high) = match &ty[1..] {
        "size" => {
            let high = if signed {
                "(mask >> 1) as isize"
            } else {
                "mask"
            };
            (
                "if (mask as u64) == 4294967295 { 32 } else { 64 }".into(),
                high.into(),
            )
        }
        bits => {
            let width: u32 = bits.parse().expect("integer width");
            (
                bits.to_owned(),
                ((1_i128 << (width - u32::from(signed))) - 1).to_string(),
            )
        }
    };
    let low = if signed { "-high - 1" } else { "0" };
    let mask = if ty.ends_with("size") {
        "let mask = (-1) as usize;"
    } else {
        ""
    };
    format!("{mask}\n    let width: {ty} = {width};\n    let high: {ty} = {high};\n    let low: {ty} = {low};")
}

fn integer_cases(ty: &str, programs: &mut Vec<(String, Program)>) {
    let limits = limits(ty);
    let sign = if ty.starts_with('i') {
        "low"
    } else {
        "high / 2 + 1"
    };
    let top_bit = u8::from(ty.starts_with('u'));
    let valid = format!(
        "{limits}
    let one: {ty} = 1;
    let zero = one - one;
    let last = width - one;
    assert((high << zero) == high && (low >> zero) == low);
    assert((one << last) == {sign});
    assert((high >> last) == {top_bit});
    assert(low / one == low && high / one == high);
    assert(low % one == 0 && high % one == 0);
    assert(high / high == 1 && high % high == 0);
    assert((high &+ one) == low && (low &- one) == high);"
    );
    programs.push((format!("limits-{ty}"), check(&valid)));
    let mut traps = vec![
        ("add", "high + one", OVERFLOW),
        ("sub", "low - one", OVERFLOW),
        ("mul", "high * two", OVERFLOW),
        ("div-zero", "high / zero", DIV_ZERO),
        ("rem-zero", "low % zero", DIV_ZERO),
        ("shl", "one << width", "ShiftOutOfRange"),
        ("shr", "high >> (width + one)", "ShiftOutOfRange"),
    ];
    if ty.starts_with('i') {
        traps.extend([
            ("div-min", "low / (-one)", MIN_DIV),
            ("rem-min", "low % (-one)", MIN_DIV),
            ("negative-shift", "one << (-one)", "ShiftOutOfRange"),
        ]);
    }
    for (name, expr, kind) in traps {
        let source = format!(
            "fn fail(one: {ty}, two: {ty}, zero: {ty}) {{
    {limits}
    defer println(\"cleanup\");
    println({expr});
}}
fn main() {{ fail(1, 2, 0); }}\n"
        );
        programs.push((
            format!("{name}-{ty}"),
            Program {
                source,
                stdout: "cleanup\n".into(),
                trap: Some(kind),
            },
        ));
    }
}

fn conversions(source: &str) -> Program {
    let mut body = format!("    let x: {source} = 42;\n");
    for target in INTEGERS.into_iter().chain(FLOATS) {
        let _ = writeln!(
            body,
            "    let v_{target}: {target} = 42;
    assert((x as {target}) == v_{target});
    assert(x.try_to_{target}().expect(\"exact\") == v_{target});"
        );
    }
    if INTEGERS.contains(&source) {
        let _ = writeln!(
            body,
            "    assert(x as bool);
    assert(((true as {source}) as i64) == 1);
    assert(!((false as {source}) as bool));
    assert(x.try_to_char().expect(\"scalar\") == '*');"
        );
        if !matches!(source, "i8" | "i16" | "u8" | "u16") {
            let _ = writeln!(body, "    assert(('🍁' as {source}) == 127809);");
        }
    }
    check(&body)
}

fn saturation(source: &str, target: &str) -> Program {
    let limits = limits(target);
    check(&format!(
        "{limits}
    let zero = \"0.0\".to_float().expect(\"zero\") as {source};
    let inf = (1.0 as {source}) / zero;
    let nan = zero / zero;
    let fraction = 3.75 as {source};
    let huge = \"1e30\".to_float().expect(\"finite\") as {source};
    assert((huge as {target}) == high && ((-huge) as {target}) == low);
    assert(huge.try_to_{target}().is_none());
    assert((nan as {target}) == 0 && (inf as {target}) == high);
    assert(((-inf) as {target}) == low && (fraction as {target}) == 3);
    assert(inf.try_to_{target}().is_none() && nan.try_to_{target}().is_none());
    assert(fraction.try_to_{target}().is_none());"
    ))
}

fn floats(ty: &str, tiny: &str, printed: &str) -> Program {
    let mut program = check(&format!(
        "    let tiny = \"{tiny}\".to_float().expect(\"subnormal\") as {ty};
    let zero = \"0.0\".to_float().expect(\"zero\") as {ty};
    let neg = -zero;
    let one = 1.0 as {ty};
    let inf = one / zero;
    let nan = zero / zero;
    assert(tiny > zero && tiny + tiny > tiny && tiny / (one + one) == zero);
    assert(nan != nan && !(nan < one) && !(one >= nan));
    assert(((inf - inf) as f64).is_nan() && ((zero * inf) as f64).is_nan());
    assert(((inf % one) as f64).is_nan() && (tiny % inf) == tiny);
    assert(one / neg == -inf && inf > one && -inf < neg);
    assert(math.max(nan, one) == one && math.min(one, nan) == one);
    assert((math.min(nan, nan) as f64).is_nan());
    assert((math.min(zero, neg) as f64).is_sign_negative());
    assert(!(math.max(neg, zero) as f64).is_sign_negative());
    assert(nan.try_to_f32().is_none() && inf.try_to_f64().is_none());
    println(tiny);
    println(neg);
    println(nan);
    println(inf);"
    ));
    program.stdout = format!("{printed}\n-0\nnan\ninf\npassed\n");
    program
}

/// Render each numeric limit and conversion independently of the seed stream.
#[must_use]
pub fn programs() -> Vec<(String, Program)> {
    let mut programs = Vec::new();
    for ty in INTEGERS {
        integer_cases(ty, &mut programs);
        for source in FLOATS {
            programs.push((format!("saturate-{source}-{ty}"), saturation(source, ty)));
        }
    }
    for ty in INTEGERS.into_iter().chain(FLOATS) {
        programs.push((format!("convert-{ty}"), conversions(ty)));
    }
    programs.push((
        "float-f32".into(),
        floats("f32", "1.401298464324817e-45", "1.4013e-45"),
    ));
    programs.push(("float-f64".into(), floats("f64", "5e-324", "4.94066e-324")));
    for (policy, value) in [
        ("block", "1"),
        ("fail", "1"),
        ("drop_new", "1"),
        ("drop_old", "2"),
        ("coalesce(key)", "2"),
    ] {
        programs.push((
            format!("mailbox-{value}-{policy}"),
            mailbox(policy, &format!("{value}\n")),
        ));
    }
    programs.push(("large-frame".into(), large_frame()));
    append_examples(&mut programs);
    programs
}

fn append_examples(programs: &mut Vec<(String, Program)>) {
    let mut example = |name: &str, source: &str, stdout: &str, trap| {
        programs.push((
            name.into(),
            Program {
                source: source.into(),
                stdout: stdout.into(),
                trap,
            },
        ));
    };
    example(
        "observations",
        include_str!("../programs/observations.hew"),
        "11\nspent\n",
        Some("UserPanic"),
    );
    example(
        "escalation",
        include_str!("../programs/escalation.hew"),
        "escalating\ntrue\n",
        None,
    );
    example(
        "reference",
        include_str!("../programs/reference.hew"),
        "2\n37\n",
        None,
    );
    example(
        "timers",
        include_str!("../programs/timers.hew"),
        "first\nmiddle\nlast\n",
        None,
    );
    example(
        "restart",
        include_str!("../programs/restart.hew"),
        "1\ncleanup\nrestart\n1\n",
        None,
    );
    example(
        "stream",
        include_str!("../programs/stream.hew"),
        "雪\ndropped\n",
        None,
    );
    example(
        "aliases",
        include_str!("../programs/aliases.hew"),
        "🍁送信\n2 3 2\n1 café 雪\n",
        None,
    );
    example(
        "cleanup",
        include_str!("../programs/cleanup.hew"),
        concat!(
            "always\nclose inner\n7\nerror\nalways\nclose inner\n",
            "propagated\nclose outer\n8\n1\nclose iteration\n",
            "dropped\nclose generator\nclose root\n",
        ),
        None,
    );
    example(
        "close-fault",
        include_str!("../programs/close-fault.hew"),
        "leaving\nfailed\n2\n1\n",
        Some("UserPanic"),
    );
    example(
        "ready",
        include_str!("../programs/ready.hew"),
        "7\n9\ntimer\n",
        None,
    );
    example(
        "deadline",
        include_str!("../programs/deadline.hew"),
        "cancelled\nunwind\nclosed\ndeadline\n",
        None,
    );
    example(
        "dispatch",
        include_str!("../programs/dispatch.hew"),
        "42\n雪🌲\n3\n",
        None,
    );
}

fn mailbox(policy: &str, stdout: &str) -> Program {
    Program {
        source: format!(
            "actor Queue {{
    mailbox {{ capacity: 1; waiters: 0; overflow: {policy}; }}
    receive fn fill() {{
        let target = mailbox(self);
        target.note(7, 1).expect(\"first\");
        let _ = target.note(7, 2);
    }}
    receive fn note(key: i64, value: i64) {{ println(value); }}
}}
fn main() {{
    let q = spawn Queue;
    q.fill().expect(\"fill\");
    stop(q);
    stopped(q);
}}\n"
        ),
        stdout: stdout.into(),
        trap: None,
    }
}

fn large_frame() -> Program {
    let mut fields = String::new();
    let mut values = String::new();
    let mut locals = String::new();
    let mut params = Vec::new();
    let mut args = Vec::new();
    for n in 0..96 {
        let _ = writeln!(fields, "    f{n}: i64;");
        let _ = writeln!(values, "        f{n}: v{n},");
        let _ = writeln!(locals, "    let v{n} = p{n} + 1;");
        params.push(format!("p{n}: i64"));
        args.push(n.to_string());
    }
    let mut body = "wide(".to_owned() + &args.join(", ") + ")";
    for _ in 0..48 {
        body = format!("pass({body})");
    }
    let mut program = check(&format!("    assert({body} == 4656);"));
    let sum = (0..96)
        .map(|n| format!("row.f{n}"))
        .collect::<Vec<_>>()
        .join(" + ");
    program.source = format!("type Row {{\n{fields}}}\nfn pass(v: i64) -> i64 {{ v }}\nfn wide({}) -> i64 {{\n{locals}    let row = Row {{\n{values}    }};\n    {sum}\n}}\n{}",params.join(", "),program.source);
    program
}
