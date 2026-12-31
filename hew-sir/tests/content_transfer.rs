use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_sir::{lower_module, SemFunction, SemOpKind, SemParamPassing, VerifiedModule};
use hew_types::{module_registry::ModuleRegistry, Checker};

const LOG: &str = "type Log { lines: Vec<i64>; last: i64; }
    type Pair { left: Log; right: Log; }
    enum Stage { Empty; Open(Vec<i64>); Named(string, Vec<i64>); }
    fn sum(lines: Vec<i64>) -> i64 { lines.len() }\n";

fn optimized(source: &str) -> VerifiedModule {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:#?}", parsed.errors);
    let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
    let facts = checker.check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "{:#?}", facts.errors);
    let hir = lower_program_host_target(&parsed.program, &facts, &ResolutionCtx);
    assert!(hir.diagnostics.is_empty(), "{:#?}", hir.diagnostics);
    VerifiedModule::new(lower_module(&hir.module, &facts))
        .expect("lowered module verifies")
        .optimize()
        .expect("optimized module verifies")
}

/// Operations in `work` that copy a value which owns storage.
fn copies(source: &str) -> usize {
    let module = optimized(&format!("{LOG}{source}"));
    function(&module, "work")
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .filter(|operation| {
            matches!(
                operation.kind,
                SemOpKind::LoadCopy { .. }
                    | SemOpKind::CopyValue { .. }
                    | SemOpKind::AggregateProjectCopy { .. }
                    | SemOpKind::VariantProjectCopy { .. }
            ) && operation
                .results
                .iter()
                .any(|result| result.own == hew_sir::OwnKind::Owned)
        })
        .count()
}

/// How `work` takes its last parameter.
fn passing(source: &str) -> SemParamPassing {
    let module = optimized(&format!("{LOG}{source}"));
    let callable = function(&module, "work").callable;
    module.lowered().module.callables[callable.0 as usize]
        .signature
        .params
        .last()
        .expect("a parameter")
        .passing
}

fn function<'a>(module: &'a VerifiedModule, name: &str) -> &'a SemFunction {
    let suffix = format!("_{name}");
    let instance = format!("_{name}$instance$");
    module
        .lowered()
        .module
        .functions
        .iter()
        .find(|function| {
            function.name == name
                || function.name.ends_with(&suffix)
                || function.name.contains(&instance)
        })
        .expect("lowered function")
}

#[test]
fn the_last_read_of_a_field_moves_it() {
    for body in [
        "var lines = log.lines; lines.push(1); log = Log { lines: lines, last: 1 };",
        "var lines = log.lines; lines.push(1); log.lines = lines;",
        "var lines = log.lines; lines.push(1); log.lines = lines; keep(log);",
    ] {
        let source = format!(
            "fn keep(log: Log) -> i64 {{ log.last }}
            fn work(n: i64) -> i64 {{
                var log = Log {{ lines: [], last: n }};
                for _ in 0..n {{ {body} }}
                log.last
            }}
            fn main() {{ println(work(2)); }}"
        );
        assert_eq!(copies(&source), 0, "{body}");
    }
}

#[test]
fn a_field_that_is_read_again_is_copied() {
    for rest in [
        "log.lines.len()",
        "sum(log.lines)",
        "let kept = log; kept.lines.len()",
    ] {
        let source = format!(
            "fn work(n: i64) -> i64 {{
                let log = Log {{ lines: [n], last: n }};
                var lines = log.lines;
                lines.push(1);
                lines.len() + {{ {rest} }}
            }}
            fn main() {{ println(work(2)); }}"
        );
        assert_ne!(copies(&source), 0, "{rest}");
    }
}

#[test]
fn a_sibling_of_a_moved_field_keeps_its_contents() {
    let source = "fn work(n: i64) -> i64 {
            let pair = Pair { left: Log { lines: [n], last: 0 }, right: Log { lines: [n], last: 1 } };
            var lines = pair.left.lines;
            lines.push(1);
            lines.len() + pair.right.lines.len()
        }
        fn main() { println(work(2)); }";
    assert_eq!(copies(source), 0);
}

#[test]
fn a_parameter_whose_part_is_rewritten_is_owned() {
    for body in [
        "var lines = log.lines; lines.push(1); Log { lines: lines, last: 1 }",
        "let Log { lines, last } = log; var more = lines; more.push(last); Log { lines: more, last: 1 }",
        "Log { lines: grown(log.lines), last: 1 }",
        "Log { lines: grown(log.lines), last: log.last }",
    ] {
        let source = format!(
            "fn grown(lines: Vec<i64>) -> Vec<i64> {{ var more = lines; more.push(1); more }}
            fn work(log: Log) -> Log {{ {body} }}
            fn main() {{ println(work(Log {{ lines: [], last: 0 }}).last); }}"
        );
        assert_eq!(passing(&source), SemParamPassing::Consume, "{body}");
        assert_eq!(copies(&source), 0, "{body}");
    }
}

#[test]
fn passing_on_one_part_owns_the_parameter_when_other_parts_are_read_later() {
    let source = "fn added(log: Log) -> Log {
            var lines = log.lines;
            lines.push(1);
            Log { lines: lines, last: log.last + 1 }
        }
        fn work(pair: Pair) -> Pair { Pair { left: added(pair.left), right: pair.right } }
        fn main() {
            let log = Log { lines: [], last: 0 };
            println(work(Pair { left: log, right: log }).left.last);
        }";
    assert_eq!(passing(source), SemParamPassing::Consume);
    assert_eq!(copies(source), 0);
}

#[test]
fn a_parameter_that_is_only_read_stays_borrowed() {
    for body in [
        "log.lines",
        "let lines = log.lines; sum(lines); lines",
        "var last = log.last; last += 1; [last]",
    ] {
        let source = format!(
            "fn work(log: Log) -> Vec<i64> {{ {body} }}
            fn main() {{ println(work(Log {{ lines: [], last: 0 }}).len()); }}"
        );
        assert_eq!(passing(&source), SemParamPassing::Borrow, "{body}");
    }
}

#[test]
fn a_parameter_that_every_caller_keeps_stays_borrowed() {
    let work = "fn work(log: Log) -> i64 { var lines = log.lines; lines.push(1); lines.len() }";
    let twice = "fn twice(log: Log) -> i64 { work(log) }";
    let again = "fn again(var log: Log) -> i64 { work(log) }";
    for (main, expected) in [
        ("work(log)", SemParamPassing::Consume),
        ("twice(log)", SemParamPassing::Consume),
        ("again(log)", SemParamPassing::Consume),
        (
            "{ var n = 0; for i in 0..3 { n += work(made(i)); } n }",
            SemParamPassing::Consume,
        ),
        ("{ let f = || work(log); f() }", SemParamPassing::Borrow),
        ("work(log) + log.lines.len()", SemParamPassing::Borrow),
        ("work(log) + log.last", SemParamPassing::Borrow),
        ("twice(log) + log.lines.len()", SemParamPassing::Borrow),
        ("again(log) + log.lines.len()", SemParamPassing::Borrow),
        (
            "{ var n = 0; for _ in 0..3 { n += work(log); } n }",
            SemParamPassing::Borrow,
        ),
        (
            "{ defer println(log.lines.len()); work(log) }",
            SemParamPassing::Borrow,
        ),
    ] {
        let source = format!(
            "{work} {twice} {again}
            fn made(n: i64) -> Log {{ Log {{ lines: [n], last: n }} }}
            fn run() -> i64 {{ let log = Log {{ lines: [], last: 0 }}; {main} }}
            fn main() {{ println(run()); }}"
        );
        assert_eq!(passing(&source), expected, "{main}");
    }
}

#[test]
fn a_forwarded_parameter_that_is_read_again_stays_borrowed() {
    for rest in ["log.last", "log.lines.len()"] {
        for other in ["0", "grown(Log { lines: [], last: 1 })"] {
            let source = format!(
                "fn grown(log: Log) -> i64 {{ var lines = log.lines; lines.push(1); lines.len() }}
                fn work(log: Log) -> i64 {{ let n = grown(log); n + {rest} }}
                fn main() {{ println(work(Log {{ lines: [], last: 0 }}) + {other}); }}"
            );
            assert_eq!(passing(&source), SemParamPassing::Borrow, "{rest}, {other}");
        }
    }
}

#[test]
fn a_local_that_is_only_replaced_does_not_rewrite_the_parameter() {
    let source = "fn work(log: Log) -> i64 {
            var lines = log.lines;
            if lines.len() == 0 { lines = [1]; }
            lines.len()
        }
        fn main() { println(work(Log { lines: [], last: 0 })); }";
    assert_eq!(passing(source), SemParamPassing::Borrow);
}

#[test]
fn a_parameter_with_an_authored_clone_stays_borrowed() {
    let source = "type Tag { id: i64; }
        impl Clone for Tag { fn clone(self) -> Tag { Tag { id: self.id + 1 } } }
        type Tagged { lines: Vec<i64>; tag: Tag; }
        fn work(value: Tagged) -> i64 {
            var lines = value.lines;
            lines.push(1);
            lines.len() + value.tag.id
        }
        fn main() { println(work(Tagged { lines: [1], tag: Tag { id: 7 } })); }";
    assert_eq!(passing(source), SemParamPassing::Borrow);
}

#[test]
fn a_match_consumes_a_local_that_only_its_empty_arms_keep() {
    let source = "fn work(n: i64) -> i64 {
            var stage: Stage = .Open([]);
            for i in 0..n {
                match stage {
                    .Empty => {}
                    .Open(lines) => { var more = lines; more.push(i); stage = .Named(\"a\", more); }
                    .Named(name, lines) => { var more = lines; more.push(name.len()); stage = .Open(more); }
                }
            }
            n
        }
        fn main() { println(work(2)); }";
    assert_eq!(copies(source), 0);
}

#[test]
fn a_match_copies_a_local_that_a_payload_arm_keeps() {
    let source = "fn work(n: i64) -> Stage {
            let stage: Stage = .Open([n]);
            var total = 0;
            match stage {
                .Empty => {}
                .Open(lines) => { var more = lines; more.push(n); total += more.len(); }
                .Named(_, lines) => { total += lines.len(); }
            }
            println(total);
            stage
        }
        fn main() { let _ = work(2); }";
    assert_ne!(copies(source), 0);
}

#[test]
fn a_refused_match_does_not_stop_the_others() {
    let source = "indirect enum List { Nil; Cons(Vec<i64>, List); }
        fn work(n: i64) -> i64 {
            var held: Option<Vec<i64>> = .Some([]);
            var list: List = .Cons([], .Nil);
            for i in 0..n {
                if let .Some(lines) = held { var more = lines; more.push(i); held = .Some(more); }
                match list {
                    .Nil => {}
                    .Cons(lines, rest) => {
                        var more = lines;
                        more.push(i);
                        list = .Cons(more, rest);
                    }
                }
            }
            n
        }
        fn main() { println(work(2)); }";
    let module = optimized(&format!("{LOG}{source}"));
    let work = function(&module, "work");
    let copied: Vec<_> = work
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .filter_map(|operation| match operation.kind {
            SemOpKind::LoadCopy { place } => {
                Some(work.places[place.0 as usize].ty.user_facing().to_string())
            }
            _ => None,
        })
        .collect();
    assert!(!copied.iter().any(|ty| ty.contains("Option")), "{copied:?}");
}

#[test]
fn an_actor_method_borrows_what_its_callers_keep() {
    for (rest, expected) in [
        ("0", SemParamPassing::Consume),
        ("log.last", SemParamPassing::Borrow),
    ] {
        let source = format!(
            "actor Keeper {{
                let base: i64 = 0;
                fn work(log: Log) -> i64 {{ var lines = log.lines; lines.push(base); lines.len() }}
                receive fn run() -> i64 {{
                    let log = Log {{ lines: [], last: 0 }};
                    work(log) + {rest}
                }}
            }}
            fn main() {{ let keeper = spawn Keeper; let _ = keeper.run(); }}"
        );
        assert_eq!(passing(&source), expected, "{rest}");
    }
}

#[test]
fn a_kept_recursive_value_is_lent_to_a_generic_match() {
    let source = "indirect enum List<T> { Cons(T, List<T>); Nil; }
        fn size<T>(list: List<T>) -> i64 { match list { .Cons(_, _) => 1, .Nil => 0 } }
        fn work<T>(consume list: List<T>, other: T) -> T {
            match list { .Cons(value, _) => value, .Nil => { println(size(list)); other } }
        }
        fn main() { println(work(.Cons(1, .Nil), 3)); }";
    assert_eq!(copies(source), 0);
}

#[test]
fn a_parameter_copied_only_on_a_failing_return_stays_borrowed() {
    let direct_string = "enum ParseErr { Invalid(string); OutOfRange(string); }
        fn work(s: string) -> i64 fails ParseErr {
            if s.len() == 0 { return error .Invalid(s); }
            if s.len() > 20 { return error .OutOfRange(s); }
            s.len()
        }
        fn main() { let _ = work(\"42\"); }";
    assert_eq!(passing(direct_string), SemParamPassing::Borrow);

    let via_helper = "enum ParseErr { Invalid(string); }
        fn wrap(s: string) -> ParseErr { .Invalid(s) }
        fn work(s: string) -> i64 fails ParseErr {
            if s.len() == 0 { return error wrap(s); }
            s.len()
        }
        fn main() { let _ = work(\"42\"); }";
    assert_eq!(passing(via_helper), SemParamPassing::Borrow);

    let record_error = "enum LogErr { Bad(Log); }
        fn work(log: Log) -> i64 fails LogErr {
            if log.lines.len() == 0 { return error .Bad(log); }
            log.last
        }
        fn main() { let _ = work(Log { lines: [1], last: 1 }); }";
    assert_eq!(passing(record_error), SemParamPassing::Borrow);

    let record_error_rewrite = "enum LogErr { Bad(Vec<i64>); }
        fn work(log: Log) -> i64 fails LogErr {
            if log.lines.len() == 0 {
                var lines = log.lines;
                lines.push(1);
                return error .Bad(lines);
            }
            log.last
        }
        fn main() { let _ = work(Log { lines: [1], last: 1 }); }";
    assert_eq!(passing(record_error_rewrite), SemParamPassing::Borrow);
}

#[test]
fn copies_in_succeeding_or_infinite_loops_are_not_failure_only() {
    let loop_then_ok = "enum ParseErr { Invalid(string); }
        fn keep(s: string) -> string { s }
        fn work(n: i64, s: string) -> i64 fails ParseErr {
            var total = 0;
            for _ in 0..n {
                let held = keep(s);
                total += held.len();
            }
            if total < 0 { return error .Invalid(s); }
            total
        }
        fn main() { let _ = work(2, \"ok\"); }";
    assert_eq!(passing(loop_then_ok), SemParamPassing::Consume);

    let infinite_loop = "enum ParseErr { Invalid(string); }
        fn keep(s: string) -> string { s }
        fn work(s: string) -> i64 fails ParseErr {
            loop {
                let _ = keep(s);
            }
        }
        fn main() { let _ = work(\"forever\"); }";
    assert_eq!(passing(infinite_loop), SemParamPassing::Consume);
}

#[test]
fn defer_on_failing_return_vs_normal_return_respects_failure_only_paths() {
    let defer_with_error_copy = "enum ParseErr { Invalid(string); }
        fn work(s: string) -> i64 fails ParseErr {
            defer println(1);
            if s.len() == 0 { return error .Invalid(s); }
            s.len()
        }
        fn main() { let _ = work(\"42\"); }";
    assert_eq!(passing(defer_with_error_copy), SemParamPassing::Borrow);

    let defer_consumes_on_normal_return = "enum ParseErr { Invalid(string); }
        fn keep(s: string) -> string { s }
        fn work(s: string) -> i64 fails ParseErr {
            defer { let _ = keep(s); }
            if s.len() == 0 { return error .Invalid(s); }
            s.len()
        }
        fn main() { let _ = work(\"42\"); }";
    assert_eq!(
        passing(defer_consumes_on_normal_return),
        SemParamPassing::Consume
    );
}

#[test]
fn explicit_consume_authored_clone_suspending_and_trait_callers_agree() {
    let explicit_consume = "enum ParseErr { Invalid(string); }
        fn work(consume s: string) -> i64 fails ParseErr {
            if s.len() == 0 { return error .Invalid(s); }
            s.len()
        }
        fn main() { let _ = work(\"42\"); }";
    assert_eq!(passing(explicit_consume), SemParamPassing::Consume);

    let authored_clone = "type Tag { id: i64; }
        impl Clone for Tag { fn clone(self) -> Tag { Tag { id: self.id + 1 } } }
        enum TagErr { Bad(Tag); }
        fn work(tag: Tag) -> i64 fails TagErr {
            if tag.id == 0 { return error .Bad(tag); }
            tag.id
        }
        fn main() { let _ = work(Tag { id: 1 }); }";
    assert_eq!(passing(authored_clone), SemParamPassing::Borrow);

    let suspending = "enum ParseErr { Invalid(string); }
        fn work(s: string) -> i64 fails ParseErr {
            sleep(1ms);
            if s.len() == 0 { return error .Invalid(s); }
            s.len()
        }
        fn main() { let _ = work(\"42\"); }";
    assert_eq!(passing(suspending), SemParamPassing::Borrow);

    let trait_and_fn_value = "enum ParseErr { Invalid(string); }
        trait Measure { fn measure(self) -> i64 fails ParseErr; }
        impl Measure for string {
            fn measure(self) -> i64 fails ParseErr {
                if self.len() == 0 { return error .Invalid(self); }
                self.len()
            }
        }
        fn work(s: string) -> i64 fails ParseErr {
            if s.len() == 0 { return error .Invalid(s); }
            s.len()
        }
        fn run_dyn(item: dyn Measure) -> i64 fails ParseErr { item.measure()? }
        fn main() {
            let f: fn(string) -> Result<i64, ParseErr> = work;
            let _ = f(\"42\");
            let _ = run_dyn(\"42\");
        }";
    assert_eq!(passing(trait_and_fn_value), SemParamPassing::Borrow);
    let module = optimized(&format!("{LOG}{trait_and_fn_value}"));
    let measure = module
        .lowered()
        .module
        .functions
        .iter()
        .find(|f| f.name.ends_with("::measure") || f.name.ends_with("_measure"))
        .expect("lowered trait method")
        .callable;
    assert_eq!(
        module.lowered().module.callables[measure.0 as usize]
            .signature
            .params[0]
            .passing,
        SemParamPassing::Borrow
    );

    let resource_with_close = "type Handle { fd: i64; }
        impl Handle { fn close(consume self) {} }
        enum HandleErr { Bad(i64); }
        fn work(h: Handle) -> i64 fails HandleErr {
            if h.fd == 0 { return error .Bad(h.fd); }
            h.fd
        }
        fn main() {
            let h = Handle { fd: 7 };
            let _ = work(h);
        }";
    assert_eq!(passing(resource_with_close), SemParamPassing::ReadOnly);
}
