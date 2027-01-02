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

const CHECKED: &str = "enum Refused { Bad(Vec<i64>); }
    fn work(lines: Vec<i64>) -> i64 fails Refused {
        if lines.is_empty() { return error .Bad(lines); }
        lines.len()
    }
    fn shown(result: Result<i64, Refused>) {
        match result { .Ok(n) => println(n), .Err(_) => println(0) }
    }\n";

#[test]
fn a_parameter_that_an_error_returns_is_borrowed_when_no_caller_gives_it_up() {
    for main in [
        // Read again afterwards.
        "let kept = [1]; shown(work(kept)); println(kept.len());",
        // An element shares its storage with the collection that keeps it.
        "let rows = [[1], [2]]; shown(work(rows[0])); shown(work(rows[1]));",
    ] {
        assert_eq!(
            passing(&format!("{CHECKED}fn main() {{ {main} }}")),
            SemParamPassing::Borrow,
            "{main}"
        );
    }
}

#[test]
fn a_parameter_that_an_error_returns_is_owned_when_a_caller_gives_it_up() {
    for main in [
        "shown(work([1]));",
        "let last = [1]; shown(work(last));",
        "let kept = [1]; shown(work(kept)); shown(work([2])); println(kept.len());",
    ] {
        assert_eq!(
            passing(&format!("{CHECKED}fn main() {{ {main} }}")),
            SemParamPassing::Consume,
            "{main}"
        );
    }
}

#[test]
fn elements_with_an_authored_clone_keep_the_parameter_owned() {
    assert_eq!(
        passing(
            "type Tag { id: i64; }
            impl Clone for Tag { fn clone(self) -> Tag { println(self.id); Tag { id: self.id } } }
            fn work(tags: Vec<Tag>) -> i64 {
                var other = tags;
                other.push(Tag { id: 7 });
                other.len()
            }
            fn main() { let kept = [Tag { id: 1 }]; println(work(kept)); println(kept.len()); }"
        ),
        SemParamPassing::Consume
    );
}

#[test]
fn a_var_parameter_that_the_body_changes_is_owned_whatever_callers_do() {
    for body in ["lines.push(1);", "lines = [lines.len()];", "lines[0] = 1;"] {
        assert_eq!(
            passing(&format!(
                "fn work(var lines: Vec<i64>) -> i64 {{ {body} lines.len() }}
                fn main() {{ let kept = [1]; println(work(kept)); println(kept.len()); }}"
            )),
            SemParamPassing::Consume,
            "{body}"
        );
    }
}

#[test]
fn an_owned_parameter_can_be_given_up_in_turn() {
    // `main` keeps its value, but `outer` has a copy that it hands to `work`.
    assert_eq!(
        passing(
            "fn work(index: i64, lines: Vec<i64>) -> Vec<i64> {
                var edited = lines;
                edited[0] = index;
                edited
            }
            fn outer(var lines: Vec<i64>) -> i64 {
                for index in 0..3 { lines = work(index, lines); }
                lines[0]
            }
            fn main() { let kept = [1]; println(outer(kept)); println(kept.len()); }"
        ),
        SemParamPassing::Consume
    );
}

#[test]
fn a_value_that_a_defer_reads_is_not_given_up() {
    assert_eq!(
        passing(
            "fn work(lines: Vec<i64>) -> i64 {
                var edited = lines;
                edited[0] = 7;
                edited[0]
            }
            fn main() {
                let kept = [1];
                defer println(kept.len());
                println(work(kept));
            }"
        ),
        SemParamPassing::Borrow
    );
}
