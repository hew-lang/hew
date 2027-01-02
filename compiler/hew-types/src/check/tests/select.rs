use super::check_source;
use crate::error::TypeErrorKind;

#[test]
fn select_rejects_non_send_fork_inputs() {
    for source in [
        "fn use_value(value: Rc<i64>) -> i64 { sleep(1ms); 1 } fn main() { let value = Rc.new(1); let result = select { answer from use_value(value) => answer, after 1s => 0 }; }",
        "type Reader { value: Rc<i64>; } impl Reader { fn read(self) -> i64 { sleep(1ms); 1 } } fn main() { let reader = Reader { value: Rc.new(1) }; let result = select { answer from reader.read() => answer, after 1s => 0 }; }",
        "trait Reader { fn[suspends] read(self) -> i64; } type Counter {} impl Reader for Counter { fn read(self) -> i64 { sleep(1ms); 1 } } fn main() { let reader: dyn Reader = Counter {}; let result = select { answer from reader.read() => answer, after 1s => 0 }; }",
    ] {
        let output = check_source(source);
        assert!(output.errors.iter().any(|error| error.kind == TypeErrorKind::InvalidSend), "{source}: {:?}", output.errors);
    }
    let output = check_source("trait Reader { fn read(self) -> i64; } type Counter { value: Rc<i64>; } impl Reader for Counter { fn read(self) -> i64 { 1 } } fn main() { let reader: dyn (Reader + Send + Sync) = Counter { value: Rc.new(1) }; }");
    assert!(
        output
            .errors
            .iter()
            .any(|error| matches!(error.kind, TypeErrorKind::Mismatch { .. })),
        "{:?}",
        output.errors
    );
}

#[test]
fn owning_select_calls_copy_ordinary_inputs() {
    for source in [
        "fn take(consume value: string) -> string { value } fn hold() -> string { \"other\" } fn main() { let text = \"hello\"; let result = select { v from take(text) => v, v from hold() => v }; println(text); }",
        "fn take(consume value: string) -> string { sleep(1ms); value } fn main() { let text = \"hello\"; let result = select { answer from take(text) => answer, after 1s => \"timer\" }; println(text); }",
    ] {
        let output = check_source(source);
        assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
    }
}

#[test]
fn select_rejects_non_send_generator_return() {
    let refused = r"
        gen fn local() -> i64 {
            let value = Rc.new(9);
            yield value.get();
            yield 1;
        }
        fn main() {
            let stream = select { v from local() => v };
            let _ = stream.next();
        }
    ";
    let output = check_source(refused);
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::InvalidSend),
        "{refused}: {:?}",
        output.errors
    );
    let accepted = r"
        gen fn plain() -> i64 {
            yield 9;
        }
        fn main() {
            let stream = select { v from plain() => v };
            let _ = stream.next();
        }
    ";
    let output = check_source(accepted);
    assert!(output.errors.is_empty(), "{accepted}: {:?}", output.errors);
}

#[test]
fn consuming_select_still_moves_an_affine_trait_object() {
    let source =
"trait Finish { fn finish(consume self) -> string; } type Label { text: string; } impl Finish for Label { fn finish(consume self) -> string { self.text } } fn main() { let job: dyn (Finish + Send) = Label { text: \"hello\" }; let result = select { answer from job.finish() => answer, after 1s => \"timer\" }; println(job); }";
    let output = check_source(source);
    assert!(
        output.errors.iter().any(|error| matches!(
            error.kind,
            TypeErrorKind::UseAfterMove | TypeErrorKind::UseAfterConsume
        )),
        "{source}: {:?}",
        output.errors
    );
}

#[test]
fn conflicting_select_sources_report_one_borrow_with_its_origin() {
    for second in [
        "m from job.work() => m",
        "after { println(job.text); 1ms } => 0",
    ] {
        let source = format!(
            r#"
            type Job {{ text: string; }}
            impl Job {{ fn work(var self) -> i64 {{ self.text = "done"; 1 }} }}
            fn main() {{
                var job = Job {{ text: "ready" }};
                let answer = select {{ n from job.work() => n, {second} }};
                println(answer);
            }}
        "#
        );
        let output = check_source(&source);
        let [error] = output.errors.as_slice() else {
            panic!("{second}: {:?}", output.errors)
        };
        assert_eq!(error.kind, TypeErrorKind::SelectBorrow);
        assert_eq!(error.span.start, source.rfind("job").unwrap());
        assert_eq!(error.notes[0].0.start, source.find("job.work()").unwrap());
    }
}
