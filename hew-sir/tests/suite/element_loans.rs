use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_sir::{lower_module, SemBlock, SemOpKind, SemTerminator, VerifiedModule};
use hew_types::{module_registry::ModuleRegistry, Checker, RuntimeCallFamily, VecValueOp};

const ROW: &str = "type Row { id: i64; name: string; tags: Vec<string>; }
    fn rows() -> Vec<Row> { [Row { id: 1, name: \"a\".to_upper(), tags: [] }] }\n";

/// The copying and lending element reads left in `name` after optimization.
fn element_reads(source: &str, name: &str) -> (usize, usize) {
    let module = optimized(source);
    let mut reads = (0, 0);
    for block in blocks(&module, name) {
        if let SemTerminator::RtCall {
            family: RuntimeCallFamily::Vector(op),
            ..
        } = &block.terminator
        {
            match op {
                VecValueOp::Index => reads.0 += 1,
                VecValueOp::IndexBorrow => reads.1 += 1,
                _ => {}
            }
        }
    }
    reads
}

fn blocks<'a>(module: &'a VerifiedModule, name: &str) -> &'a [SemBlock] {
    let suffix = format!("_{name}");
    let functions = &module.lowered().module.functions;
    let function = functions
        .iter()
        .find(|function| function.name == name || function.name.ends_with(&suffix));
    &function.expect("lowered function").blocks
}

fn optimized(source: &str) -> VerifiedModule {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:#?}", parsed.errors);
    let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
    let facts = checker.check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "{:#?}", facts.errors);
    let hir = lower_program_host_target(&parsed.program, &facts, &ResolutionCtx);
    assert!(hir.diagnostics.is_empty(), "{:#?}", hir.diagnostics);
    let optimized = VerifiedModule::new(lower_module(&hir.module, &facts))
        .expect("lowered module verifies")
        .optimize()
        .expect("optimized module verifies");
    // This module has both lent and retained reads. The certificates handed
    // to physical lowering must describe each final body, including the
    // cleanup and loan edges of any accepted rewrite.
    let retained = optimized.checked();
    let fresh = hew_sir::check_module(retained.module()).expect("recheck optimized bodies");
    for function in &retained.module().functions {
        let actual = retained.function(function.callable).unwrap();
        let expected = fresh.function(function.callable).unwrap();
        assert_eq!(actual.cfg(), expected.cfg());
        assert_eq!(actual.place_plan(), expected.place_plan());
        assert_eq!(actual.place_lifetimes(), expected.place_lifetimes());
    }
    optimized
}

#[test]
fn an_element_read_that_the_collection_outlives_is_lent() {
    let source = format!(
        "{ROW}
        fn whole(rows: Vec<Row>, at: i64) -> i64 {{
            let row = rows[at];
            row.id + row.name.len() + row.tags.len()
        }}
        fn field(rows: Vec<Row>, at: i64) -> string {{ rows[at].name }}
        fn main() {{ let all = rows(); println(whole(all, 0)); println(field(all, 0)); }}"
    );
    assert_eq!(element_reads(&source, "whole"), (0, 1));
    assert_eq!(element_reads(&source, "field"), (0, 1));
}

#[test]
fn an_element_read_ends_before_the_statement_changes_its_collection() {
    let source = format!(
        "{ROW}
        fn counted(var rows: Vec<Row>, at: i64) -> Vec<Row> {{ rows[at].id = rows[at].id + 1; rows }}
        fn renamed(var rows: Vec<Row>, at: i64) -> Vec<Row> {{
            rows[at].name = rows[0].name + rows[at].name;
            rows
        }}
        fn measured(var rows: Vec<Row>, at: i64) -> Vec<Row> {{
            rows[at].id = rows[at].tags.len() + score(rows[at]);
            rows
        }}
        fn score(row: Row) -> i64 {{ row.id }}
        fn chosen(var rows: Vec<Row>, at: i64) -> Vec<Row> {{
            if rows[at].id > 3 || rows[at].tags.len() > 2 {{ rows.pop(); }}
            rows
        }}
        fn main() {{
            println(counted(rows(), 0).len() + renamed(rows(), 0).len());
            println(measured(rows(), 0).len() + chosen(rows(), 0).len());
        }}"
    );
    assert_eq!(element_reads(&source, "counted"), (0, 1));
    assert_eq!(element_reads(&source, "renamed"), (0, 2));
    assert_eq!(element_reads(&source, "measured"), (0, 2));
    assert_eq!(element_reads(&source, "chosen"), (0, 2));
}

#[test]
fn an_element_that_leaves_or_outlives_its_collection_is_copied() {
    let source = format!(
        "{ROW}
        fn returned(rows: Vec<Row>) -> Row {{ rows[0] }}
        fn overwritten() -> i64 {{
            var names = [\"a\".to_upper(), \"bc\".to_upper()];
            let first = names[1];
            names[1] = \"def\".to_upper();
            first.len()
        }}
        fn main() {{ println(returned(rows()).id); println(overwritten()); }}"
    );
    assert_eq!(element_reads(&source, "returned"), (1, 0));
    assert_eq!(element_reads(&source, "overwritten"), (1, 0));
}

#[test]
fn a_refused_read_does_not_stop_the_others() {
    let source = "fn mixed() -> i64 {
        var names = [\"a\".to_upper(), \"bc\".to_upper()];
        let first = names[0].len();
        let kept = names[1];
        names[1] = \"def\".to_upper();
        first + kept.len()
    }
    fn main() { println(mixed()); }";
    assert_eq!(element_reads(source, "mixed"), (1, 1));
}

#[test]
fn elements_whose_owners_can_be_counted_are_copied() {
    let source = "type Shared { count: Rc<i64>; name: string; }
        fn read(rows: Vec<Shared>) -> i64 { let row = rows[0]; row.name.len() }
        fn main() { println(read([Shared { count: Rc.new(1), name: \"a\".to_upper() }])); }";
    assert_eq!(element_reads(source, "read"), (1, 0));
}

#[test]
fn a_temporary_collection_is_released_after_the_loan() {
    let source = "fn names() -> Vec<string> { [\"a\".to_upper()] }
        fn read() -> i64 { names()[0].len() }
        fn main() { println(read()); }";
    assert_eq!(element_reads(source, "read"), (0, 1));
    let module = optimized(source);
    for block in blocks(&module, "read") {
        let position =
            |wanted: fn(&SemOpKind) -> bool| block.ops.iter().position(|op| wanted(&op.kind));
        let loan = position(|op| matches!(op, SemOpKind::EndBorrow { .. }));
        let owner = position(|op| matches!(op, SemOpKind::DestroyValue { .. }));
        if let (Some(loan), Some(owner)) = (loan, owner) {
            assert!(loan < owner, "{block:#?}");
        }
    }
}

#[test]
fn a_loop_over_a_kept_vector_lends_its_elements() {
    let source = format!(
        "{ROW}
        type Table {{ rows: Vec<Row>; }}
        fn read(table: Table) -> i64 {{
            var total = 0;
            for row in table.rows {{ total += row.name.len(); }}
            total
        }}
        fn kept(table: Table) -> Vec<Row> {{
            var out: Vec<Row> = Vec.new();
            for row in table.rows {{ out.push(row); }}
            out
        }}
        fn whole(rows: Vec<Row>) -> i64 {{
            var total = 0;
            for row in rows {{ total += row.id; }}
            total
        }}
        fn main() {{
            let table = Table {{ rows: rows() }};
            println(read(table) + kept(table).len() + whole(rows()));
        }}"
    );
    assert_eq!(element_reads(&source, "read"), (0, 1));
    assert_eq!(element_reads(&source, "kept"), (1, 0));
    // The caller may hand the whole vector over, so this one moves elements out.
    assert_eq!(element_reads(&source, "whole"), (0, 0));
}

#[test]
fn a_loan_never_stops_its_collection_from_moving() {
    let source = format!(
        "{ROW}
        fn grown(consume rows: Vec<Row>) -> Vec<Row> {{ var out = rows; out.push(rows_first()); out }}
        fn rows_first() -> Row {{ Row {{ id: 2, name: \"b\", tags: [] }} }}
        fn both(row: Row, consume rows: Vec<Row>) -> i64 {{ row.name.len() + rows.len() }}
        fn later() -> i64 {{
            let all = rows();
            let first = all[0];
            let more = grown(all);
            first.name.len() + more.len()
        }}
        fn same_call() -> i64 {{
            let all = rows();
            let first = all[0];
            both(first, all)
        }}
        fn before() -> i64 {{
            let all = rows();
            let size = all[0].name.len();
            size + grown(all).len()
        }}
        fn main() {{ println(later() + same_call() + before()); }}"
    );
    assert_eq!(element_reads(&source, "later"), (1, 0));
    assert_eq!(element_reads(&source, "same_call"), (1, 0));
    assert_eq!(element_reads(&source, "before"), (0, 1));
}

#[test]
fn a_temporary_collection_is_kept_no_longer_than_its_statement() {
    let source = format!(
        "{ROW}
        fn size(row: Row) -> i64 {{ row.name.len() }}
        fn named() -> i64 {{ let first = rows()[0]; first.name.len() }}
        fn passed() -> i64 {{ size(rows()[0]) }}
        fn read() -> i64 {{ rows()[0].name.len() }}
        fn main() {{ println(named() + passed() + read()); }}"
    );
    assert_eq!(element_reads(&source, "named"), (1, 0));
    // The statement keeps the vector until the call returns, lent or not.
    assert_eq!(element_reads(&source, "passed"), (0, 1));
    assert_eq!(element_reads(&source, "read"), (0, 1));
}

#[test]
fn a_loop_keeps_the_cursor_when_the_body_may_replace_actor_state() {
    let source = format!(
        "{ROW}
        actor Shelf {{
            var rows: Vec<Row>;
            var _spare: Vec<Row>;
            fn reset() {{ rows = []; }}
            receive fn shadowed(consume given: Vec<Row>) -> i64 {{
                let _spare = given;
                var kept: Vec<Row> = Vec.new();
                for row in _spare {{ kept.push(row); }}
                kept.len()
            }}
            receive fn read() -> i64 {{
                var total = 0;
                for row in rows {{ total += row.name.len(); }}
                total
            }}
            receive fn drain() -> i64 {{
                var total = 0;
                for row in rows {{ rows = []; total += row.name.len(); }}
                total
            }}
            receive fn enclosed() -> i64 {{
                var total = 0;
                var empty = || {{ rows = []; }};
                for row in rows {{ empty(); total += row.name.len(); }}
                total
            }}
            receive fn helped() -> i64 {{
                var total = 0;
                for row in rows {{ reset(); total += row.name.len(); }}
                total
            }}
        }}
        fn main() {{ let shelf = spawn Shelf {{ rows: rows(), _spare: [] }}; let _ = shelf.read(); }}"
    );
    assert_eq!(element_reads(&source, "read"), (0, 1));
    assert_eq!(element_reads(&source, "drain"), (0, 0));
    assert_eq!(element_reads(&source, "helped"), (0, 0));
    assert_eq!(element_reads(&source, "enclosed"), (0, 0));
    assert_eq!(element_reads(&source, "shadowed"), (0, 0));
}

#[test]
fn many_reads_are_lent_around_many_that_are_refused() {
    let reads = (0..30)
        .map(|n| {
            format!(
                "t += rows[k].name.len();
                let kept{n} = names[k];
                names[k] = \"b\".to_upper();
                t += kept{n}.len();\n"
            )
        })
        .collect::<Vec<_>>()
        .concat();
    let source = format!(
        "{ROW}
        fn many(k: i64) -> i64 {{
            let rows = rows();
            var names = [\"a\".to_upper()];
            var t = 0;
            {reads}
            t
        }}
        fn main() {{ println(many(0)); }}"
    );
    assert_eq!(element_reads(&source, "many"), (30, 30));
}
