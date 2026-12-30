//! Tests for the `Vec<T>` index and slice element-type gates, which reject
//! element types the runtime has no operations for.
//!
//! Scalar-index allowlist: bool, char, i8/u8/i16/u16, i32/u32, i64/u64,
//! isize/usize, f32/f64, `string`, tuples, and named types.
//! Range-slice allowlist: bool, char, i8/u8/i16/u16, i32/u32, i64/u64,
//! isize/usize, f32/f64, `string`, tuples, type parameters, and user-defined
//! named elements. Strings retain header-aware elements into the fresh vec;
//! owned records/tuples route through the descriptor-backed owned slice ABI.

use hew_hir::{lower_program, ResolutionCtx, TargetArch};
use hew_types::{module_registry::ModuleRegistry, Checker};

fn lower(source: &str) -> hew_hir::LowerOutput {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:#?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let tc_output = checker.check_program(&parsed.program);
    assert!(
        tc_output.errors.is_empty(),
        "type-check errors: {:#?}",
        tc_output.errors
    );
    lower_program(
        &parsed.program,
        &tc_output,
        &ResolutionCtx,
        TargetArch::host(),
    )
}

#[test]
fn vec_slice_over_non_clonable_element_rejected_at_type_check() {
    // A range-slice copies each selected element into a fresh `Vec`, so an
    // element with no semantic clone/retain (a closure/fn value) is refused
    // structurally at type-check, before HIR lowering's ABI gate ever sees
    // it. This is a stricter, earlier check than the ABI-substrate gate
    // above (D432): the direct `for` loop over the same element would
    // borrow instead of refusing, but a slice cannot borrow — it produces
    // an independently owned `Vec`.
    let parsed = hew_parser::parse(
        r"
        fn pick_fn(xs: Vec<fn(i64) -> i64>) -> Vec<fn(i64) -> i64> { xs[0..1] }
        ",
    );
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:#?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let tc_output = checker.check_program(&parsed.program);
    assert!(
        tc_output
            .errors
            .iter()
            .any(|e| e.kind == hew_types::error::TypeErrorKind::ElementNoCopy
                && e.message.contains("fn(i64) -> i64")),
        "slicing a Vec of closures must be refused at type-check: {:#?}",
        tc_output.errors
    );
}

// ── Negative: gate allows supported element types ──────────────────────

#[test]
fn vec_index_supported_element_types_accepted() {
    // Scalar index on bool / char / narrow ints / i32 / i64 / isize / usize /
    // f32 / f64 / string / tuple / user-defined Named type must NOT fire.
    let out = lower(
        r"type UserRecord {
    x: i32;
}

fn pick_bool(xs: Vec<bool>, i: i64) -> bool {
    xs[i]
}

fn pick_char(xs: Vec<char>, i: i64) -> char {
    xs[i]
}

fn pick_i8(xs: Vec<i8>, i: i64) -> i8 {
    xs[i]
}

fn pick_u8(xs: Vec<u8>, i: i64) -> u8 {
    xs[i]
}

fn pick_i16(xs: Vec<i16>, i: i64) -> i16 {
    xs[i]
}

fn pick_u16(xs: Vec<u16>, i: i64) -> u16 {
    xs[i]
}

fn pick_i32(xs: Vec<i32>, i: i64) -> i32 {
    xs[i]
}

fn pick_i64(xs: Vec<i64>, i: i64) -> i64 {
    xs[i]
}

fn pick_isize(xs: Vec<isize>, i: i64) -> isize {
    xs[i]
}

fn pick_usize(xs: Vec<usize>, i: i64) -> usize {
    xs[i]
}

fn pick_f32(xs: Vec<f32>, i: i64) -> f32 {
    xs[i]
}

fn pick_f64(xs: Vec<f64>, i: i64) -> f64 {
    xs[i]
}

fn pick_string(xs: Vec<string>, i: i64) -> string {
    xs[i]
}

fn pick_named(xs: Vec<UserRecord>, i: i64) -> UserRecord {
    xs[i]
}

fn pick_tuple(xs: Vec<(i64, i64)>, i: i64) -> (i64, i64) {
    xs[i]
}

fn pick_duration(xs: Vec<duration>, i: i64) -> duration {
    xs[i]
}

fn pick_instant(xs: Vec<instant>, i: i64) -> instant {
    xs[i]
}
",
    );

    assert!(out.diagnostics.is_empty(), "{:?}", out.diagnostics);
    assert!(
        out.into_result().is_ok(),
        "supported element-type indexing must lower without fatal diagnostics"
    );
}

#[test]
fn vec_slice_supported_element_types_accepted() {
    // Range-slice on scalar widths, string, tuples, and named records/enums must NOT fire.
    let out = lower(
        r"type UserRecord {
    x: i32;
}

enum Colour {
    Red;
    Green;
}

fn slice_bool(xs: Vec<bool>) -> Vec<bool> {
    xs[0..2]
}

fn slice_char(xs: Vec<char>) -> Vec<char> {
    xs[0..2]
}

fn slice_i8(xs: Vec<i8>) -> Vec<i8> {
    xs[0..2]
}

fn slice_u16(xs: Vec<u16>) -> Vec<u16> {
    xs[0..2]
}

fn slice_i32(xs: Vec<i32>) -> Vec<i32> {
    xs[0..2]
}

fn slice_i64(xs: Vec<i64>) -> Vec<i64> {
    xs[0..2]
}

fn slice_isize(xs: Vec<isize>) -> Vec<isize> {
    xs[0..2]
}

fn slice_usize(xs: Vec<usize>) -> Vec<usize> {
    xs[0..2]
}

fn slice_f32(xs: Vec<f32>) -> Vec<f32> {
    xs[1..3]
}

fn slice_f64(xs: Vec<f64>) -> Vec<f64> {
    xs[1..3]
}

fn slice_string(xs: Vec<string>) -> Vec<string> {
    xs[2..4]
}

fn slice_tuple(xs: Vec<(i64, i64)>) -> Vec<(i64, i64)> {
    xs[0..1]
}

fn slice_named(xs: Vec<UserRecord>) -> Vec<UserRecord> {
    xs[0..1]
}

fn slice_enum(xs: Vec<Colour>) -> Vec<Colour> {
    xs[0..1]
}

fn slice_duration(xs: Vec<duration>) -> Vec<duration> {
    xs[0..1]
}

fn slice_instant(xs: Vec<instant>) -> Vec<instant> {
    xs[0..1]
}
",
    );

    assert!(out.diagnostics.is_empty(), "{:?}", out.diagnostics);
    assert!(
        out.into_result().is_ok(),
        "supported element-type range-slicing must lower without fatal diagnostics"
    );
}

fn check_limit(source: &str) {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty());
    let output = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == hew_types::error::TypeErrorKind::VecElementLimit),
        "{:?}",
        output.errors
    );
}

const UNIT_ELEM_DECLS: &str = r"        fn make_units() -> Vec<()> { [] }";

#[test]
fn vec_index_in_machine_transition_body_rejected() {
    check_limit(&format!(
        r"
{UNIT_ELEM_DECLS}

        machine M {{
            events {{
                Go;
                Reset;
            }}

            state Idle;
            state Done;
            on Go: Idle => .Done {{
                let xs: Vec<()> = make_units();
                let _: () = xs[0];
                .Done
            }}
            on Go: Done => .Done;
            on Reset: Done => .Idle;
            on Reset: Idle => .Idle;
        }}
        "
    ));
}

#[test]
fn vec_index_in_machine_transition_guard_rejected() {
    check_limit(&format!(
        r"
{UNIT_ELEM_DECLS}

        machine M {{
            events {{
                Go;
                Reset;
            }}

            state Idle;
            state Done;
            on Go: Idle => .Done when make_units()[0] == ();
            on Go: Idle => .Idle;
            on Go: Done => .Done;
            on Reset: Done => .Idle;
            on Reset: Idle => .Idle;
        }}
        "
    ));
}

#[test]
fn machine_state_entry_and_exit_accept_supported_indices() {
    let out = lower(
        r"fn make_bools() -> Vec<bool> {
    []
}

machine M {
    events {
        Go;
        Reset;
    }

    state Idle {
        entry {
            let xs: Vec<bool> = make_bools();
            let _: bool = xs[0];
        }
        exit {
            let xs: Vec<bool> = make_bools();
            let _: bool = xs[0];
        }
    }
    state Done;
    on Go: Idle => .Done;
    on Go: Done => .Done;
    on Reset: Done => .Idle;
    on Reset: Idle => .Idle;
}
",
    );

    assert!(out.diagnostics.is_empty(), "{:?}", out.diagnostics);
}
