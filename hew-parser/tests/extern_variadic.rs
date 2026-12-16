//! C variadic extern declarations: `fn printf(fmt: *const u8, ...) -> i32;`.
//!
//! The marker is C's `...` after a comma, closing a parameter list with at
//! least one named parameter. The retired bare `..` spelling, a missing comma
//! and a marker with no named parameter are refused with the canonical form.

use hew_parser::{
    ast::{ExternFnDecl, Item},
    parse,
};

fn only_extern_fn(src: &str) -> ExternFnDecl {
    let result = parse(src);
    assert!(
        result.errors.is_empty(),
        "unexpected parse errors for `{src}`: {:#?}",
        result.errors
    );
    let item = result
        .program
        .items
        .into_iter()
        .next()
        .expect("expected one item")
        .0;
    let Item::ExternBlock(mut block) = item else {
        panic!("expected Item::ExternBlock, got {item:?}");
    };
    block.functions.remove(0)
}

fn single_error(src: &str) -> hew_parser::ParseError {
    let result = parse(src);
    assert_eq!(
        result.errors.len(),
        1,
        "expected one parse error for `{src}`, got {:#?}",
        result.errors
    );
    result.errors.into_iter().next().unwrap()
}

#[test]
fn variadic_extern_accepts_comma_ellipsis() {
    let printf = only_extern_fn("extern \"C\" { fn printf(fmt: *const u8, ...) -> i32; }");
    assert!(printf.is_variadic);
    assert_eq!(printf.params.len(), 1);
    assert_eq!(printf.params[0].name.to_string(), "fmt");

    let two = only_extern_fn(
        "extern \"C\" { fn snprintf(buf: *mut u8, size: usize, fmt: *const u8, ...) -> i32; }",
    );
    assert!(two.is_variadic);
    assert_eq!(two.params.len(), 3);

    let fixed = only_extern_fn("extern \"C\" { fn puts(s: *const u8) -> i32; }");
    assert!(!fixed.is_variadic);
}

#[test]
fn variadic_extern_refuses_retired_dotdot_marker() {
    for (src, fixed) in [
        (
            "extern \"C\" { fn printf(fmt: *const u8 ..) -> i32; }",
            "extern \"C\" { fn printf(fmt: *const u8, ...) -> i32; }",
        ),
        (
            "extern \"C\" { fn printf(fmt: *const u8, ..) -> i32; }",
            "extern \"C\" { fn printf(fmt: *const u8, ...) -> i32; }",
        ),
    ] {
        let error = single_error(src);
        assert!(
            error.message.contains("written `...`"),
            "unexpected message for `{src}`: {}",
            error.message
        );
        let [fix] = error.fixes.as_slice() else {
            panic!("expected one fix for `{src}`, got {:#?}", error.fixes);
        };
        let [edit] = fix.edits.as_slice() else {
            panic!("expected one edit, got {:#?}", fix.edits);
        };
        let mut repaired = src.to_string();
        repaired.replace_range(edit.span.start..edit.span.end, &edit.new_text);
        assert_eq!(repaired, fixed);
        assert!(parse(&repaired).errors.is_empty());
    }
}

#[test]
fn variadic_extern_requires_comma_before_ellipsis() {
    let src = "extern \"C\" { fn printf(fmt: *const u8 ...) -> i32; }";
    let error = single_error(src);
    assert!(
        error.message.contains("expected `,` before `...`"),
        "unexpected message: {}",
        error.message
    );
    let edit = &error.fixes[0].edits[0];
    let mut repaired = src.to_string();
    repaired.replace_range(edit.span.start..edit.span.end, &edit.new_text);
    assert_eq!(
        repaired,
        "extern \"C\" { fn printf(fmt: *const u8, ...) -> i32; }"
    );
}

#[test]
fn variadic_extern_requires_a_named_parameter() {
    let error = single_error("extern \"C\" { fn anything(...) -> i32; }");
    assert!(
        error
            .message
            .contains("needs a named parameter before `...`"),
        "unexpected message: {}",
        error.message
    );
}

#[test]
fn ellipsis_is_not_a_parameter_outside_extern_blocks() {
    let result = parse("fn f(x: i32, ...) -> i32 { x }");
    assert!(
        !result.errors.is_empty(),
        "an ordinary function must not accept a variadic marker"
    );
}
