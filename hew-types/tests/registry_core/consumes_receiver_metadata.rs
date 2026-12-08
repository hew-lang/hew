//! Receiver-consumption authority tests (FE-F5).
//!
//! Receiver consumption is determined solely by `FnSig.consumes_receiver` of
//! the selected method `DefId` (plus `resource_close` for canonical resource
//! discharge). A consuming trait method of the same name must not taint a
//! selected borrowing inherent method.

use crate::common;

use common::typecheck as typecheck_inline;
use hew_types::check::MethodCallRewrite;
use hew_types::error::TypeErrorKind;

#[test]
fn selected_borrowing_inherent_method_is_not_tainted_by_consuming_trait() {
    let output = typecheck_inline(
        r#"trait Take {
    fn peek(consume self) -> i64;
}

#[resource]
type Handle {
    v: i64;
}

impl Handle {
    fn peek(self) -> i64 {
        self.v
    }

    fn close(consume self) {}
}

impl Take for Handle {
    fn peek(consume self) -> i64 {
        let out = self.v + 100;
        self.close();
        out
    }
}

fn main() {
    let h = Handle { v: 3 };
    let a = h.peek();
    let b = h.peek();
    println(a + b);
    h.close();
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "borrowing inherent `peek(self)` must not inherit `consume self` from `Take::peek`: {:?}",
        output.errors,
    );
}

#[test]
fn selected_consuming_trait_method_moves_affine_receiver() {
    let output = typecheck_inline(
        r#"trait Sink {
    fn drain(consume self);
}

#[resource]
type Bucket {
    tag: string;
}

impl Bucket {
    fn close(consume self) {}
}

impl Sink for Bucket {
    fn drain(consume self) {
        self.close();
    }
}

fn main() {
    let b = Bucket { tag: "x" };
    b.drain();
    b.drain();
}
"#,
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UseAfterMove),
        "selected consuming trait method must move an affine receiver: {:?}",
        output.errors,
    );
}

#[test]
fn selected_consuming_method_rewrite_carries_consumes_receiver() {
    let source = r#"trait Sink {
    fn drain(consume self);
}

type Bucket {
    tag: string;
}

impl Sink for Bucket {
    fn drain(consume self) {}
}

fn main() {
    let b = Bucket { tag: "x" };
    b.drain();
}
"#;
    let output = typecheck_inline(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);

    let call_start = source.find("b.drain()").expect("root call is in source");
    let call_end = call_start + "b.drain()".len();
    let consuming_rewrites: Vec<_> = output
        .method_call_rewrites
        .iter()
        .filter(|(key, rewrite)| {
            key.module_idx == 0
                && matches!(
                    rewrite,
                    MethodCallRewrite::RewriteToFunction {
                        consumes_receiver: true,
                        ..
                    }
                )
        })
        .collect();
    assert_eq!(
        consuming_rewrites.len(),
        1,
        "expected one root consuming method rewrite; got {consuming_rewrites:?}",
    );
    let key = consuming_rewrites[0].0;
    assert!(
        key.start <= call_start && call_end <= key.end,
        "expected rewrite span to cover `b.drain()` at {call_start}..{call_end}; got {key:?}",
    );
}
