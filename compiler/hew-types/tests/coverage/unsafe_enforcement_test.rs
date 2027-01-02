use crate::common;

use common::typecheck_isolated as typecheck;
use hew_types::error::TypeErrorKind;

#[test]
fn extern_call_requires_unsafe() {
    let source = r#"
extern "C" {
    fn abs(n: i64) -> i64;
}

fn main() {
    let result = abs(-42);
}
"#;
    let output = typecheck(source);
    assert!(
        output.errors.iter().any(|error| {
            matches!(
                error.kind,
                TypeErrorKind::UnsafeOperationRequiresBlock { .. }
            ) && error.message.contains("`abs`")
        }),
        "expected explicit unsafe-call diagnostic, got: {:?}",
        output.errors
    );
}
