//! Fail-closed tests for typed owned-resource result contracts.
//!
//! The included source is the exact parser used by `hew-types/build.rs`, so
//! these tests exercise the generated-table admission boundary rather than a
//! parallel test parser.

#![allow(dead_code, reason = "the included parser carries build-only helpers")]

include!(concat!(
    env!("CARGO_MANIFEST_DIR"),
    "/../hew-mir/build_support/ownership_contract_parse.rs"
));

const VALID_SYNTHETIC_RESOURCE: &str = r#"
[[ownership.contracts]]
symbol = "example_socket_close"
result = "none"
params = ["consume"]
resource-param-types = ["example.io.Socket"]
release-symbol = ""
discharge-depth = "none"

[[ownership.contracts]]
symbol = "example_socket_open"
result = "fresh"
params = []
resource-result-type = "example.io.Socket"
release-symbol = "example_socket_close"
discharge-depth = "shallow"
result-retention = "resource-transfer"
result-retention-basis = "synthetic constructor returns one close token"
"#;

const VALID_SYNTHETIC_BYTES: &str = r#"
[[ownership.contracts]]
symbol = "example_string_to_bytes"
result = "fresh"
params = ["borrow"]
release-symbol = "example_bytes_drop"
discharge-depth = "shallow"
result-retention = "transferred"
"#;

#[test]
fn qualified_resource_result_joins_exact_consuming_release() {
    let rows = parse_ownership_contracts(VALID_SYNTHETIC_RESOURCE);
    assert_eq!(
        rows["example_socket_open"].resource_result_type.as_deref(),
        Some("example.io.Socket")
    );
    assert_eq!(
        rows["example_socket_open"].release_symbol,
        "example_socket_close"
    );
}

#[test]
#[should_panic]
fn unqualified_resource_result_fails_closed() {
    let _ =
        parse_ownership_contracts(&VALID_SYNTHETIC_RESOURCE.replace("example.io.Socket", "Socket"));
}

#[test]
#[should_panic]
fn malformed_resource_result_fails_closed() {
    let _ = parse_ownership_contracts(&VALID_SYNTHETIC_RESOURCE.replace(
        "resource-result-type = \"example.io.Socket\"",
        "resource-result-type = 42",
    ));
}

#[test]
#[should_panic]
fn resource_result_on_borrowed_row_fails_closed() {
    let _ = parse_ownership_contracts(&VALID_SYNTHETIC_RESOURCE.replace(
        "symbol = \"example_socket_open\"\nresult = \"fresh\"",
        "symbol = \"example_socket_open\"\nresult = \"borrowed\"",
    ));
}

#[test]
#[should_panic]
fn resource_result_with_missing_release_row_fails_closed() {
    let _ = parse_ownership_contracts(&VALID_SYNTHETIC_RESOURCE.replace(
        "release-symbol = \"example_socket_close\"\ndischarge-depth = \"shallow\"",
        "release-symbol = \"example_socket_drop\"\ndischarge-depth = \"shallow\"",
    ));
}

#[test]
#[should_panic]
fn resource_result_with_mismatched_release_nominal_fails_closed() {
    let _ = parse_ownership_contracts(&VALID_SYNTHETIC_RESOURCE.replacen(
        "resource-param-types = [\"example.io.Socket\"]",
        "resource-param-types = [\"example.io.Pipe\"]",
        1,
    ));
}

#[test]
fn resource_result_without_retention_proof_stays_unmeasured() {
    let rows = parse_ownership_contracts(
        &VALID_SYNTHETIC_RESOURCE
            .replace("result-retention = \"resource-transfer\"\n", "")
            .replace(
                "result-retention-basis = \"synthetic constructor returns one close token\"\n",
                "",
            ),
    );
    assert!(rows["example_socket_open"].result_retention.is_empty());
}

#[test]
#[should_panic]
fn resource_transfer_without_body_basis_fails_closed() {
    let _ = parse_ownership_contracts(&VALID_SYNTHETIC_RESOURCE.replace(
        "result-retention-basis = \"synthetic constructor returns one close token\"\n",
        "",
    ));
}

#[test]
fn transferred_non_resource_result_is_preserved_by_the_build_parser() {
    let rows = parse_ownership_contracts(VALID_SYNTHETIC_BYTES);
    assert_eq!(
        rows["example_string_to_bytes"].result_retention,
        "transferred"
    );
}

#[test]
fn owned_result_keeps_release_obligations_without_claiming_freshness() {
    let source = VALID_SYNTHETIC_BYTES.replace("result = \"fresh\"", "result = \"owned\"");
    let rows = parse_ownership_contracts(&source);
    assert_eq!(rows["example_string_to_bytes"].result, "owned");
    for invalid in [
        source.replace("result-retention = \"transferred\"", ""),
        source.replace(
            "release-symbol = \"example_bytes_drop\"",
            "release-symbol = \"\"",
        ),
        source.replace(
            "discharge-depth = \"shallow\"",
            "discharge-depth = \"none\"",
        ),
        source.replace(
            "result-retention = \"transferred\"",
            "result-retention = \"shared-refcount\"",
        ),
    ] {
        assert!(std::panic::catch_unwind(|| parse_ownership_contracts(&invalid)).is_err());
    }
}

#[test]
#[should_panic]
fn malformed_non_resource_retention_fails_closed() {
    let _ = parse_ownership_contracts(&VALID_SYNTHETIC_BYTES.replace(
        "result-retention = \"transferred\"",
        "result-retention = \"callee-keeps-alias\"",
    ));
}

// The generated table interpolates resource-param-types, resource-result-type,
// and release-symbol straight into `"..."` Rust string literals
// (`generate_ffi_ownership_table`); an unescaped `"` or `\` in any of the
// three would corrupt the generated source rather than fail the build
// cleanly. These six tests pin each field rejecting each character.

#[test]
#[should_panic]
fn resource_param_types_quote_fails_closed() {
    let _ = parse_ownership_contracts(&VALID_SYNTHETIC_RESOURCE.replace(
        "resource-param-types = [\"example.io.Socket\"]",
        "resource-param-types = [\"example.io.Soc\"ket\"]",
    ));
}

#[test]
#[should_panic]
fn resource_param_types_backslash_fails_closed() {
    let _ = parse_ownership_contracts(&VALID_SYNTHETIC_RESOURCE.replace(
        "resource-param-types = [\"example.io.Socket\"]",
        "resource-param-types = [\"example.io.Soc\\ket\"]",
    ));
}

#[test]
#[should_panic]
fn resource_result_type_quote_fails_closed() {
    let _ = parse_ownership_contracts(&VALID_SYNTHETIC_RESOURCE.replace(
        "resource-result-type = \"example.io.Socket\"",
        "resource-result-type = \"example.io.Soc\"ket\"",
    ));
}

#[test]
#[should_panic]
fn resource_result_type_backslash_fails_closed() {
    let _ = parse_ownership_contracts(&VALID_SYNTHETIC_RESOURCE.replace(
        "resource-result-type = \"example.io.Socket\"",
        "resource-result-type = \"example.io.Soc\\ket\"",
    ));
}

#[test]
#[should_panic]
fn release_symbol_quote_fails_closed() {
    let _ = parse_ownership_contracts(&VALID_SYNTHETIC_RESOURCE.replace(
        "release-symbol = \"example_socket_close\"",
        "release-symbol = \"example_sock\"et_close\"",
    ));
}

#[test]
#[should_panic]
fn release_symbol_backslash_fails_closed() {
    let _ = parse_ownership_contracts(&VALID_SYNTHETIC_RESOURCE.replace(
        "release-symbol = \"example_socket_close\"",
        "release-symbol = \"example_sock\\et_close\"",
    ));
}

const VALID_SYNTHETIC_EFFECTS: &str = r#"
[[ownership.contracts]]
symbol = "example_poll"
call-effects = "unwind-free"

[[ownership.contracts]]
symbol = "example_frame_alloc"
result = "fresh"
params = ["borrow"]
release-symbol = "example_frame_free"
discharge-depth = "shallow"
call-effects = "returns"
"#;

#[test]
fn a_row_answers_call_effects_with_or_without_ownership() {
    let rows = parse_ownership_contracts(VALID_SYNTHETIC_EFFECTS);
    assert!(!rows["example_poll"].has_ownership());
    assert_eq!(rows["example_poll"].call_effects, "unwind-free");
    assert!(rows["example_frame_alloc"].has_ownership());
    assert_eq!(rows["example_frame_alloc"].call_effects, "returns");
}

#[test]
fn an_effects_only_row_carries_no_ownership_axis() {
    for axis in [
        "params = [\"borrow\"]",
        "discharge-depth = \"none\"",
        "release-symbol = \"example_frame_free\"",
        "result-retention = \"transferred\"",
        "resource-result-type = \"example.io.Socket\"",
    ] {
        let invalid = VALID_SYNTHETIC_EFFECTS.replacen(
            "call-effects = \"unwind-free\"",
            &format!("call-effects = \"unwind-free\"\n{axis}"),
            1,
        );
        assert!(
            std::panic::catch_unwind(|| parse_ownership_contracts(&invalid)).is_err(),
            "{axis}"
        );
    }
}

#[test]
#[should_panic]
fn unknown_call_effects_fail_closed() {
    let _ = parse_ownership_contracts(
        &VALID_SYNTHETIC_EFFECTS.replace("\"unwind-free\"", "\"readnone\""),
    );
}

#[test]
#[should_panic]
fn a_row_answering_nothing_fails_closed() {
    let _ = parse_ownership_contracts(
        &VALID_SYNTHETIC_EFFECTS.replace("call-effects = \"unwind-free\"\n", ""),
    );
}

#[test]
#[should_panic]
fn an_effects_only_row_is_no_release_contract() {
    let _ = parse_ownership_contracts(&VALID_SYNTHETIC_RESOURCE.replace(
        "symbol = \"example_socket_close\"\nresult = \"none\"\nparams = [\"consume\"]\nresource-param-types = [\"example.io.Socket\"]\nrelease-symbol = \"\"\ndischarge-depth = \"none\"",
        "symbol = \"example_socket_close\"\ncall-effects = \"returns\"",
    ));
}

/// The generated tables keep the answers apart: a compiler-emitted poll that
/// answers only call effects reaches codegen and confers no ownership
/// contract.
#[test]
fn an_effects_only_row_generates_no_ownership_contract() {
    let symbol = "hew_coro_state_is_cancelled";
    assert!(!hew_types::ffi_contracts::extern_ownership_contract(symbol).is_contract());
    assert!(hew_types::ffi_contracts::runtime_call_effects(symbol).is_some());
}
