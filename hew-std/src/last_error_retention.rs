//! Who owns the buffer a hew-std `*_last_error` export hands back
//! (hew-lang/hew#2828).
//!
//! The hew-runtime half of the family — `hew_process_last_error`,
//! `hew_stream_last_error`, and the `hew_last_error` counterfactual that proves
//! the probes discriminate a borrow from a transfer — is measured by
//! `hew-runtime/tests/last_error_result_retention.rs`. That file carries the
//! full argument for the legacy instrument. JSON/YAML use managed handles
//! and additionally preserve embedded NUL text after the slot changes or clears.
//!
//! R1 (two live results are distinct allocations), R2 (releasing one result
//! leaves its sibling readable, so each is an independent owner) and R3 (the
//! slot survives the caller's release) together say the returned string is the
//! caller's to release and nothing here retains a pointer into it.
//!
//! Each symbol names its own inducer. The slots are backed by
//! [`hew_runtime::parse_error_slot`]; some tests drive that public storage
//! directly and others invoke a public entry point. All of them are
//! deterministic and free of I/O.
//!
//! The three handle-scoped QUIC variants (`hew_quic_endpoint_last_error`,
//! `hew_quic_conn_last_error`, `hew_quic_stream_last_error`) require live
//! transport state, so their real loopback R1/R2/R3 proofs live in
//! `quic/string_result_retention.rs` rather than this I/O-free family module.

use crate::test_string::ManagedString;
use hew_cabi::string::{string_as_str, string_release, HewString};
use hew_runtime::parse_error_slot::{set_error, ErrorSlotKind};

/// The diagnostic `xml` records once its inducer runs.
const XML_PARSE_ERROR: &str = "xml: parse error";

/// Run R1/R2/R3 against one `-> string` export and assert the returned buffer
/// is transferred to the caller.
///
/// `induce` runs before every read, so a slot that clears on read and a slot
/// that clones on read are measured on the same terms. `expected` is the
/// message the export must report once `induce` has run.
fn assert_result_is_transferred(
    symbol: &str,
    induce: &dyn Fn(),
    expected: &str,
    call: unsafe extern "C" fn() -> *mut HewString,
) {
    induce();
    // SAFETY: the export takes no arguments and returns one managed owner.
    let first = unsafe { call() };
    induce();
    // SAFETY: as above.
    let second = unsafe { call() };
    assert!(
        !first.is_null() && !second.is_null(),
        "{symbol}: expected a message"
    );

    // R1 — both results are live at once, so a shared address would mean the
    // export hands out a borrow into storage it keeps.
    assert_ne!(
        first, second,
        "{symbol}: two live results share an address, so the export does not \
         allocate a fresh buffer per call"
    );

    // SAFETY: `first` is a live managed owner held by this test.
    let text = unsafe { string_as_str(first) }.to_owned();
    assert_eq!(
        text, expected,
        "{symbol}: the export must report the message its slot holds"
    );

    // R2 — each result is an independent owner, so releasing one leaves its
    // sibling readable.
    // SAFETY: both results are live owners held by this test.
    unsafe {
        string_release(first);
        assert_eq!(
            string_as_str(second),
            expected,
            "{symbol}: releasing one result disturbed its sibling, so the two \
             results share one owner"
        );
    }

    // R3 — release the second owner through the release symbol the contract
    // names (`hew_string_drop`), then read again: the slot must be untouched.
    // SAFETY: `second` is live and solely owned.
    unsafe { string_release(second) };
    induce();
    // SAFETY: as above.
    let third = unsafe { call() };
    assert!(
        !third.is_null(),
        "{symbol}: the slot did not survive the release"
    );
    // SAFETY: `third` is a live managed owner.
    unsafe {
        assert_eq!(
            string_as_str(third),
            text,
            "{symbol}: the message changed after the caller released an earlier \
             result, so the export retained a pointer into the freed buffer"
        );
        string_release(third);
    }
}

/// Probe an export whose message lives in the shared
/// [`hew_runtime::parse_error_slot`] storage.
fn assert_slot_backed_result_is_transferred(
    symbol: &str,
    slot: ErrorSlotKind,
    call: unsafe extern "C" fn() -> *mut HewString,
) {
    let message = format!("hew-2828-oracle: {symbol}");
    let induce = || set_error(slot, message.clone());
    assert_result_is_transferred(symbol, &induce, &message, call);
}

#[test]
fn tls_last_error_result_is_transferred() {
    assert_slot_backed_result_is_transferred(
        "hew_tls_last_error",
        ErrorSlotKind::Tls,
        crate::tls::hew_tls_last_error,
    );
}

#[test]
fn smtp_last_error_result_is_transferred() {
    assert_slot_backed_result_is_transferred(
        "hew_smtp_last_error",
        ErrorSlotKind::Smtp,
        crate::smtp::hew_smtp_last_error,
    );
}

/// Managed diagnostics keep complete text after the slot changes or clears.
fn assert_managed_error_is_transferred(
    slot: ErrorSlotKind,
    call: extern "C" fn() -> *mut hew_cabi::string::HewString,
    release: unsafe extern "C" fn(*mut hew_cabi::string::HewString),
) {
    use hew_runtime::parse_error_slot::clear_error;

    let message = "parse diagnostic: clé\0雪\0tail";
    set_error(slot, message.to_owned());
    let first = call();
    let second = call();
    assert!(!first.is_null());
    assert_ne!(first, second);
    // SAFETY: the exports return independent managed owners.
    unsafe {
        assert_eq!(string_as_str(first), message);
        release(first);
        assert_eq!(string_as_str(second), message);
        let third = call();
        set_error(slot, "replacement diagnostic".to_owned());
        let replacement = call();
        clear_error(slot);
        let empty = call();
        assert!(empty.is_null());
        assert_eq!(string_as_str(second), message);
        assert_eq!(string_as_str(third), message);
        assert_eq!(string_as_str(replacement), "replacement diagnostic");
        release(second);
        release(third);
        release(replacement);
        release(empty);
    }
}

#[test]
fn json_last_error_result_is_transferred() {
    assert_managed_error_is_transferred(
        ErrorSlotKind::Json,
        crate::json::hew_json_last_error,
        crate::json::hew_json_string_free,
    );
}

#[test]
fn toml_last_error_result_is_transferred() {
    assert_slot_backed_result_is_transferred(
        "hew_toml_last_error",
        ErrorSlotKind::Toml,
        crate::toml::hew_toml_last_error,
    );
}

#[test]
fn yaml_last_error_result_is_transferred() {
    assert_managed_error_is_transferred(
        ErrorSlotKind::Yaml,
        crate::yaml::hew_yaml_last_error,
        crate::yaml::hew_yaml_string_free,
    );
}

#[test]
fn quic_last_error_result_is_transferred() {
    assert_slot_backed_result_is_transferred(
        "hew_quic_last_error",
        ErrorSlotKind::Quic,
        crate::quic::hew_quic_last_error,
    );
}

/// `xml` records parse errors via `parse_error_slot`; verify through the entry point.
#[test]
fn xml_last_error_result_is_transferred() {
    let document = ManagedString::new("<unclosed>");
    let induce = || {
        // SAFETY: `document` owns a live managed string for the call.
        unsafe { crate::xml::hew_xml_parse(document.as_ptr()) };
    };
    assert_result_is_transferred(
        "hew_xml_last_error",
        &induce,
        XML_PARSE_ERROR,
        crate::xml::hew_xml_last_error,
    );
}

/// `msgpack` records codec errors via `parse_error_slot`; verify through the entry point.
#[test]
fn msgpack_last_error_result_is_transferred() {
    let induce = || {
        // SAFETY: a null triple is an accepted input; the export records the
        // error and returns an empty string without dereferencing it.
        let empty = unsafe { crate::msgpack::hew_msgpack_to_json_hew(std::ptr::null()) };
        assert!(empty.is_null(), "a rejected buffer reports no JSON text");
    };
    assert_result_is_transferred(
        "hew_msgpack_last_error",
        &induce,
        "msgpack: invalid input buffer",
        crate::msgpack::hew_msgpack_last_error,
    );
}

#[test]
fn http_last_error_result_is_transferred() {
    assert_managed_error_is_transferred(
        ErrorSlotKind::Http,
        crate::http::client::hew_http_last_error,
        hew_runtime::string::hew_string_drop,
    );
}

#[test]
fn url_last_error_result_is_transferred() {
    let invalid = ManagedString::new("not a url");
    let induce = || {
        // SAFETY: `invalid` owns a live managed string for the call.
        let handle = unsafe { crate::url::hew_url_parse(invalid.as_ptr()) };
        assert!(handle.is_null(), "invalid URL must fail parse");
    };
    assert_result_is_transferred(
        "hew_url_last_error",
        &induce,
        "relative URL without a base",
        crate::url::hew_url_last_error,
    );
}

#[test]
fn password_last_error_result_is_transferred() {
    let pw = ManagedString::new("password");
    let induce = || {
        // SAFETY: `pw` owns a live managed string for the call.
        let handle = unsafe { crate::password::hew_password_hash_custom(pw.as_ptr(), -1) };
        assert!(handle.is_null(), "negative cost must fail hash_custom");
    };
    assert_result_is_transferred(
        "hew_password_last_error",
        &induce,
        "password cost -1 must be a positive integer",
        crate::password::hew_password_last_error,
    );
}

#[test]
fn jwt_last_error_result_is_transferred() {
    let induce = || {
        set_error(
            ErrorSlotKind::Jwt,
            "3:hew-2828-oracle: hew_jwt_last_error".to_owned(),
        );
    };
    assert_result_is_transferred(
        "hew_jwt_last_error",
        &induce,
        "hew-2828-oracle: hew_jwt_last_error",
        crate::jwt::hew_jwt_last_error,
    );
}

#[test]
fn dns_last_error_result_is_transferred() {
    let induce = || {
        // SAFETY: null is canonical empty host; rejected immediately with no I/O.
        let result = unsafe { crate::dns::hew_dns_lookup_host(std::ptr::null()) };
        assert!(result.is_null(), "empty host must fail lookup_host");
    };
    assert_result_is_transferred(
        "hew_dns_last_error",
        &induce,
        "dns: hostname is empty",
        crate::dns::hew_dns_last_error,
    );
}

fn take_managed_error(ptr: *mut HewString) -> String {
    if ptr.is_null() {
        return String::new();
    }
    // SAFETY: `ptr` is a live managed string returned by a `*_last_error` export.
    let text = unsafe { string_as_str(ptr) }.to_owned();
    // SAFETY: caller owns `ptr` and releases it once.
    unsafe { string_release(ptr) };
    text
}

fn assert_migrated_slots_survive_worker_migration() {
    crate::net_error_slot_test_support::across_workers(
        || {
            let bad_xml = ManagedString::new("<unclosed>");
            let bad_url = ManagedString::new("not a url");
            let pw = ManagedString::new("password");
            let plain = ManagedString::new("hello");
            let mut short_key = [0x11_u8; 4];
            let key_triple = hew_runtime::bytes::BytesTriple {
                ptr: short_key.as_mut_ptr(),
                offset: 0,
                len: 4,
            };
            // SAFETY: all managed strings and triples remain live for their calls.
            unsafe {
                assert!(crate::xml::hew_xml_parse(bad_xml.as_ptr()).is_null());
                let _ = crate::compress::hew_gzip_decompress_hew(std::ptr::null(), -5);
                assert!(crate::url::hew_url_parse(bad_url.as_ptr()).is_null());
                assert!(crate::password::hew_password_hash_custom(pw.as_ptr(), -1).is_null());
                let _ = crate::crypto::hew_random_bytes_hew(-1);
                assert!(crate::encrypt::hew_encrypt_try_open_hew(
                    &raw const key_triple,
                    &raw const key_triple,
                )
                .is_null());
                assert!(crate::encrypt::hew_encrypt_try_seal_base64_hew(
                    &raw const key_triple,
                    plain.as_ptr(),
                )
                .is_null());
            }
        },
        || {
            assert_eq!(
                take_managed_error(crate::xml::hew_xml_last_error()),
                XML_PARSE_ERROR
            );
            assert_eq!(crate::compress::hew_compress_last_error_kind(), 1);
            assert_eq!(crate::compress::hew_compress_last_error_limit(), -5);
            assert!(
                take_managed_error(crate::compress::hew_compress_last_error_hew())
                    .contains("non-negative")
            );
            assert_eq!(crate::compress::hew_compress_last_error_kind(), 0);

            assert_eq!(
                take_managed_error(crate::url::hew_url_last_error()),
                "relative URL without a base"
            );
            assert_eq!(crate::password::hew_password_last_error_kind(), 2);
            assert!(
                take_managed_error(crate::password::hew_password_last_error())
                    .contains("positive integer")
            );

            assert_eq!(
                crate::crypto::hew_random_last_error_code(),
                crate::crypto::HEW_RANDOM_NEGATIVE_LEN
            );
            assert_eq!(
                crate::crypto::hew_random_last_error_code(),
                crate::crypto::HEW_RANDOM_OK
            );

            assert_eq!(
                crate::encrypt::hew_encrypt_last_open_error_code(),
                crate::encrypt::HewEncryptError::ShortCiphertext as i32
            );
            assert_eq!(
                crate::encrypt::hew_encrypt_last_open_error_code(),
                crate::encrypt::HewEncryptError::None as i32
            );
            assert_eq!(
                crate::encrypt::hew_encrypt_last_seal_error_code(),
                crate::encrypt::HewEncryptError::InvalidKey as i32
            );
            assert_eq!(
                crate::encrypt::hew_encrypt_last_seal_error_code(),
                crate::encrypt::HewEncryptError::None as i32
            );
        },
    );
}

fn assert_migrated_slots_isolate_actors() {
    use crate::net_error_slot_test_support::{spawn_error_slot_test_actor, with_actor_context};

    let actor_a = spawn_error_slot_test_actor();
    let actor_b = spawn_error_slot_test_actor();
    assert!(!actor_a.is_null() && !actor_b.is_null());

    with_actor_context(actor_a, || {
        let bad_url = ManagedString::new("not a url");
        let bad_xml = ManagedString::new("<unclosed>");
        let pw = ManagedString::new("pw");
        let plain = ManagedString::new("hello");
        let mut short_key = [0x11_u8; 4];
        let key_triple = hew_runtime::bytes::BytesTriple {
            ptr: short_key.as_mut_ptr(),
            offset: 0,
            len: 4,
        };
        // SAFETY: managed strings and triples remain live for their calls.
        unsafe {
            assert!(crate::url::hew_url_parse(bad_url.as_ptr()).is_null());
            assert!(crate::xml::hew_xml_parse(bad_xml.as_ptr()).is_null());
            assert!(crate::password::hew_password_hash_custom(pw.as_ptr(), -1).is_null());
            let _ = crate::compress::hew_gzip_decompress_hew(std::ptr::null(), -3);
            let _ = crate::crypto::hew_random_bytes_hew(-1);
            assert!(crate::encrypt::hew_encrypt_try_open_hew(
                &raw const key_triple,
                &raw const key_triple,
            )
            .is_null());
            assert!(crate::encrypt::hew_encrypt_try_seal_base64_hew(
                &raw const key_triple,
                plain.as_ptr(),
            )
            .is_null());
        }
    });

    with_actor_context(actor_b, || {
        assert!(crate::url::hew_url_last_error().is_null());
        assert!(crate::xml::hew_xml_last_error().is_null());
        assert_eq!(crate::password::hew_password_last_error_kind(), 0);
        assert_eq!(crate::compress::hew_compress_last_error_kind(), 0);
        assert_eq!(
            crate::crypto::hew_random_last_error_code(),
            crate::crypto::HEW_RANDOM_OK
        );
        assert_eq!(
            crate::encrypt::hew_encrypt_last_open_error_code(),
            crate::encrypt::HewEncryptError::None as i32
        );
        assert_eq!(
            crate::encrypt::hew_encrypt_last_seal_error_code(),
            crate::encrypt::HewEncryptError::None as i32
        );
    });

    with_actor_context(actor_a, || {
        assert_eq!(
            take_managed_error(crate::url::hew_url_last_error()),
            "relative URL without a base"
        );
        assert_eq!(
            take_managed_error(crate::xml::hew_xml_last_error()),
            XML_PARSE_ERROR
        );
        assert_eq!(crate::password::hew_password_last_error_kind(), 2);
        assert_eq!(crate::compress::hew_compress_last_error_kind(), 1);
        assert_eq!(
            crate::crypto::hew_random_last_error_code(),
            crate::crypto::HEW_RANDOM_NEGATIVE_LEN
        );
        assert_eq!(
            crate::encrypt::hew_encrypt_last_open_error_code(),
            crate::encrypt::HewEncryptError::ShortCiphertext as i32
        );
        assert_eq!(
            crate::encrypt::hew_encrypt_last_seal_error_code(),
            crate::encrypt::HewEncryptError::InvalidKey as i32
        );
    });

    // SAFETY: both test actors were spawned above and are unscheduled.
    unsafe {
        hew_runtime::actor::hew_actor_stop(actor_a);
        hew_runtime::actor::hew_actor_stop(actor_b);
        assert_eq!(hew_runtime::actor::hew_actor_free(actor_a), 0);
        assert_eq!(hew_runtime::actor::hew_actor_free(actor_b), 0);
    }
}

/// Every migrated std error slot (`xml`, `compress`, `url`, `password`,
/// `crypto`, `encrypt` open/seal) must follow its actor across OS worker
/// threads and remain isolated between two actors sharing one worker thread.
#[test]
fn migrated_std_error_slots_survive_worker_migration_and_isolate_actors() {
    crate::net_error_slot_test_support::run_in_isolated_test_process(
        "last_error_retention::migrated_std_error_slots_survive_worker_migration_and_isolate_actors",
        &[],
        || {
            let _runtime = crate::net_error_slot_test_support::NetErrorSlotRuntimeGuard::new();
            assert_migrated_slots_survive_worker_migration();
            assert_migrated_slots_isolate_actors();
        },
    );
}
