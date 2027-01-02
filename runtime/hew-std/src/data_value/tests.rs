use super::*;
use crate::managed_tree::tests::{layout as managed_layout, Capture};
use crate::test_string::ManagedString;
use hew_cabi::managed::{HewManagedValueDescriptor, HewManagedWalkKind, HEAP_EXCEEDED};
use hew_runtime::owned_value_budget::ValueOwner;

const JSON: i32 = 0;
const YAML: i32 = 1;
const TOML: i32 = 2;

pub(crate) fn live_boxes() -> usize {
    LIVE_VALUE_BOXES.with(std::cell::Cell::get)
}

fn parse(text: &str, format: i32) -> *mut HewDataValue {
    let text = ManagedString::new(text);
    // SAFETY: text is a live managed string.
    unsafe { hew_data_parse(text.as_ptr(), format) }
}

unsafe fn take(text: *mut HewString) -> String {
    // SAFETY: the caller transfers one managed owner, read before release.
    unsafe {
        let copy = string_as_str(text).to_owned();
        string_release(text);
        copy
    }
}

fn last_error() -> String {
    // SAFETY: the accessor returns an owned string.
    unsafe { take(hew_data_last_error()) }
}

unsafe fn set(object: *mut HewDataValue, key: &str, child: *mut HewDataValue) -> i32 {
    let key = ManagedString::new(key);
    let mut status = -1;
    // SAFETY: the caller lends the object and transfers the child.
    unsafe { hew_data_object_set_checked(object, key.as_ptr(), child, &raw mut status) };
    status
}

unsafe fn push(array: *mut HewDataValue, child: *mut HewDataValue) -> i32 {
    let mut status = -1;
    // SAFETY: the caller lends the array and transfers the child.
    unsafe { hew_data_array_push_checked(array, child, &raw mut status) };
    status
}

unsafe fn field(object: *const HewDataValue, key: &str) -> *mut HewDataValue {
    let key = ManagedString::new(key);
    // SAFETY: the caller lends the object.
    unsafe { hew_data_get_field(object, key.as_ptr()) }
}

#[cfg(not(target_arch = "wasm32"))]
pub(crate) mod properties {
    use super::*;
    use proptest::prelude::*;
    use serde_json::Value;

    fn text() -> impl Strategy<Value = String> {
        prop_oneof![
            "[a-zA-Z0-9_]{0,12}",
            prop::collection::vec(any::<char>(), 0..8)
                .prop_map(|chars| chars.into_iter().collect()),
            prop::sample::select(vec!["\0", "\n", "\\", "\"", "雪", "🌍🎉", "clé"])
                .prop_map(str::to_owned),
        ]
    }

    fn scalar() -> impl Strategy<Value = Value> {
        prop_oneof![
            any::<bool>().prop_map(Value::from),
            any::<i64>().prop_map(Value::from),
            (prop::num::f64::NORMAL
                | prop::num::f64::SUBNORMAL
                | prop::num::f64::ZERO
                | prop::num::f64::NEGATIVE
                | prop::num::f64::POSITIVE)
                .prop_map(Value::from),
            text().prop_map(Value::String),
        ]
    }

    fn tree(leaf: impl Strategy<Value = Value> + 'static) -> impl Strategy<Value = Value> {
        leaf.prop_recursive(4, 32, 4, |child| {
            prop_oneof![
                prop::collection::vec(child.clone(), 0..5).prop_map(Value::Array),
                object(child),
            ]
        })
    }

    pub(crate) fn value_tree() -> impl Strategy<Value = Value> {
        tree(prop_oneof![
            4 => scalar(),
            1 => Just(Value::Null),
            1 => any::<u64>().prop_map(Value::from),
        ])
    }

    fn object(child: impl Strategy<Value = Value>) -> impl Strategy<Value = Value> {
        prop::collection::btree_map(text(), child, 0..5)
            .prop_map(|fields| Value::Object(fields.into_iter().collect()))
    }

    pub(crate) fn build(value: &Value) -> *mut HewDataValue {
        match value {
            Value::Null => hew_data_from_null(),
            Value::Bool(value) => hew_data_from_bool(i32::from(*value)),
            Value::Number(value) => match (value.as_i64(), value.as_u64()) {
                (Some(value), _) => hew_data_from_int(value),
                (_, Some(value)) => hew_data_from_u64(value),
                _ => hew_data_from_float(value.as_f64().unwrap()),
            },
            Value::String(value) => {
                let value = ManagedString::new(value);
                // SAFETY: value is a live managed string.
                unsafe { hew_data_from_string(value.as_ptr()) }
            }
            Value::Array(items) => {
                let array = hew_data_array_new();
                for item in items {
                    // SAFETY: array is live and takes the fresh child.
                    assert_eq!(unsafe { push(array, build(item)) }, 0);
                }
                array
            }
            Value::Object(fields) => {
                let object = hew_data_object_new();
                for (key, item) in fields {
                    // SAFETY: object is live and takes the fresh child.
                    assert_eq!(unsafe { set(object, key, build(item)) }, 0);
                }
                object
            }
        }
    }

    /// Read one owned value through the getters, then release it.
    pub(crate) unsafe fn read(value: *mut HewDataValue) -> Value {
        // SAFETY: the caller transfers a live owner; each getter returns its own.
        unsafe {
            let result = match hew_data_type(value) {
                0 => Value::Null,
                1 => Value::Bool(hew_data_get_bool(value) == 1),
                2 if hew_data_int_status(value) == 0 => Value::from(hew_data_get_u64(value)),
                2 => Value::from(hew_data_get_int(value)),
                3 => Value::from(hew_data_get_float(value)),
                4 => Value::String(take(hew_data_get_string(value))),
                5 => {
                    let len = hew_data_array_len(value);
                    assert!(hew_data_array_get(value, len).is_null());
                    Value::Array(
                        (0..len)
                            .map(|index| read(hew_data_array_get(value, index)))
                            .collect(),
                    )
                }
                6 => {
                    let keys = read(hew_data_object_keys(value));
                    let mut fields = serde_json::Map::new();
                    for key in keys.as_array().unwrap() {
                        let key = key.as_str().unwrap();
                        let previous = fields.insert(key.to_owned(), read(field(value, key)));
                        assert!(previous.is_none());
                    }
                    Value::Object(fields)
                }
                kind => panic!("unexpected kind {kind}"),
            };
            hew_data_free(value);
            result
        }
    }

    fn round_trip(expected: &Value, format: i32) -> Result<(), TestCaseError> {
        let baseline = live_boxes();
        let root = build(expected);
        // SAFETY: root and the parsed document are independent owners.
        let (built, parsed) = unsafe {
            let text = take(hew_data_stringify(root, format));
            prop_assert_eq!(last_error(), "");
            (read(root), read(self::parse(&text, format)))
        };
        prop_assert_eq!(&built, expected);
        prop_assert_eq!(&parsed, expected);
        prop_assert_eq!(live_boxes(), baseline);
        Ok(())
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(96))]

        #[test]
        fn json_and_yaml_keep_every_tree(
            expected in value_tree(),
        ) {
            round_trip(&expected, JSON)?;
            round_trip(&expected, YAML)?;
        }

        #[test]
        fn toml_keeps_every_table_of_its_own_kinds(expected in object(tree(scalar()))) {
            round_trip(&expected, TOML)?;
        }
    }
}

#[test]
fn a_document_moves_between_formats() {
    let value = parse("name: hew\nports: [80, 443]\n", YAML);
    // SAFETY: value is a live owner.
    unsafe {
        assert_eq!(
            take(hew_data_stringify(value, JSON)),
            r#"{"name":"hew","ports":[80,443]}"#
        );
        assert_eq!(
            take(hew_data_stringify(value, TOML)),
            "name = \"hew\"\nports = [80, 443]\n"
        );
        hew_data_free(value);
    }
}

#[test]
fn a_toml_date_reads_as_text_and_json_refuses_it() {
    let document = parse("at = 1979-05-27T07:32:00Z\n", TOML);
    // SAFETY: document and at are live independent owners.
    unsafe {
        let at = field(document, "at");
        assert_eq!(hew_data_type(at), 7);
        assert_eq!(take(hew_data_get_string(at)), "1979-05-27T07:32:00Z");
        for format in [JSON, YAML] {
            assert!(hew_data_stringify(document, format).is_null());
            assert!(!last_error().is_empty());
        }
        hew_data_free(at);
        hew_data_free(document);
    }
}

#[test]
fn an_empty_toml_table_is_empty_text_without_an_error() {
    let table = hew_data_object_new();
    set_error(ErrorSlotKind::DataValue, "stale");
    // SAFETY: table is a live owner.
    unsafe {
        assert!(hew_data_stringify(table, TOML).is_null());
        assert_eq!(last_error(), "");
        hew_data_free(table);
    }
}

#[test]
fn failures_are_recorded_and_success_clears_them() {
    for format in [JSON, YAML, TOML] {
        assert!(parse("{", format).is_null());
        assert!(!last_error().is_empty());
        let value = parse(
            if format == TOML {
                "a = 1"
            } else {
                "{\"a\": 1}"
            },
            format,
        );
        assert!(!value.is_null());
        assert_eq!(last_error(), "");
        // SAFETY: null is a refused handle, and value is a live owner.
        unsafe {
            assert!(hew_data_stringify(core::ptr::null(), format).is_null());
            assert!(last_error().contains("invalid value handle"));
            hew_data_free(value);
        }
    }
    clear_error(ErrorSlotKind::DataValue);
}

#[test]
fn unsigned_integers_are_exact_up_to_their_limit() {
    let baseline = live_boxes();
    for (number, status) in [
        (0, 1),
        (9_007_199_254_740_993, 1),
        (9_223_372_036_854_775_807, 1),
        (9_223_372_036_854_775_808, 0),
        (u64::MAX, 0),
    ] {
        let value = hew_data_from_u64(number);
        let parsed = parse(&number.to_string(), JSON);
        // SAFETY: both values are live independent owners.
        unsafe {
            assert_eq!(hew_data_int_status(value), status);
            assert_eq!(hew_data_get_u64(parsed), number);
            assert_eq!(hew_data_get_int(value), i64::try_from(number).unwrap_or(0));
            assert_eq!(hew_data_eq(value, parsed), 1);
            hew_data_free(value);
            hew_data_free(parsed);
        }
    }
    assert_eq!(live_boxes(), baseline);
}

#[test]
fn getters_answer_wrong_kinds_and_null_handles() {
    let text = parse("\"text\"", JSON);
    // SAFETY: text is live; null is a permitted handle.
    unsafe {
        for value in [text.cast_const(), core::ptr::null()] {
            assert_eq!(hew_data_get_bool(value), 0);
            assert_eq!(hew_data_get_int(value), 0);
            assert_eq!(hew_data_get_u64(value), 0);
            assert_eq!(hew_data_int_status(value), -1);
            assert_eq!(hew_data_get_float(value).to_bits(), 0);
            assert_eq!(hew_data_array_len(value), -1);
            assert!(hew_data_array_get(value, 0).is_null());
            assert!(hew_data_object_keys(value).is_null());
            assert!(field(value, "key").is_null());
        }
        assert_eq!(hew_data_type(core::ptr::null()), -1);
        assert!(hew_data_get_string(core::ptr::null()).is_null());
        assert!(hew_data_clone(core::ptr::null()).is_null());
        assert_eq!(hew_data_eq(core::ptr::null(), core::ptr::null()), 0);
        hew_data_free(core::ptr::null_mut());

        let array = parse("[1]", JSON);
        assert!(hew_data_array_get(array, -1).is_null());
        assert!(hew_data_array_get(array, i64::MAX).is_null());
        hew_data_free(array);
        hew_data_free(text);
    }
}

#[test]
fn an_edit_takes_its_child_whatever_the_receiver_is() {
    let baseline = live_boxes();
    let scalar = hew_data_from_int(1);
    let object = hew_data_object_new();
    let array = hew_data_array_new();
    // SAFETY: receivers are live or null; each child is a fresh owner.
    unsafe {
        for receiver in [core::ptr::null_mut(), scalar, array] {
            assert_eq!(set(receiver, "k", hew_data_from_int(2)), 0);
        }
        for receiver in [core::ptr::null_mut(), scalar, object] {
            assert_eq!(push(receiver, hew_data_from_int(3)), 0);
        }
        assert_eq!(set(object, "k", core::ptr::null_mut()), 0);
        assert_eq!(live_boxes(), baseline + 3);
        assert_eq!(hew_data_get_int(scalar), 1);
        assert_eq!(hew_data_array_len(array), 0);
        assert_eq!(take(hew_data_stringify(object, JSON)), "{}");
        for value in [scalar, object, array] {
            hew_data_free(value);
        }
    }
    assert_eq!(live_boxes(), baseline);
}

#[test]
fn an_edited_copy_leaves_its_source_alone() {
    let baseline = live_boxes();
    let source = parse(r#"{"items":["one"]}"#, JSON);
    // SAFETY: every handle is a live independent owner.
    unsafe {
        let copy = hew_data_clone(source);
        let items = field(copy, "items");
        assert_eq!(push(items, hew_data_from_null()), 0);
        assert_eq!(set(copy, "items", items), 0);
        assert_eq!(hew_data_eq(source, copy), 0);
        assert_eq!(
            take(hew_data_stringify(source, JSON)),
            r#"{"items":["one"]}"#
        );
        assert_eq!(
            take(hew_data_stringify(copy, JSON)),
            r#"{"items":["one",null]}"#
        );
        hew_data_free(source);
        hew_data_free(copy);
    }
    assert_eq!(live_boxes(), baseline);
}

#[test]
fn text_and_keys_keep_embedded_nul_bytes() {
    let object = hew_data_object_new();
    let text = ManagedString::new("雪\0tail");
    // SAFETY: object is live and takes the fresh child.
    unsafe {
        assert_eq!(
            set(object, "clé\0suffix", hew_data_from_string(text.as_ptr())),
            0
        );
        let child = field(object, "clé\0suffix");
        assert_eq!(take(hew_data_get_string(child)), "雪\0tail");
        hew_data_free(child);
        hew_data_free(object);
    }
}

fn layout() -> HewValueLayout {
    static MANAGED: HewManagedValueDescriptor = HewManagedValueDescriptor {
        slot_bytes: 8,
        visit: Some(hew_managed_visit_data),
    };
    managed_layout(&MANAGED)
}

#[test]
fn a_visit_reports_spare_capacity_and_plans_a_compact_copy() {
    let mut items = Vec::with_capacity(8);
    items.push(DataValue::String(DataStr::new("hew")));
    let value = boxed(DataValue::Array(DataArray::from_vec(items, 8)));
    let visit = |value: &*mut HewDataValue, kind, status| {
        let mut capture = Capture {
            status,
            ..Capture::default()
        };
        // SAFETY: the handle slot and the visitor stay live for the call.
        let result = unsafe {
            hew_managed_visit_data(core::ptr::from_ref(value).cast(), &capture.visitor(kind))
        };
        (result, capture.entries)
    };
    assert_eq!(
        visit(&value, HewManagedWalkKind::Retain, 0),
        (0, vec![(value as usize, 12 + 8 * 12 + 3)])
    );
    assert_eq!(
        visit(&value, HewManagedWalkKind::ClonePlan, 0),
        (0, vec![(0, 12 + 12 + 3)])
    );
    assert_eq!(
        visit(&value, HewManagedWalkKind::Retain, HEAP_EXCEEDED).0,
        HEAP_EXCEEDED
    );
    // SAFETY: value and its copy are live independent owners.
    unsafe {
        let copy = hew_data_clone(value);
        assert_eq!(
            visit(&copy, HewManagedWalkKind::Retain, 0),
            (0, vec![(copy as usize, 12 + 12 + 3)])
        );
        hew_data_free(copy);
        hew_data_free(value);
    }
}

#[test]
fn a_refused_result_is_released_unpublished() {
    let baseline = live_boxes();
    let layout = layout();
    let owner = ValueOwner::new(Some(12 - 1));
    with_value_owner(&Some(owner.clone()), || {
        let mut status = -1;
        // SAFETY: the descriptor is live and the status slot writable.
        let value = unsafe { hew_data_object_new_checked(&raw const layout, &raw mut status) };
        assert!(value.is_null());
        assert_eq!(status, HEAP_EXCEEDED);
        assert_eq!(owner.live_bytes(), 0);
    });
    assert_eq!(live_boxes(), baseline);
}

/// Edit a fresh container under `limit`, which either admits the whole
/// replacement or leaves the receiver and the child as they were.
fn edit_under(limit: u64, admitted: bool, object: bool) {
    let layout = layout();
    let owner = ValueOwner::new(Some(limit));
    with_value_owner(&Some(owner.clone()), || {
        let mut status = -1;
        // SAFETY: each handle is uniquely owned until the edit or its release.
        unsafe {
            let receiver = if object {
                hew_data_object_new_checked(&raw const layout, &raw mut status)
            } else {
                hew_data_array_new_checked(&raw const layout, &raw mut status)
            };
            assert_eq!(status, 0);
            let child = hew_data_from_int_checked(7, &raw const layout, &raw mut status);
            assert_eq!(status, 0);
            assert_eq!(owner.live_bytes(), 12 * 2);
            let status = if object {
                set(receiver, "k", child)
            } else {
                push(receiver, child)
            };
            if admitted {
                assert_eq!(status, 0);
                assert_eq!(owner.live_bytes(), limit);
            } else {
                assert_eq!(status, HEAP_EXCEEDED);
                assert_eq!(owner.live_bytes(), 12 * 2);
                assert_eq!(hew_data_get_int(child), 7);
                hew_data_free_managed(child);
            }
            hew_data_free_managed(receiver);
            assert_eq!(owner.live_bytes(), 0);
        }
    });
}

#[test]
fn a_refused_edit_changes_nothing() {
    let baseline = live_boxes();
    edit_under(33, true, true);
    edit_under(32, false, true);
    // A first push reserves four slots besides the root.
    edit_under(12 * 5, true, false);
    edit_under(12 * 5 - 1, false, false);
    assert_eq!(live_boxes(), baseline);
}
