//! Lossless text and storage operations on `std.encoding.value.Value` for the
//! sandbox bridge.

use std::collections::BTreeMap;

use hew_codec::data_value::{self, DataArray, DataObject, DataStr, DataValue, TextFormat};
use serde_json::{json, Value as Json};

fn invalid() -> String {
    "invalid data value bridge payload".to_owned()
}

/// Positional tags keep full-width integers, and floats apart from integers,
/// while a value crosses the JavaScript bridge.
fn to_bridge(value: &DataValue) -> Json {
    match value {
        DataValue::Null => json!(["null"]),
        DataValue::Bool(value) => json!(["bool", value]),
        DataValue::Int(value) => json!(["integer", value.to_string()]),
        DataValue::Uint(value) => json!(["integer", value.to_string()]),
        DataValue::Float(value) => json!(["float", value.to_string()]),
        DataValue::String(value) => json!(["string", value.as_str()]),
        DataValue::Datetime(value) => json!(["datetime", value.as_str()]),
        DataValue::Array(items) => json!([
            "array",
            items.as_slice().iter().map(to_bridge).collect::<Vec<_>>()
        ]),
        DataValue::Object(fields) => json!([
            "object",
            fields
                .iter()
                .map(|(key, value)| json!([key.as_str(), to_bridge(value)]))
                .collect::<Vec<_>>()
        ]),
    }
}

/// Only arrays keep spare capacity: `[capacity, [child, ...]]` for an array,
/// `[child, ...]` for an object and null for a scalar. Null anywhere means
/// that nothing below it has any.
fn capacities(value: &DataValue) -> Json {
    match value {
        DataValue::Array(items) => json!([
            items.logical_capacity().to_string(),
            items.as_slice().iter().map(capacities).collect::<Vec<_>>()
        ]),
        DataValue::Object(fields) => {
            json!(fields
                .iter()
                .map(|(_, value)| capacities(value))
                .collect::<Vec<_>>())
        }
        _ => Json::Null,
    }
}

fn retained_capacity(value: &Json, len: usize) -> Result<usize, String> {
    if value.is_null() {
        return Ok(len);
    }
    value
        .as_str()
        .and_then(|text| text.parse::<usize>().ok())
        .filter(|capacity| *capacity >= len)
        .ok_or_else(|| "invalid retained encoding capacity".into())
}

fn from_bridge(value: &Json, capacities: &Json) -> Result<DataValue, String> {
    let payload = &value[1];
    let text = || payload.as_str().ok_or_else(invalid);
    Ok(match value[0].as_str().ok_or_else(invalid)? {
        "null" => DataValue::Null,
        "bool" => DataValue::Bool(payload.as_bool().ok_or_else(invalid)?),
        "integer" => match text()?.parse::<i64>() {
            Ok(value) => DataValue::Int(value),
            Err(_) => DataValue::Uint(text()?.parse().map_err(|_| invalid())?),
        },
        "float" => DataValue::Float(text()?.parse().map_err(|_| invalid())?),
        "string" => DataValue::String(DataStr::new(text()?)),
        "datetime" => DataValue::Datetime(DataStr::new(text()?)),
        "array" => {
            let items = payload
                .as_array()
                .ok_or_else(invalid)?
                .iter()
                .enumerate()
                .map(|(index, item)| from_bridge(item, &capacities[1][index]))
                .collect::<Result<Vec<_>, _>>()?;
            let capacity = retained_capacity(&capacities[0], items.len())?;
            DataValue::Array(DataArray::from_vec(items, capacity))
        }
        "object" => {
            let fields = payload
                .as_array()
                .ok_or_else(invalid)?
                .iter()
                .enumerate()
                .map(|(index, field)| {
                    let key = field[0].as_str().ok_or_else(invalid)?;
                    Ok((
                        DataStr::new(key),
                        from_bridge(&field[1], &capacities[index])?,
                    ))
                })
                .collect::<Result<BTreeMap<_, _>, String>>()?;
            DataValue::Object(DataObject::from_map(fields))
        }
        _ => return Err(invalid()),
    })
}

fn response(value: &DataValue) -> Result<Json, String> {
    let bytes = value
        .payload_bytes(false)
        .ok_or("encoding payload capacity overflow")?;
    Ok(json!({
        "managed": {"bytes": bytes.to_string(), "capacities": capacities(value)},
        "value": to_bridge(value),
    }))
}

fn format(request: &Json) -> Result<TextFormat, String> {
    match request["format"].as_str() {
        Some("Json") => Ok(TextFormat::Json),
        Some("Yaml") => Ok(TextFormat::Yaml),
        Some("Toml") => Ok(TextFormat::Toml),
        _ => Err("unknown encoding format".into()),
    }
}

pub(crate) fn execute(request: &Json) -> Result<Json, String> {
    let value = &request["value"];
    match request["operation"].as_str() {
        Some("parse") => {
            let text = request["text"]
                .as_str()
                .ok_or("encoding parse input is missing")?;
            match data_value::parse(text, format(request)?) {
                Ok(value) => response(&value),
                Err(error) => Ok(json!({"error": error})),
            }
        }
        Some("stringify") => {
            let format = format(request)?;
            if value.is_null() {
                return Ok(json!({"error": "invalid value handle"}));
            }
            let value = from_bridge(value, &Json::Null)?;
            Ok(match data_value::to_string(&value, format) {
                Ok(text) => json!({"text": text}),
                Err(error) => json!({"error": error}),
            })
        }
        Some(operation @ ("retain" | "array_push" | "object_set")) => {
            if value.is_null() {
                return Ok(json!({"value": null}));
            }
            edit(request, operation)
        }
        _ => Err("unknown encoding value operation".into()),
    }
}

/// Rebuild the value with the capacities that the last answer gave it, then
/// apply the runtime's own growth rules. Capacities left out make an exact
/// copy, which is what cloning and extraction produce.
fn edit(request: &Json, operation: &str) -> Result<Json, String> {
    let mut value = from_bridge(&request["value"], &request["capacities"])?;
    if !request["child"].is_null() {
        let child = from_bridge(&request["child"], &request["child_capacities"])?;
        match (&mut value, operation) {
            (DataValue::Array(items), "array_push") => items.push_unbounded(child),
            (DataValue::Object(fields), "object_set") => {
                let key = request["key"]
                    .as_str()
                    .ok_or("encoding object key is missing")?;
                fields.insert_unbounded(key, child);
            }
            _ => {}
        }
    }
    response(&value)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(format: &str, text: &str) -> Json {
        execute(&json!({"format": format, "operation": "parse", "text": text})).unwrap()
    }

    fn stringify(format: &str, value: &Json) -> Json {
        execute(&json!({"format": format, "operation": "stringify", "value": value})).unwrap()
    }

    #[test]
    fn retained_capacities_survive_the_bridge_and_a_copy_drops_them() {
        let parsed = parse("Yaml", "items: [1, 2, 3]");
        let grown = execute(&json!({
            "operation": "array_push",
            "value": parsed["value"][1][0][1],
            "child": ["integer", "4"],
        }))
        .unwrap();
        assert_eq!(grown["managed"]["capacities"][0], "6");
        let retained = execute(&json!({
            "operation": "retain",
            "value": grown["value"],
            "capacities": grown["managed"]["capacities"],
        }))
        .unwrap();
        assert_eq!(retained, grown);
        let copied = execute(&json!({"operation": "retain", "value": grown["value"]})).unwrap();
        assert_eq!(copied["managed"]["capacities"][0], "4");
    }

    #[test]
    fn a_push_and_a_set_grow_as_the_runtime_does() {
        let mut native = DataValue::Array(DataArray::empty());
        let mut bridged = json!({"value": ["array", []], "managed": {"capacities": null}});
        for item in 0..9_i64 {
            let DataValue::Array(items) = &mut native else {
                unreachable!()
            };
            items.push_unbounded(DataValue::Int(item));
            bridged = execute(&json!({
                "operation": "array_push",
                "value": bridged["value"],
                "capacities": bridged["managed"]["capacities"],
                "child": ["integer", item.to_string()],
            }))
            .unwrap();
            assert_eq!(
                bridged["managed"]["bytes"],
                native.payload_bytes(false).unwrap().to_string()
            );
        }
        let set = execute(&json!({
            "operation": "object_set",
            "value": ["object", [["a", ["null"]]]],
            "key": "list",
            "child": bridged["value"],
            "child_capacities": bridged["managed"]["capacities"],
        }))
        .unwrap();
        assert_eq!(set["managed"]["capacities"][1][0], "16");
    }

    #[test]
    fn numbers_beyond_f64_are_refused_on_every_text_format() {
        let big_integer = format!("[{}]", "9".repeat(400));
        for (format, text) in [
            ("Json", "[1e400]"),
            ("Json", "[-1e400]"),
            ("Json", big_integer.as_str()),
            ("Toml", "a = [1e400]"),
        ] {
            let parsed = parse(format, text);
            assert!(
                parsed["error"].is_string(),
                "{format} accepted {text}: {parsed}"
            );
        }
        assert!(parse("Json", "[1e-400]")["error"].is_null());
    }

    #[test]
    fn numbers_keep_their_kind_and_the_last_duplicate_wins() {
        let parsed = parse(
            "Json",
            r#"{"n":0,"u":18446744073709551615,"n":-9223372036854775808,"f":1.0,"z":-0.0}"#,
        );
        assert_eq!(
            parsed["value"],
            json!([
                "object",
                [
                    ["f", ["float", "1"]],
                    ["n", ["integer", "-9223372036854775808"]],
                    ["u", ["integer", "18446744073709551615"]],
                    ["z", ["float", "-0"]]
                ]
            ])
        );
        assert_eq!(
            stringify("Json", &parsed["value"])["text"],
            r#"{"f":1.0,"n":-9223372036854775808,"u":18446744073709551615,"z":-0.0}"#
        );
    }

    #[test]
    fn a_document_moves_between_formats_unless_the_other_cannot_hold_it() {
        let parsed = parse("Toml", "port = 8080\nsince = 2026-01-02\n");
        assert_eq!(
            parsed["value"][1][1],
            json!(["since", ["datetime", "2026-01-02"]])
        );
        assert!(stringify("Json", &parsed["value"])["error"]
            .as_str()
            .unwrap()
            .starts_with("json: "));
        let plain = parse("Yaml", "port: 8080\n");
        assert_eq!(stringify("Toml", &plain["value"])["text"], "port = 8080\n");
    }

    #[test]
    fn a_failure_is_told_apart_from_a_null_document() {
        assert_eq!(
            parse("Json", "[")["error"],
            "EOF while parsing a list at line 1 column 1"
        );
        assert_eq!(
            stringify("Json", &Json::Null)["error"],
            "invalid value handle"
        );
        let null = parse("Json", "null");
        assert_eq!(null["value"], json!(["null"]));
        assert!(null.get("error").is_none());
    }
}
