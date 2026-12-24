//! The native codec engine exposed to sandbox hosts through Wasm.

use hew_codec::{property::Shape, typed, Format, Source, Value};
use serde::Deserialize;
use serde_json::{json, Value as Json};
use wasm_bindgen::prelude::*;

#[derive(Deserialize)]
struct Request {
    shape: String,
    format: u8,
    direction: String,
    #[serde(default)]
    value: Json,
    #[serde(default)]
    input: Vec<u8>,
    ordinal: Option<usize>,
    duplicate: Option<[String; 2]>,
    error_root: Option<usize>,
}

/// Reads one field of a request, skipping values without recursion.
#[derive(Deserialize)]
struct Kind {
    direction: Option<String>,
}

/// Execute typed codec plans and ordinary Encoding Value text operations with the
/// corresponding native format engines.
#[wasm_bindgen(js_name = executeCodec)]
#[must_use]
pub fn execute_codec(request: &str) -> String {
    execute(request)
        .unwrap_or_else(|error| json!({"failure": error}))
        .to_string()
}

fn execute(request: &str) -> Result<Json, String> {
    // Only the VM's typed values may nest deeper than the parser's own limit:
    // they take a few levels for each of a document's 127, and it cuts the rest.
    let kind: Kind = serde_json::from_str(request).map_err(|error| error.to_string())?;
    let mut request = serde_json::Deserializer::from_str(request);
    if kind.direction.as_deref() == Some("encode") {
        request.disable_recursion_limit();
    }
    let envelope = Json::deserialize(&mut request).map_err(|error| error.to_string())?;
    request.end().map_err(|error| error.to_string())?;
    if let Some(markdown) = envelope.get("markdown") {
        let source = markdown["source"]
            .as_str()
            .ok_or("missing Markdown source")?;
        let safe = markdown["safe"].as_bool().ok_or("missing Markdown mode")?;
        let html = if safe {
            hew_codec::markdown::to_html_safe(source)
        } else {
            hew_codec::markdown::to_html(source)
        };
        return Ok(Json::String(html));
    }
    if let Some(request) = envelope.get("encoding_value") {
        return crate::encoding_values::execute(request);
    }
    let request: Request = serde_json::from_value(envelope).map_err(|error| error.to_string())?;
    let mut shape: Shape =
        serde_json::from_str(&request.shape).map_err(|error| error.to_string())?;
    let format = match request.format {
        0 => Format::Cbor,
        1 => Format::Json,
        2 => Format::Yaml,
        3 => Format::Toml,
        4 => Format::Msgpack,
        _ => return Err("unknown codec format".into()),
    };
    if request.direction == "encode" {
        return typed::encode(&shape, format, &request.value)
            .map(|bytes| json!({"ok": true, "value": bytes}))
            .map_err(|error| match error {
                // A checked encode fault carries the reason directly. The
                // DecodeError display prefix belongs to decode diagnostics.
                hew_codec::DecodeError::Invalid { path, reason } if path.is_empty() => reason,
                other => other.to_string(),
            });
    }
    let decoded = if let Some([path, key]) = request.duplicate {
        Err(hew_codec::DecodeError::Duplicate { path, key })
    } else if request.direction == "test_input" {
        let ordinal = request
            .ordinal
            .ok_or("property input has no argument ordinal")?;
        let values = Source::new(Format::Cbor, &request.input)
            .and_then(|mut source| source.read_any())
            .map_err(|error| error.to_string())?;
        let Value::Seq(mut values) = values else {
            return Err("property input is not an array".into());
        };
        if ordinal >= values.len() {
            return Err("property argument is absent".into());
        }
        typed::decode_value(&shape, Format::Cbor, values.swap_remove(ordinal))
    } else if request.direction == "decode" {
        typed::decode(&shape, format, &request.input)
    } else {
        return Err("unknown codec direction".into());
    };
    let typed_error = |error: hew_codec::DecodeError| -> Result<Json, String> {
        shape.root = request.error_root.ok_or_else(|| error.to_string())?;
        let decoded = typed::decode_value(&shape, Format::Json, error.into_value())
            .map_err(|error| error.to_string())?;
        if let Some(error) = decoded.error {
            return Err(error.to_string());
        }
        Ok(decoded.value)
    };
    let mut typed_error = typed_error;
    match decoded {
        Ok(decoded) => {
            let error = decoded.error.map(&mut typed_error).transpose()?;
            Ok(json!({"ok": true, "value": decoded.value, "error": error}))
        }
        Err(error) => Ok(json!({"ok": false, "value": typed_error(error)?})),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn nested(depth: usize) -> String {
        format!("{}{}", "[".repeat(depth), "]".repeat(depth))
    }

    #[test]
    fn only_a_typed_encode_may_nest_past_the_parser_limit() {
        let value = nested(400);
        let refused = execute_codec(&format!(r#"{{"encoding_value":{{"value":{value}}}}}"#));
        assert!(refused.contains("recursion limit exceeded"), "{refused}");
        let read = execute_codec(&format!(r#"{{"direction":"encode","value":{value}}}"#));
        assert!(read.contains("missing field"), "{read}");
    }
}
