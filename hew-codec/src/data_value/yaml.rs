//! YAML text, under the reader's size and alias limits.

use std::collections::BTreeMap;

use ayaml::{Error, ErrorKind, Value as Parsed};

use super::{DataArray, DataObject, DataStr, DataValue};

pub(super) fn parse(input: &str) -> Result<DataValue, String> {
    crate::yaml_value::check_input_size(input)?;
    crate::yaml_value::decode::<Parsed>(input)
        .and_then(read)
        .map_err(|error| error.to_string())
}

pub(super) fn to_string(value: &DataValue) -> Result<String, String> {
    // Keep emitted YAML inside the reader's 1 MiB input cap so any serialized
    // document (including alias-expanded trees) parses back under the same limit.
    let limits = ayaml::Limits::default()
        .with_max_output_bytes(crate::yaml_value::YAML_PARSE_SIZE_LIMIT_BYTES);
    write(value, &limits, 0)
        .and_then(|value| crate::yaml_value::encode_with_limits(&value, &limits))
        .map_err(|error| error.to_string())
}

fn refused(message: impl Into<String>) -> Error {
    Error::new(ErrorKind::Serde, message)
}

fn read(value: Parsed) -> Result<DataValue, Error> {
    Ok(match value {
        Parsed::Null => DataValue::Null,
        Parsed::Bool(value) => DataValue::Bool(value),
        Parsed::Number(number) => {
            if let Some(value) = number.as_i64() {
                DataValue::Int(value)
            } else if let Some(value) = number.as_u64() {
                DataValue::Uint(value)
            } else if number.is_f64() {
                DataValue::Float(number.as_f64().unwrap_or(f64::NAN))
            } else {
                return Err(refused(
                    "YAML value integer is outside the i64 and u64 ranges",
                ));
            }
        }
        Parsed::String(text) => DataValue::String(DataStr::new(&text)),
        Parsed::Sequence(items) => {
            let items = items.into_iter().map(read).collect::<Result<_, _>>()?;
            DataValue::Array(DataArray::from_compact_vec(items))
        }
        Parsed::Mapping(fields) => {
            let mut entries = BTreeMap::new();
            for (key, value) in fields {
                let key = read_key(&key)?;
                let value = read(value)?;
                if entries.contains_key(&key) {
                    return Err(refused(format!("duplicate YAML key {:?}", key.as_str())));
                }
                entries.insert(key, value);
            }
            DataValue::Object(DataObject::from_map(entries))
        }
        // The core schema has resolved its own tags; a local one means
        // something only to the program that defined it.
        Parsed::Tagged(tagged) if tagged.tag.handle() == "!" => {
            return Err(refused(format!("unsupported YAML tag {}", tagged.tag)));
        }
        Parsed::Tagged(tagged) => read(tagged.value)?,
    })
}

/// `8080: web` and `"8080": web` name the same field.
fn read_key(key: &Parsed) -> Result<DataStr, Error> {
    Ok(match key {
        Parsed::String(text) => DataStr::new(text),
        Parsed::Number(number) => DataStr::new(&number.to_string()),
        Parsed::Bool(value) => DataStr::new(if *value { "true" } else { "false" }),
        Parsed::Null => DataStr::new("null"),
        Parsed::Tagged(tagged) if tagged.tag.handle() != "!" => read_key(&tagged.value)?,
        Parsed::Sequence(_) | Parsed::Mapping(_) | Parsed::Tagged(_) => {
            return Err(refused(
                "a YAML key must be a string, number, boolean or null",
            ));
        }
    })
}

// A program can nest values deeper than the reader accepts. Check before
// descending or allocating the emitter's representation.
fn write(value: &DataValue, limits: &ayaml::Limits, depth: usize) -> Result<Parsed, Error> {
    limits.check_depth(depth)?;
    Ok(match value {
        DataValue::Null => Parsed::Null,
        DataValue::Bool(value) => Parsed::Bool(*value),
        DataValue::Int(value) => Parsed::Number((*value).into()),
        DataValue::Uint(value) => Parsed::Number((*value).into()),
        DataValue::Float(value) => Parsed::Number((*value).into()),
        DataValue::String(text) => Parsed::String(text.as_str().to_owned()),
        DataValue::Datetime(text) => {
            return Err(refused(format!(
                "a date or time has no YAML form: {}",
                text.as_str()
            )));
        }
        DataValue::Array(items) => Parsed::Sequence(
            items
                .as_slice()
                .iter()
                .map(|item| write(item, limits, depth + 1))
                .collect::<Result<_, _>>()?,
        ),
        DataValue::Object(fields) => Parsed::Mapping(
            fields
                .iter()
                .map(|(key, value)| {
                    Ok((
                        Parsed::String(key.as_str().to_owned()),
                        write(value, limits, depth + 1)?,
                    ))
                })
                .collect::<Result<_, Error>>()?,
        ),
    })
}

#[cfg(test)]
mod tests {
    use super::super::{parse, to_string, TextFormat};
    use super::*;

    #[test]
    fn scalar_keys_are_field_names() {
        let value = parse("8080: web\ntrue: yes\n~: none\n", TextFormat::Yaml).unwrap();
        for key in ["8080", "true", "null"] {
            assert!(value.get(key).is_some(), "{key}");
        }
        let text = to_string(&value, TextFormat::Yaml).unwrap();
        assert_eq!(parse(&text, TextFormat::Yaml).unwrap(), value, "{text}");
    }

    #[test]
    fn what_a_value_cannot_hold_is_refused() {
        for (text, reason) in [
            ("a: !Ref bucket", "unsupported YAML tag !Ref"),
            ("? [1, 2]\n: pair", "a YAML key must be"),
            ("1: a\n\"1\": b", "duplicate YAML key \"1\""),
            ("a: 1\na: 2", "duplicate"),
        ] {
            let error = parse(text, TextFormat::Yaml).unwrap_err();
            assert!(error.contains(reason), "{text:?}: {error}");
        }
    }

    #[test]
    fn a_nested_value_is_measured_before_it_is_copied() {
        let bound = ayaml::Limits::default().max_depth;
        let nest = |depth| {
            (0..depth).fold(DataValue::Null, |child, _| {
                DataValue::Array(DataArray::from_compact_vec(vec![child]))
            })
        };
        assert!(write(&nest(bound), &ayaml::Limits::default(), 0).is_ok());
        let error = to_string(&nest(bound + 1), TextFormat::Yaml).unwrap_err();
        assert!(error.contains("depth"), "{error}");
    }

    #[test]
    fn alias_expanded_document_exceeding_input_cap_is_refused_when_written() {
        // Reproduces issue #4919: a small input with nested aliases stays under
        // the expansion budget when parsed, but its expanded YAML exceeds the
        // 1 MiB input size cap when serialized.
        let items = vec!["x"; 301].join(", ");
        let mid = vec!["*a"; 50].join(", ");
        let top = vec!["*b"; 50].join(", ");
        let doc = format!("a: &a [{items}]\nb: &b [{mid}]\nc: [{top}]\n");
        let value = parse(&doc, TextFormat::Yaml).expect("within expansion budget");
        let error = to_string(&value, TextFormat::Yaml)
            .expect_err("expanded YAML exceeds the 1 MiB document cap");
        assert!(error.contains("output bytes limit exceeded"), "{error}");
    }

    #[test]
    fn serialized_yaml_size_is_bounded_at_the_parse_limit() {
        let cap = crate::yaml_value::YAML_PARSE_SIZE_LIMIT_BYTES;
        // Each `- x\n` item takes 4 bytes; 262_144 items is 1_048_576 bytes,
        // right at the 1 MiB cap, while 262_145 items is 1_048_580 bytes.
        let at_cap = DataValue::Array(DataArray::from_compact_vec(vec![
            DataValue::String(
                DataStr::new("x")
            );
            cap / 4
        ]));
        let written = to_string(&at_cap, TextFormat::Yaml).expect("fits at the 1 MiB cap");
        assert_eq!(written.len(), cap);
        assert_eq!(parse(&written, TextFormat::Yaml).unwrap(), at_cap);

        let over_cap = DataValue::Array(DataArray::from_compact_vec(vec![
            DataValue::String(
                DataStr::new("x")
            );
            cap / 4 + 1
        ]));
        let error =
            to_string(&over_cap, TextFormat::Yaml).expect_err("over the 1 MiB cap must be refused");
        assert!(error.contains("output bytes limit exceeded"), "{error}");

        // Leading-space multiline strings use DoubleQuoted options under the same cap.
        let padded = DataValue::String(DataStr::new(&format!(" \n{}", "x".repeat(cap))));
        let error = to_string(&padded, TextFormat::Yaml)
            .expect_err("large leading-space string must be refused");
        assert!(error.contains("output bytes limit exceeded"), "{error}");
    }
}
