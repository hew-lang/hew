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
    write(value, &ayaml::Limits::default(), 0)
        .and_then(|value| crate::yaml_value::encode(&value))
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
}
