//! TOML text. A document is a table; TOML has no null and only signed integers.

use std::collections::BTreeMap;

use super::{DataArray, DataObject, DataStr, DataValue};

pub(super) fn parse(input: &str) -> Result<DataValue, String> {
    input
        .parse::<toml::Table>()
        .map(|table| read(toml::Value::Table(table)))
        .map_err(|error| error.to_string())
}

pub(super) fn to_string(value: &DataValue) -> Result<String, String> {
    if value.as_object().is_none() {
        return Err("a TOML document must be an object".into());
    }
    toml::to_string(&write(value, 0)?).map_err(|error| error.to_string())
}

fn read(value: toml::Value) -> DataValue {
    match value {
        toml::Value::Boolean(value) => DataValue::Bool(value),
        toml::Value::Integer(value) => DataValue::Int(value),
        toml::Value::Float(value) => DataValue::Float(value),
        toml::Value::String(text) => DataValue::String(DataStr::new(&text)),
        toml::Value::Datetime(value) => DataValue::Datetime(DataStr::new(&value.to_string())),
        toml::Value::Array(items) => DataValue::Array(DataArray::from_compact_vec(
            items.into_iter().map(read).collect(),
        )),
        toml::Value::Table(fields) => DataValue::Object(DataObject::from_map(
            fields
                .into_iter()
                .map(|(key, value)| (DataStr::new(&key), read(value)))
                .collect::<BTreeMap<_, _>>(),
        )),
    }
}

fn write(value: &DataValue, depth: usize) -> Result<toml::Value, String> {
    if depth > crate::MAX_DEPTH {
        return Err(format!("nested deeper than {} levels", crate::MAX_DEPTH));
    }
    Ok(match value {
        DataValue::Null => return Err("TOML has no null".into()),
        DataValue::Bool(value) => toml::Value::Boolean(*value),
        DataValue::Int(value) => toml::Value::Integer(*value),
        DataValue::Uint(value) => {
            return Err(format!("{value} is above the largest TOML integer"));
        }
        DataValue::Float(value) => toml::Value::Float(*value),
        DataValue::String(text) => toml::Value::String(text.as_str().to_owned()),
        DataValue::Datetime(text) => toml::Value::Datetime(
            text.as_str()
                .parse()
                .map_err(|error: toml::value::DatetimeParseError| error.to_string())?,
        ),
        DataValue::Array(items) => toml::Value::Array(
            items
                .as_slice()
                .iter()
                .map(|item| write(item, depth + 1))
                .collect::<Result<_, _>>()?,
        ),
        DataValue::Object(fields) => toml::Value::Table(
            fields
                .iter()
                .map(|(key, value)| Ok((key.as_str().to_owned(), write(value, depth + 1)?)))
                .collect::<Result<_, String>>()?,
        ),
    })
}

#[cfg(test)]
mod tests {
    use super::super::{parse, to_string, TextFormat};
    use super::*;

    #[test]
    fn dates_survive_toml_and_are_refused_elsewhere() {
        let value = parse(
            "at = 1979-05-27T07:32:00Z\nday = 1979-05-27\nhour = 07:32:00\n",
            TextFormat::Toml,
        )
        .unwrap();
        assert_eq!(
            value.get("at"),
            Some(&DataValue::Datetime(DataStr::new("1979-05-27T07:32:00Z")))
        );
        let text = to_string(&value, TextFormat::Toml).unwrap();
        assert_eq!(parse(&text, TextFormat::Toml).unwrap(), value, "{text}");
        for format in [TextFormat::Json, TextFormat::Yaml] {
            let error = to_string(&value, format).unwrap_err();
            assert!(error.contains("a date or time has no"), "{error}");
        }
    }

    #[test]
    fn toml_refuses_what_it_cannot_say() {
        for (text, reason) in [
            ("[1]", "must be an object"),
            ("{\"a\": null}", "TOML has no null"),
            ("{\"a\": 18446744073709551615}", "largest TOML integer"),
        ] {
            let value = parse(text, TextFormat::Json).unwrap();
            let error = to_string(&value, TextFormat::Toml).unwrap_err();
            assert!(error.contains(reason), "{text}: {error}");
        }
    }

    #[test]
    fn a_number_keeps_its_kind_in_every_format() {
        let value = parse("{\"i\": 1, \"f\": 1.0, \"n\": -3}", TextFormat::Json).unwrap();
        for format in [TextFormat::Json, TextFormat::Yaml, TextFormat::Toml] {
            let text = to_string(&value, format).unwrap();
            assert_eq!(parse(&text, format).unwrap(), value, "{text}");
        }
        let value = DataValue::Object(DataObject::from_map(BTreeMap::from([(
            DataStr::new("f"),
            DataValue::Float(f64::INFINITY),
        )])));
        for format in [TextFormat::Yaml, TextFormat::Toml] {
            let text = to_string(&value, format).unwrap();
            assert_eq!(parse(&text, format).unwrap(), value, "{text}");
        }
        assert!(to_string(&value, TextFormat::Json)
            .unwrap_err()
            .contains("not a JSON number"));
    }
}
