//! Generate `docs/syntax-data.json` from the sources that own each fact.
//!
//! Keywords and operators come from the lexer's tables, contextual words from
//! the parser's table, types and marker traits from the checker's identities.
//! The remaining sections have no table elsewhere and are declared here.

use std::collections::BTreeMap;
use std::fs;
use std::path::Path;

use hew_lexer::{Token, DURATION_UNITS, KEYWORDS, OPERATORS, STRING_PREFIXES};
use hew_parser::contextual::{ContextualPosition, CONTEXTUAL_WORDS};
use hew_types::builtin_type::BuiltinType;
use hew_types::traits::MarkerTrait;
use hew_types::ty::PRIMITIVE_ALIASES;
use hew_types::Ty;
use serde_json::{json, Map, Value};

pub fn run(args: &[String]) -> crate::Result<()> {
    let [mode] = args else {
        return Err("syntax-data requires --write or --check".to_string());
    };
    if mode != "--write" && mode != "--check" {
        return Err("syntax-data requires --write or --check".to_string());
    }
    let path = crate::workspace_root()?.join("docs/syntax-data.json");
    let generated = generate()?;
    if mode == "--write" {
        write_json_if_changed(&path, &generated)?;
    } else if read_json(&path)? != generated {
        return Err("docs/syntax-data.json is stale; run make syntax-data".to_string());
    }
    Ok(())
}

fn read_json(path: &Path) -> crate::Result<Value> {
    let contents =
        fs::read_to_string(path).map_err(|err| format!("read {}: {err}", path.display()))?;
    serde_json::from_str(&contents).map_err(|err| format!("parse {}: {err}", path.display()))
}

fn write_json_if_changed(path: &Path, value: &Value) -> crate::Result<bool> {
    let next = format!(
        "{}\n",
        serde_json::to_string_pretty(value)
            .map_err(|err| format!("serialize {}: {err}", path.display()))?
    );
    match fs::read_to_string(path) {
        Ok(current) if current == next => Ok(false),
        Ok(_) | Err(_) => {
            fs::write(path, next).map_err(|err| format!("write {}: {err}", path.display()))?;
            Ok(true)
        }
    }
}

fn names<I: IntoIterator<Item = &'static str>>(words: I) -> Value {
    Value::Array(words.into_iter().map(Value::from).collect())
}

fn generate() -> crate::Result<Value> {
    Ok(json!({
        "version": env!("CARGO_PKG_VERSION"),
        "description": "Canonical syntax data exported from the Hew compiler by `make syntax-data`. Used by tree-sitter-hew, vscode-hew, hew.sh, and hew.run to generate syntax highlighting grammars.",
        "all_keywords": names(KEYWORDS.iter().map(|(word, _)| *word)),
        "keywords": keywords(),
        "operators": operators(),
        "contextual_identifiers": contextual_identifiers(),
        "contextual_positions": contextual_positions(),
        "callable_qualifiers": callable_qualifiers()?,
        "types": types()?,
        "comment_styles": {
            "line": "//",
            "doc": "///",
            "inner_doc": "//!",
            "block_start": "/*",
            "block_end": "*/",
        },
        "literal_suffixes": { "duration": names(DURATION_UNITS.iter().map(|(suffix, _)| *suffix)) },
        "string_prefixes": names(STRING_PREFIXES.iter().copied()),
    }))
}

fn keywords() -> Value {
    let mut groups: BTreeMap<&str, Vec<&str>> = BTreeMap::new();
    for (word, category) in KEYWORDS {
        groups.entry(category.key()).or_default().push(word);
    }
    json!(groups)
}

fn operators() -> Value {
    let mut groups: BTreeMap<&str, Vec<&str>> = BTreeMap::new();
    for (spelling, category) in OPERATORS {
        groups.entry(category.key()).or_default().push(spelling);
    }
    let mut value = json!(groups);
    // `::` is the removed path separator the lexer still tokenizes so the
    // parser can refuse it with a diagnostic.
    value["path_separators"] = json!({ "primary": ".", "removed": ["::"] });
    value
}

fn contextual_identifiers() -> Value {
    let map: Map<String, Value> = CONTEXTUAL_WORDS
        .iter()
        .map(|entry| (entry.word.to_string(), Value::from(entry.description)))
        .collect();
    Value::Object(map)
}

fn contextual_positions() -> Value {
    let mut groups: BTreeMap<&str, Vec<&str>> = BTreeMap::new();
    for position in [
        ContextualPosition::Anywhere,
        ContextualPosition::Structural,
        ContextualPosition::Constant,
        ContextualPosition::WireField,
    ] {
        groups.insert(position.key(), Vec::new());
    }
    for entry in CONTEXTUAL_WORDS {
        groups
            .entry(entry.position.key())
            .or_default()
            .push(entry.word);
    }
    json!(groups)
}

/// The words written inside `fn[...]`: the `var` keyword and the contextual
/// qualifiers the parser reads there.
fn callable_qualifiers() -> crate::Result<Vec<&'static str>> {
    let var = Token::Var
        .keyword_str()
        .ok_or("`var` is not a lexer keyword")?;
    Ok(std::iter::once(var)
        .chain(
            CONTEXTUAL_WORDS
                .iter()
                .filter(|entry| entry.callable_qualifier)
                .map(|entry| entry.word),
        )
        .collect())
}

fn types() -> crate::Result<Value> {
    let mut integers = Vec::new();
    let mut floats = Vec::new();
    let mut primitives = Vec::new();
    for (name, _) in PRIMITIVE_ALIASES {
        let ty = Ty::from_name(name).ok_or_else(|| format!("unknown primitive {name}"))?;
        if matches!(ty, Ty::Unit | Ty::Never) {
            continue;
        }
        let category = if ty.is_integer() {
            &mut integers
        } else if ty.is_float() {
            &mut floats
        } else {
            &mut primitives
        };
        category.push(*name);
    }
    // These source primitives have named checker identities, rather than
    // scalar Ty variants. Their spelling remains owned by BuiltinType.
    primitives
        .extend([BuiltinType::Instant, BuiltinType::Timestamp].map(BuiltinType::canonical_name));

    let canonical = |types: &[BuiltinType]| names(types.iter().map(|ty| ty.canonical_name()));
    // Option and Result own their constructors. A constructor with no payload
    // is a constant, not a type-like name.
    let mut constructors = Vec::new();
    let mut none = Vec::new();
    for ty in [BuiltinType::Option, BuiltinType::Result] {
        let declaration = ty
            .generic_enum()
            .ok_or_else(|| format!("{} is not a generic enum", ty.canonical_name()))?;
        for variant in declaration.variants {
            if variant.payload_type_args.is_empty() {
                none.push(variant.name);
            } else {
                constructors.push(variant.name);
            }
        }
    }
    let marker_traits: Vec<String> = MarkerTrait::all()
        .map(|marker| marker.to_string())
        .collect();
    Ok(json!({
        "integer": integers,
        "float": floats,
        "primitive": primitives,
        "collections": canonical(&[BuiltinType::HashMap, BuiltinType::HashSet, BuiltinType::Vec]),
        "concurrency": canonical(&[
            BuiltinType::Stream,
            BuiltinType::Sink,
            BuiltinType::Task,
            BuiltinType::Generator,
        ]),
        "option_result": canonical(&[BuiltinType::Option, BuiltinType::Result]),
        "constructors": constructors,
        "none": none,
        "smart_pointers": canonical(&[BuiltinType::Rc, BuiltinType::Weak]),
        "other": canonical(&[BuiltinType::Range]),
        "marker_traits": marker_traits,
    }))
}
