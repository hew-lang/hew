//! What a version of the source declares, independent of formatting.
//!
//! Code compiled from two versions of a program may run side by side, so a
//! value may cross between them only when both declare its type alike. Storage
//! alone does not show that: swapping two `i64` fields keeps it. Declarations
//! are therefore compared as syntax, without spans and comments.

use std::collections::{BTreeMap, BTreeSet};

use hew_parser::ast::{ActorDecl, FnDecl, ImportDecl, Item, Program, Spanned, TypeExpr};
use serde::Serialize;
use serde_json::Value;

/// One version of the program's own declarations. The standard library belongs
/// to the toolchain and cannot change while a program runs.
#[derive(Debug, Default)]
pub(super) struct Outline {
    /// Every declaration a type can name, under its unqualified name. Two
    /// modules' declarations of one name are compared together.
    types: BTreeMap<String, BTreeSet<String>>,
    /// Functions and methods by display name.
    pub(super) functions: BTreeMap<String, BTreeSet<String>>,
    pub(super) actors: BTreeMap<String, ActorOutline>,
    pub(super) supervisors: BTreeMap<String, String>,
}

#[derive(Debug, Default, PartialEq, Eq)]
pub(super) struct ActorOutline {
    /// Field names and types.
    pub(super) fields: String,
    /// Everything fixed when an actor is spawned: initial values, mailbox,
    /// attributes, and which lifecycle hooks exist.
    pub(super) construction: String,
    /// Receive handlers in declaration order, with their written form.
    pub(super) handlers: Vec<(String, String)>,
}

impl Outline {
    pub(super) fn of(program: &Program) -> Self {
        let mut outline = Self::default();
        outline.items(&program.items);
        if let Some(graph) = &program.module_graph {
            for (path, module) in &graph.modules {
                let standard = path
                    .segments
                    .first()
                    .is_some_and(|segment| segment.as_str() == "std");
                if !standard && *path != graph.root {
                    outline.items(&module.items);
                }
            }
        }
        outline
    }

    /// The declarations `text` depends on, for comparing two versions of a
    /// type written the same way. Any word that names a declaration counts.
    pub(super) fn shape(&self, text: &str) -> String {
        let mut shape = String::new();
        let mut seen = BTreeSet::new();
        let mut pending = words(text);
        while let Some(word) = pending.pop() {
            let Some(declarations) = self.types.get(&word) else {
                continue;
            };
            if !seen.insert(word) {
                continue;
            }
            for declaration in declarations {
                pending.extend(words(declaration));
            }
        }
        for word in seen {
            for declaration in &self.types[&word] {
                shape += declaration;
                shape.push('\n');
            }
        }
        shape
    }

    /// Names of the types and constants `after` declares differently.
    pub(super) fn changed_types(&self, after: &Self) -> Vec<String> {
        after
            .types
            .iter()
            .filter(|(name, declarations)| self.types.get(*name) != Some(declarations))
            .map(|(name, _)| name.clone())
            .collect()
    }

    fn items(&mut self, items: &[Spanned<Item>]) {
        for (item, _) in items {
            self.item(item);
        }
    }

    fn item(&mut self, item: &Item) {
        match item {
            Item::Import(import) => self.file_import(import),
            Item::Function(function) => self.function(None, function),
            Item::Impl(implementation) => {
                let owner = type_name(&implementation.target_type.0);
                for method in &implementation.methods {
                    self.function(Some(&owner), method);
                }
            }
            Item::TypeDecl(ty) => self.ty(ty.name.name.as_str(), ty),
            Item::TypeAlias(alias) => self.ty(alias.name.name.as_str(), alias),
            Item::Record(record) => self.ty(record.name.name.as_str(), record),
            Item::Machine(machine) => self.ty(machine.name.name.as_str(), machine),
            Item::Const(constant) => self.ty(constant.name.name.as_str(), constant),
            // A method table is laid out by the trait's methods, not by the
            // default bodies.
            Item::Trait(declaration) => self.ty(declaration.name.name.as_str(), declaration),
            Item::Actor(actor) => {
                self.actors
                    .insert(actor.name.name.as_str().to_owned(), ActorOutline::of(actor));
                for method in &actor.methods {
                    self.function(Some(actor.name.name.as_str()), method);
                }
            }
            Item::Supervisor(supervisor) => {
                self.supervisors.insert(
                    supervisor.name.name.as_str().to_owned(),
                    written(supervisor),
                );
            }
            Item::Macro(_) | Item::MacroCall(_) | Item::ExternBlock(_) => {}
        }
    }

    fn file_import(&mut self, import: &ImportDecl) {
        if import.file_path.is_some() {
            if let Some(items) = &import.resolved_items {
                self.items(items);
            }
        }
    }

    fn ty(&mut self, name: &str, declaration: &impl Serialize) {
        let mut value = syntax(declaration);
        remove_bodies(&mut value);
        self.types
            .entry(name.to_owned())
            .or_default()
            .insert(value.to_string());
    }

    fn function(&mut self, owner: Option<&str>, function: &FnDecl) {
        let name = owner.map_or_else(
            || function.name.name.as_str().to_owned(),
            |owner| format!("{owner}.{}", function.name.name.as_str()),
        );
        self.functions
            .entry(name)
            .or_default()
            .insert(written(function));
    }
}

impl ActorOutline {
    fn of(actor: &ActorDecl) -> Self {
        let mut construction = vec![
            syntax(&actor.mailbox),
            syntax(&actor.is_background),
            syntax(&actor.max_heap_bytes),
            syntax(&actor.init),
        ];
        for field in &actor.fields {
            construction.push(syntax(&field.default));
        }
        for method in &actor.methods {
            if method
                .attributes
                .iter()
                .any(|attribute| attribute.name.as_str() == "on")
            {
                construction.push(syntax(&method.attributes));
            }
        }
        Self {
            fields: actor
                .fields
                .iter()
                .map(|field| written(&(&field.name, &field.ty)))
                .collect(),
            construction: Value::Array(construction).to_string(),
            handlers: actor
                .receive_fns
                .iter()
                .map(|handler| (handler.name.name.as_str().to_owned(), written(handler)))
                .collect(),
        }
    }
}

fn type_name(ty: &TypeExpr) -> String {
    match ty {
        TypeExpr::Named { path, .. } => path.to_string(),
        _ => "impl".to_owned(),
    }
}

/// A declaration's syntax as comparable text.
fn written(declaration: &impl Serialize) -> String {
    syntax(declaration).to_string()
}

/// A declaration's syntax tree without source positions and documentation.
fn syntax(declaration: &impl Serialize) -> Value {
    let mut value = serde_json::to_value(declaration).unwrap_or(Value::Null);
    remove_positions(&mut value);
    value
}

fn is_position(value: &Value) -> bool {
    value.as_object().is_some_and(|object| {
        object.len() == 2 && object.contains_key("start") && object.contains_key("end")
    })
}

fn remove_positions(value: &mut Value) {
    match value {
        Value::Array(values) => {
            values.retain(|value| !is_position(value));
            values.iter_mut().for_each(remove_positions);
        }
        Value::Object(object) => {
            object.retain(|key, value| key != "doc_comment" && !is_position(value));
            object.values_mut().for_each(remove_positions);
        }
        _ => {}
    }
}

/// Drop the default bodies of a trait's methods.
fn remove_bodies(value: &mut Value) {
    if let Some(items) = value.get_mut("items").and_then(Value::as_array_mut) {
        for method in items.iter_mut().filter_map(|item| item.get_mut("Method")) {
            if let Some(method) = method.as_object_mut() {
                let has_default = method.remove("body").is_some_and(|body| !body.is_null());
                method.insert("has_default".into(), has_default.into());
            }
        }
    }
}

/// The identifiers in a piece of syntax or a rendered type.
pub(super) fn words(text: &str) -> Vec<String> {
    text.split(|character: char| !(character.is_alphanumeric() || character == '_'))
        .filter(|word| !word.is_empty())
        .map(str::to_owned)
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn outline(source: &str) -> Outline {
        let parsed = hew_parser::parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        Outline::of(&parsed.program)
    }

    #[test]
    fn layout_and_comments_are_not_changes() {
        let one = outline("type P { x: i64; }\nfn f() -> i64 { 1 }");
        let two =
            outline("// note\ntype P {\n    x: i64;\n}\n\n/// Doc.\nfn f() -> i64 {\n    1\n}");
        assert_eq!(one.functions, two.functions);
        assert!(one.changed_types(&two).is_empty());
    }

    #[test]
    fn a_shape_covers_the_types_a_type_is_built_from() {
        let one = outline("type Inner { a: i64; b: i64; }\ntype Outer { inner: Vec<Inner>; }");
        let two = outline("type Inner { b: i64; a: i64; }\ntype Outer { inner: Vec<Inner>; }");
        assert_ne!(one.shape("Outer"), two.shape("Outer"));
        assert_eq!(one.shape("i64"), two.shape("i64"));
    }

    #[test]
    fn a_trait_is_its_methods_and_not_their_default_bodies() {
        let one = outline("trait T { fn f(self) -> i64 { 1 } fn g(self); }");
        let body = outline("trait T { fn f(self) -> i64 { 2 } fn g(self); }");
        let order = outline("trait T { fn g(self); fn f(self) -> i64 { 1 } }");
        assert_eq!(one.shape("T"), body.shape("T"));
        assert_ne!(one.shape("T"), order.shape("T"));
    }

    #[test]
    fn an_initial_value_is_construction_and_not_a_field() {
        let one = outline("actor A { var n: i64 = 0; receive fn f() {} }");
        let two = outline("actor A { var n: i64 = 1; receive fn f() {} }");
        assert_eq!(one.actors["A"].fields, two.actors["A"].fields);
        assert_ne!(one.actors["A"].construction, two.actors["A"].construction);
    }
}
