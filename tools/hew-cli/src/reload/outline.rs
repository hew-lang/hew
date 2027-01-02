//! What a version of the source declares, independent of formatting.
//!
//! This tells which declarations an edit touched and what else names them.
//! Declarations are compared as syntax, without spans and comments. Whether a
//! running value still fits the new code is a question about resolved types,
//! which the compiler's slots answer.

use std::collections::{BTreeMap, BTreeSet};
use std::fmt;
use std::path::PathBuf;

use hew_compile::declaration_name;
use hew_parser::ast::{ActorDecl, FnDecl, Item, Program, Spanned, SupervisorDecl, TypeExpr};
use serde::Serialize;
use serde_json::Value;

/// One version of the program's own declarations. The standard library belongs
/// to the toolchain and cannot change while a program runs.
#[derive(Debug, Default)]
pub(super) struct Outline {
    /// Every declaration a type can name, under its unqualified name. Two
    /// modules' declarations of one name are compared together.
    types: BTreeMap<String, BTreeSet<TypeOutline>>,
    /// Functions, methods and foreign functions.
    pub(super) functions: BTreeMap<Name, BTreeSet<String>>,
    actors: BTreeMap<Name, ActorOutline>,
    pub(super) supervisors: BTreeMap<Name, String>,
    /// What each module imports, which decides what its names mean.
    imports: BTreeMap<String, Vec<String>>,
    /// Digests of the files the program includes while it compiles.
    pub(super) files: BTreeMap<PathBuf, Option<String>>,
}

/// A declaration's module, empty for the entry file, and its name there.
/// People are shown the name alone, without the mark a macro leaves on it.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct Name {
    module: String,
    item: String,
}

impl Name {
    fn new(module: &str, item: impl Into<String>) -> Self {
        Self {
            module: module.to_owned(),
            item: item.into(),
        }
    }

    pub(super) fn main() -> Self {
        Self::new("", "main")
    }
}

impl fmt::Display for Name {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(self.item.split('#').next().unwrap_or(&self.item))
    }
}

#[derive(Debug, PartialEq, Eq, PartialOrd, Ord)]
struct TypeOutline {
    module: String,
    /// The declaration without the code written inside it.
    shape: String,
    /// The whole declaration, with the code written inside it.
    text: String,
}

#[derive(Debug, Default, PartialEq, Eq)]
struct ActorOutline {
    field_names: Vec<String>,
    /// Field names and types.
    fields: String,
    /// Everything fixed when an actor is spawned: initial values, mailbox,
    /// attributes, periodic handlers, and which lifecycle hooks exist.
    construction: String,
    /// Receive handlers in declaration order, with their written form.
    handlers: Vec<(String, String)>,
}

impl Outline {
    pub(super) fn of(program: &Program) -> Self {
        let mut outline = Self::default();
        outline.items("", &program.items);
        if let Some(graph) = &program.module_graph {
            for (path, module) in &graph.modules {
                let standard = path
                    .segments
                    .first()
                    .is_some_and(|segment| segment.as_str() == "std");
                if !standard && *path != graph.root {
                    outline.items(&path.dotted(), &module.items);
                }
            }
        }
        outline
    }

    /// The names of the fields of the actor declared at `path`, such as
    /// `shop.Cart`, in order.
    pub(super) fn actor_fields(&self, path: &str) -> Option<&[String]> {
        let (module, item) = path.rsplit_once('.').unwrap_or(("", path));
        let actor = self.actors.get(&Name::new(module, item))?;
        Some(&actor.field_names)
    }

    /// The declarations `text` depends on, for comparing two versions of
    /// code written the same way. Any name that some declaration has counts.
    fn shape(&self, text: &str) -> String {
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
                pending.extend(words(&declaration.shape));
            }
        }
        for word in seen {
            for declaration in &self.types[&word] {
                shape += &declaration.module;
                shape += &declaration.shape;
                shape.push('\n');
            }
        }
        shape
    }

    /// Whether code written as `before` here and as `text` in `after` differs,
    /// also in the constants and types it names.
    pub(super) fn differs(&self, after: &Self, before: &str, text: &str) -> bool {
        before != text || self.shape(before) != after.shape(text)
    }

    /// What the function at `path` is written as, with the constants and types
    /// it names. Modules that share a name are read together, and so is
    /// everything called the same where no declaration has the name itself.
    pub(super) fn code(&self, path: &str) -> Vec<(&str, String)> {
        let spoken = spoken(path);
        let mut code: Vec<&str> = self
            .bodies()
            .filter(|(name, _)| *name == spoken)
            .map(|(_, body)| body)
            .collect();
        if code.is_empty() {
            // A trait's default method is written in the trait.
            let names = path.split(|letter: char| !letter.is_alphanumeric() && letter != '_');
            code.extend(
                names
                    .filter_map(|name| self.types.get(name))
                    .flatten()
                    .map(|declaration| declaration.text.as_str()),
            );
            code.extend(self.bodies_of(spoken.rsplit('.').next().unwrap_or(&spoken)));
        }
        code.into_iter()
            .map(|text| (text, self.shape(text)))
            .collect()
    }

    /// Whether the function or handler written as `text` may still be in a
    /// loop it entered before a change.
    pub(super) fn may_loop(text: &str) -> bool {
        ["\"Loop\":", "\"While\":", "\"WhileLet\":", "\"For\":"]
            .iter()
            .any(|statement| text.contains(statement))
    }

    /// Every body of this version, by the name people know it under.
    pub(super) fn bodies(&self) -> impl Iterator<Item = (String, &str)> {
        let functions = self.functions.iter().flat_map(|(name, bodies)| {
            bodies
                .iter()
                .map(move |body| (name.to_string(), body.as_str()))
        });
        let handlers = self.actors.iter().flat_map(|(name, actor)| {
            actor
                .handlers
                .iter()
                .map(move |(handler, body)| (format!("{name}.{handler}"), body.as_str()))
        });
        functions.chain(handlers)
    }

    /// The bodies of the functions and methods called `name`.
    pub(super) fn bodies_of(&self, name: &str) -> Vec<&str> {
        self.bodies()
            .filter(|(known, _)| known.rsplit('.').next() == Some(name))
            .map(|(_, body)| body)
            .collect()
    }

    /// Display names of what `after` adds, edits or removes, apart from
    /// `main`.
    pub(super) fn changes(&self, after: &Self) -> Vec<String> {
        let mut names = Vec::new();
        let mut add = |name: String| {
            if !names.contains(&name) {
                names.push(name);
            }
        };
        for (name, function) in &after.functions {
            if *name != Name::main() && self.functions.get(name) != Some(function) {
                add(name.to_string());
            }
        }
        for (name, actor) in &after.actors {
            let Some(earlier) = self.actors.get(name) else {
                add(name.to_string());
                continue;
            };
            let mut edited = false;
            for handler in &actor.handlers {
                if !earlier.handlers.contains(handler) {
                    add(format!("{name}.{}", handler.0));
                    edited = true;
                }
            }
            if !edited && earlier != actor {
                add(name.to_string());
            }
        }
        for (name, declarations) in &after.types {
            if self.types.get(name) != Some(declarations) {
                add(name.clone());
            }
        }
        for (name, supervisor) in &after.supervisors {
            if self.supervisors.get(name) != Some(supervisor) {
                add(name.to_string());
            }
        }
        for (path, digest) in &after.files {
            if self.files.get(path) != Some(digest) {
                let name = path.file_name().unwrap_or(path.as_os_str());
                add(name.to_string_lossy().into_owned());
            }
        }
        let functions = self
            .functions
            .keys()
            .filter(|name| **name != Name::main() && !after.functions.contains_key(*name));
        let actors = self
            .actors
            .keys()
            .filter(|name| !after.actors.contains_key(*name));
        for name in functions.chain(actors) {
            add(format!("{name} (removed)"));
        }
        if names.is_empty() && self.imports != after.imports {
            names.push("the imports".to_owned());
        }
        names
    }

    /// The actors `after` starts differently than this version does.
    pub(super) fn started_differently(&self, after: &Self) -> Vec<String> {
        self.actors
            .iter()
            .filter(|(name, actor)| {
                after.actors.get(*name).is_some_and(|started| {
                    self.differs(after, &actor.construction, &started.construction)
                })
            })
            .map(|(name, _)| name.to_string())
            .collect()
    }

    fn items(&mut self, module: &str, items: &[Spanned<Item>]) {
        for (item, _) in items {
            self.item(module, item);
        }
    }

    fn item(&mut self, module: &str, item: &Item) {
        match item {
            Item::Import(import) => self
                .imports
                .entry(module.to_owned())
                .or_default()
                .push(written(import)),
            Item::Function(function) => self.function(module, None, function),
            Item::Impl(implementation) => {
                let owner = type_name(&implementation.target_type.0);
                let implemented = implementation.trait_bound.as_ref();
                let name = implemented.map_or_else(
                    || format!("impl {owner}"),
                    |bound| format!("impl {} for {owner}", bound.path),
                );
                let header = written(&(
                    &implementation.type_params,
                    &implementation.trait_bound,
                    &implementation.target_type,
                    &implementation.where_clause,
                    &implementation.type_aliases,
                ));
                self.declare(module, &name, header.clone(), header);
                for method in &implementation.methods {
                    self.function(module, Some(&owner), method);
                }
            }
            Item::TypeDecl(ty) => self.ty(module, ty.name.name.as_str(), ty),
            Item::TypeAlias(alias) => self.ty(module, alias.name.name.as_str(), alias),
            Item::Record(record) => self.ty(module, record.name.name.as_str(), record),
            Item::Const(constant) => self.ty(module, constant.name.name.as_str(), constant),
            Item::Machine(machine) => self.ty(module, machine.name.name.as_str(), machine),
            Item::Trait(declaration) => {
                self.ty(module, declaration.name.name.as_str(), declaration);
            }
            Item::Actor(actor) => {
                let name = actor.name.name.as_str();
                self.actors.insert(
                    Name::new(module, declaration_name(actor.name)),
                    ActorOutline::of(actor),
                );
                for method in &actor.methods {
                    self.function(module, Some(name), method);
                }
            }
            Item::Supervisor(supervisor) => {
                let name = supervisor.name.name.as_str();
                let text = written(supervisor);
                self.supervisors
                    .insert(Name::new(module, name), text.clone());
                self.declare(module, name, supervisor_shape(supervisor), text);
                for method in &supervisor.methods {
                    self.function(module, Some(name), method);
                }
            }
            Item::ExternBlock(block) => {
                for function in &block.functions {
                    self.functions
                        .entry(Name::new(module, function.name.name.as_str()))
                        .or_default()
                        .insert(written(&(&block.abi, function)));
                }
            }
            Item::Macro(_) | Item::MacroCall(_) => {}
        }
    }

    fn ty(&mut self, module: &str, name: &str, declaration: &impl Serialize) {
        let value = syntax(declaration);
        let mut shape = value.clone();
        remove_code(&mut shape);
        self.declare(module, name, shape.to_string(), value.to_string());
    }

    fn declare(&mut self, module: &str, name: &str, shape: String, text: String) {
        self.types
            .entry(name.to_owned())
            .or_default()
            .insert(TypeOutline {
                module: module.to_owned(),
                shape,
                text,
            });
    }

    fn function(&mut self, module: &str, owner: Option<&str>, function: &FnDecl) {
        let name = function.name.name.as_str();
        let name = owner.map_or_else(|| name.to_owned(), |owner| format!("{owner}.{name}"));
        self.functions
            .entry(Name::new(module, name))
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
                .any(|attribute| attribute.name == "on")
            {
                construction.push(syntax(&method.attributes));
            }
        }
        for handler in &actor.receive_fns {
            if handler
                .attributes
                .iter()
                .any(|attribute| attribute.name == "every")
            {
                construction.push(syntax(&(&handler.name, &handler.attributes)));
            }
        }
        Self {
            field_names: actor
                .fields
                .iter()
                .map(|field| field.name.name.as_str().to_owned())
                .collect(),
            fields: actor
                .fields
                .iter()
                .map(|field| syntax(&(&field.name, &field.ty)))
                .collect::<Value>()
                .to_string(),
            construction: Value::Array(construction).to_string(),
            handlers: actor
                .receive_fns
                .iter()
                .map(|handler| (handler.name.name.as_str().to_owned(), written(handler)))
                .collect(),
        }
    }
}

/// The name people know the compiler's `path` under: `Key.hash` for
/// `shop.Key::<impl Hash for Key>::hash`, and `total` for `shop.total`.
pub(super) fn spoken(path: &str) -> String {
    let last = |path: &str| path.rsplit('.').next().unwrap_or(path).to_owned();
    match (path.split_once("::"), path.rsplit_once("::")) {
        (Some((owner, _)), Some((_, name))) => format!("{}.{name}", last(owner)),
        _ => last(path),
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
            // A macro's marks count its uses, which any edit may change.
            object.retain(|key, value| {
                !matches!(key.as_str(), "doc_comment" | "ctx" | "body_context")
                    && !is_position(value)
            });
            object.values_mut().for_each(remove_positions);
        }
        _ => {}
    }
}

/// The children a supervisor's handle reaches, by position.
fn supervisor_shape(supervisor: &SupervisorDecl) -> String {
    let children: Vec<_> = supervisor
        .children
        .iter()
        .map(|child| {
            syntax(&(
                &child.name,
                &child.actor_type,
                &child.type_args,
                &child.kind,
            ))
        })
        .collect();
    written(&(&supervisor.name, &supervisor.type_params, children))
}

/// Leave a declaration's data: drop the default bodies of a trait's methods,
/// and what a machine does when it moves between states.
fn remove_code(declaration: &mut Value) {
    match declaration {
        Value::Array(values) => values.iter_mut().for_each(remove_code),
        Value::Object(object) => {
            for code in ["transitions", "parent_transitions", "entry", "exit"] {
                object.remove(code);
            }
            if let Some(method) = object.get_mut("Method").and_then(Value::as_object_mut) {
                let has_default = method.remove("body").is_some_and(|body| !body.is_null());
                method.insert("has_default".into(), has_default.into());
            }
            object.values_mut().for_each(remove_code);
        }
        _ => {}
    }
}

/// The identifiers in a piece of written syntax.
pub(super) fn words(text: &str) -> Vec<String> {
    fn collect(value: &Value, names: &mut Vec<String>) {
        match value {
            Value::Array(values) => values.iter().for_each(|value| collect(value, names)),
            Value::Object(object) => {
                if let Some(Value::String(name)) = object.get("name") {
                    names.push(name.clone());
                }
                object.values().for_each(|value| collect(value, names));
            }
            _ => {}
        }
    }
    let mut names = Vec::new();
    if let Ok(value) = serde_json::from_str(text) {
        collect(&value, &mut names);
    }
    names
}

#[cfg(test)]
mod tests {
    use super::*;

    fn outline(source: &str) -> Outline {
        let parsed = hew_parser::parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        Outline::of(&parsed.program)
    }

    /// The shape of code that names `name` and nothing else.
    fn shape(outline: &Outline, name: &str) -> String {
        outline.shape(&serde_json::json!({ "name": name }).to_string())
    }

    #[test]
    fn layout_and_comments_are_not_changes() {
        let one = outline("type P { x: i64; }\nfn f() -> i64 { 1 }");
        let two =
            outline("// note\ntype P {\n    x: i64;\n}\n\n/// Doc.\nfn f() -> i64 {\n    1\n}");
        assert_eq!(one.functions, two.functions);
        assert!(one.changes(&two).is_empty());
    }

    #[test]
    fn a_shape_covers_the_types_a_type_is_built_from() {
        let one = outline("type Inner { a: i64; b: i64; }\ntype Outer { inner: Vec<Inner>; }");
        let two = outline("type Inner { b: i64; a: i64; }\ntype Outer { inner: Vec<Inner>; }");
        assert_ne!(shape(&one, "Outer"), shape(&two, "Outer"));
        assert_eq!(shape(&one, "i64"), shape(&two, "i64"));
    }

    #[test]
    fn a_trait_is_its_methods_and_not_their_default_bodies() {
        let one = outline("trait T { fn f(self) -> i64 { 1 } fn g(self); }");
        let body = outline("trait T { fn f(self) -> i64 { 2 } fn g(self); }");
        let order = outline("trait T { fn g(self); fn f(self) -> i64 { 1 } }");
        assert_eq!(shape(&one, "T"), shape(&body, "T"));
        assert_ne!(shape(&one, "T"), shape(&order, "T"));
    }

    #[test]
    fn an_initial_value_is_construction_and_not_a_field() {
        let one = outline("actor A { var n: i64 = 0; receive fn f() {} }");
        let two = outline("actor A { var n: i64 = 1; receive fn f() {} }");
        let name = Name::new("", "A");
        assert_eq!(one.actors[&name].fields, two.actors[&name].fields);
        assert_eq!(one.started_differently(&two), ["A"]);
    }

    #[test]
    fn a_new_periodic_handler_changes_how_an_actor_starts() {
        let one = outline("actor A { receive fn f() {} }");
        let two = outline("actor A { receive fn f() {} #[every(1s)] receive fn tick() {} }");
        assert_eq!(one.started_differently(&two), ["A"]);
    }

    #[test]
    fn a_transition_is_code_and_a_state_is_data() {
        let source = |fields: &str, next: &str| {
            outline(&format!(
                "machine Light {{ events {{ Go; }} state On {{ {fields} }} state Off; \
                 on Go: On => Off; on Go: Off => On {{ n: {next} }} }}"
            ))
        };
        let one = source("n: i64;", "1");
        let transition = source("n: i64;", "2");
        let state = source("n: i32;", "1");
        assert_eq!(one.changes(&transition), ["Light"]);
        assert_eq!(shape(&one, "Light"), shape(&transition, "Light"));
        assert_ne!(shape(&one, "Light"), shape(&state, "Light"));
    }

    #[test]
    fn a_supervisor_is_its_children_in_order() {
        let source = |children: &str| {
            outline(&format!(
                "actor A {{ var n: i64; }} actor B {{ }} supervisor App {{ {children} }}"
            ))
        };
        let one = source("child a: A { n: 1 }; child b: B;");
        let argument = source("child a: A { n: 2 }; child b: B;");
        let order = source("child b: B; child a: A { n: 1 };");
        assert_eq!(one.changes(&argument), ["App"]);
        assert_eq!(shape(&one, "App"), shape(&argument, "App"));
        assert_ne!(shape(&one, "App"), shape(&order, "App"));
    }

    #[test]
    fn foreign_functions_and_imports_are_compared() {
        let one = outline("import one as r; extern \"C\" { fn f(); }");
        let import = outline("import two as r; extern \"C\" { fn f(); }");
        let foreign = outline("import one as r; extern \"C\" { fn f(value: i32); }");
        assert_eq!(one.changes(&import), ["the imports"]);
        assert_eq!(one.changes(&foreign), ["f"]);
    }

    #[test]
    fn what_an_implementation_is_for_is_compared() {
        let source = |of: &str| {
            outline(&format!(
                "trait A {{ fn f(self) {{}} }} trait B {{ fn f(self) {{}} }} type P {{}} impl {of} for P {{}}"
            ))
        };
        assert_eq!(source("A").changes(&source("B")), ["impl B for P"]);
    }

    #[test]
    fn a_word_of_the_syntax_tree_is_not_a_name() {
        let source = |field: &str| {
            outline(&format!(
                "type Named {{ n: {field}; }} fn f(p: i64) -> i64 {{ p }}"
            ))
        };
        let (one, two) = (source("i64"), source("i32"));
        let body = one.bodies_of("f")[0];
        assert!(!one.differs(&two, body, body));
    }

    #[test]
    fn a_constant_is_part_of_what_uses_it() {
        let source = |start: i64| {
            outline(&format!(
                "const START: i64 = {start}; actor A {{ var n: i64 = START; receive fn f() {{}} }}"
            ))
        };
        assert_eq!(source(1).started_differently(&source(2)), ["A"]);
        assert_eq!(source(1).started_differently(&source(1)), [""; 0]);
    }
}
