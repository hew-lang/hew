//! Compose interface signatures after imports resolve and before registration.

use super::{
    Builder, FreshSpans, Ident, Item, PathBuf, Span, Spanned, TypeError, TypeErrorKind, TypeExpr,
};
use crate::check::Checker;
use hew_parser::ast::{ActorDecl, ImportDecl, ReceiveFnDecl, TraitBound};
use rustc_hash::FxHashMap as HashMap;
use std::collections::VecDeque;

fn invalid(span: &Span, message: impl Into<String>) -> TypeError {
    TypeError::new(TypeErrorKind::ServiceInterface, span.clone(), message)
}

struct Parent<'a> {
    actor: &'a ActorDecl,
    import: Option<&'a ImportDecl>,
    ordinal: Option<usize>,
}

fn parent<'a>(
    items: &'a [Spanned<Item>],
    sources: &[PathBuf],
    child: usize,
    bound: &TraitBound,
) -> Result<Parent<'a>, TypeError> {
    let (name, span) = bound.path.segments.last().expect("parsed interface name");
    let unknown_parent = || {
        TypeError::new(
            TypeErrorKind::UndefinedType,
            span.clone(),
            format!(
                "unknown parent interface `{}`. Declare or import an interface and use its name or module-qualified name",
                bound.path
            ),
        )
    };
    let qualifier = match bound.path.segments.as_slice() {
        [_] => None,
        [(module, _), _] => Some(*module),
        _ => return Err(unknown_parent()),
    };
    let mut parents = Vec::new();
    for (index, (item, _)) in items.iter().enumerate() {
        match item {
            Item::Actor(actor)
                if qualifier.is_none() && actor.name == *name && actor.is_interface =>
            {
                parents.push(Parent {
                    actor,
                    import: None,
                    ordinal: Some(index),
                });
            }
            Item::Import(import) if sources.get(child) == sources.get(index) => {
                let Some(imported) = &import.resolved_items else {
                    continue;
                };
                for (item, _) in imported.iter() {
                    let Item::Actor(actor) = item else { continue };
                    if !actor.is_interface || !actor.visibility.is_pub() {
                        continue;
                    }
                    let visible = match qualifier {
                        Some(module) => {
                            import.module_binding() == Some(module) && actor.name == *name
                        }
                        None if import.publishes_file_items() => actor.name == *name,
                        None => {
                            Checker::resolve_import_name(&import.spec, actor.name.name.as_str())
                                .as_deref()
                                == Some(name.name.as_str())
                        }
                    };
                    // The same module can be selected more than once. Its
                    // qualified interface is still one parent.
                    if visible
                        && !parents.iter().any(|parent| {
                            parent.actor.name == actor.name
                                && parent.import.is_some_and(|previous| {
                                    previous.file_path == import.file_path
                                        && previous.path.to_string() == import.path.to_string()
                                })
                        })
                    {
                        parents.push(Parent {
                            actor,
                            import: Some(import),
                            ordinal: None,
                        });
                    }
                }
            }
            _ => {}
        }
    }
    match parents.len() {
        1 => Ok(parents.pop().unwrap()),
        0 => Err(unknown_parent()),
        _ => Err(TypeError::new(
            TypeErrorKind::AmbiguousType,
            span.clone(),
            format!(
                "ambiguous parent interface `{}`. Qualify the parent with its module",
                bound.path
            ),
        )),
    }
}

/// Signature copies belong to the child. A diagnostic on a copied node points
/// to the parent reference in the child's own source file.
struct Instantiate<'a> {
    builder: &'a mut Builder,
    arguments: HashMap<Ident, &'a Spanned<TypeExpr>>,
    import: Option<&'a ImportDecl>,
    error: Option<TypeError>,
}

impl FreshSpans for Instantiate<'_> {
    fn fresh_span(&mut self, copied: &Span) -> Span {
        self.builder.fresh_span(copied)
    }

    fn refresh_type(&mut self, ty: &mut Spanned<TypeExpr>) {
        match &mut ty.0 {
            TypeExpr::Named { path, type_args } => {
                if let Some(arg) = path.as_single().and_then(|name| self.arguments.get(&name)) {
                    if type_args.is_some() {
                        self.error = Some(invalid(
                            &self.builder.origin,
                            "an interface type parameter cannot take arguments. Remove the arguments",
                        ));
                    }
                    ty.clone_from(arg);
                    self.builder.refresh_type(ty);
                    return;
                }
                if let Some(import) = self.import {
                    let name = path.last().expect("parsed type name");
                    let text = name.name.as_str();
                    if path.as_single().is_none() {
                        self.error = Some(invalid(
                            &self.builder.origin,
                            format!("cannot inherit qualified type `{path}` across modules. Name the type directly in the parent and import it with the interface"),
                        ));
                    } else if !crate::ty::is_reserved_type_name(text)
                        && crate::builtin_type::lookup_builtin_type(text).is_none()
                        && !import.publishes_file_items()
                    {
                        if let Some(alias) = Checker::resolve_import_name(&import.spec, text) {
                            path.segments[0].0 = Ident::new(&alias);
                        } else if let Some(module) = import.module_binding() {
                            path.segments.insert(0, (module, ty.1.clone()));
                        } else {
                            self.error = Some(invalid(
                                &self.builder.origin,
                                format!("import `{name}` with the parent interface"),
                            ));
                        }
                    }
                }
            }
            TypeExpr::QualifiedAssocPath(_)
            | TypeExpr::TraitObject(_)
            | TypeExpr::Function {
                type_params: Some(_),
                ..
            } => {
                self.error = Some(invalid(
                    &self.builder.origin,
                    "cannot inherit an unresolved interface member type. Use a concrete type in the parent signature",
                ));
            }
            _ => {}
        }
        self.refresh_type_parts(ty);
    }
}

fn refresh(signature: &mut ReceiveFnDecl, spans: &mut impl FreshSpans) {
    signature.span = spans.fresh_span(&signature.span);
    for param in &mut signature.params {
        param.name_span = spans.fresh_span(&param.name_span);
        spans.refresh_type(&mut param.ty);
    }
    if let Some(result) = &mut signature.return_type {
        spans.refresh_type(result);
    }
}

fn same_signature(left: &ReceiveFnDecl, right: &ReceiveFnDecl) -> bool {
    struct Erase;
    impl FreshSpans for Erase {
        fn fresh_span(&mut self, _: &Span) -> Span {
            0..0
        }
    }
    let shape = |signature: &ReceiveFnDecl| {
        let mut signature = signature.clone();
        refresh(&mut signature, &mut Erase);
        (signature.params, signature.return_type)
    };
    shape(left) == shape(right)
}

fn inherit(
    signatures: &mut Vec<ReceiveFnDecl>,
    parent: &Parent<'_>,
    bound: &TraitBound,
    builder: &mut Builder,
) -> Result<(), TypeError> {
    let span = &bound.path.segments.last().expect("parsed interface name").1;
    let args = bound.type_args.as_deref().unwrap_or_default();
    if !bound.assoc_type_bindings.is_empty() || parent.actor.type_params.len() != args.len() {
        return Err(invalid(
            span,
            format!(
                "interface `{}` expects {}. Supply only positional type arguments",
                bound.path,
                crate::error::count_of(parent.actor.type_params.len(), "type argument")
            ),
        ));
    }
    builder.origin = span.clone();
    let mut instantiation = Instantiate {
        builder,
        arguments: parent
            .actor
            .type_params
            .iter()
            .map(|p| p.name)
            .zip(args)
            .collect(),
        import: parent.import,
        error: None,
    };
    for mut signature in parent.actor.receive_fns.iter().cloned() {
        refresh(&mut signature, &mut instantiation);
        if let Some(error) = instantiation.error.take() {
            return Err(error);
        }
        if let Some(existing) = signatures.iter().find(|s| s.name == signature.name) {
            if !same_signature(existing, &signature) {
                return Err(invalid(
                    span,
                    format!("conflicting inherited signatures for `{}`. Give the operation the same parameters and return type in both parents or rename one operation", signature.name),
                ));
            }
        } else {
            signatures.push(signature);
        }
    }
    Ok(())
}

pub(super) fn compose(
    items: &mut [Spanned<Item>],
    sources: &[PathBuf],
    builder: &mut Builder,
) -> Result<(), TypeError> {
    let mut ready = VecDeque::new();
    let mut children: HashMap<usize, Vec<usize>> = HashMap::default();
    let mut pending = HashMap::default();
    for (index, (item, _)) in items.iter().enumerate() {
        let Item::Actor(actor) = item else { continue };
        if !actor.is_interface {
            continue;
        }
        for signature in &actor.receive_fns {
            if !signature.attributes.is_empty()
                || signature
                    .params
                    .iter()
                    .any(|p| p.default.is_some() || p.default_provider.is_some())
            {
                return Err(invalid(
                    &signature.span,
                    "interface operations cannot declare attributes or default arguments. Remove them from the interface",
                ));
            }
        }
        let mut waiting = 0;
        for bound in actor.super_traits.iter().flatten() {
            if let Some(base) = parent(items, sources, index, bound)?.ordinal {
                children.entry(base).or_default().push(index);
                waiting += 1;
            }
        }
        if waiting == 0 {
            ready.push_back(index);
        } else {
            pending.insert(index, waiting);
        }
    }

    // Resolve forward references without recursing down long inheritance
    // chains. The order of operations follows the written parents, regardless
    // of the order in which those parents became ready.
    while let Some(index) = ready.pop_front() {
        let Item::Actor(actor) = &items[index].0 else {
            unreachable!("only interface declarations enter the composition queue")
        };
        let mut signatures = Vec::new();
        for bound in actor.super_traits.iter().flatten() {
            inherit(
                &mut signatures,
                &parent(items, sources, index, bound)?,
                bound,
                builder,
            )?;
        }
        for own in &actor.receive_fns {
            if signatures.iter().any(|s| s.name == own.name) {
                return Err(TypeError::new(
                    TypeErrorKind::DuplicateDefinition,
                    own.span.clone(),
                    format!(
                        "duplicate interface operation `{}`. Remove the repeated declaration or rename it",
                        own.name
                    ),
                ));
            }
            signatures.push(own.clone());
        }
        let Item::Actor(actor) = &mut items[index].0 else {
            unreachable!("composition preserves the declaration at each ordinal")
        };
        actor.receive_fns = signatures;
        for child in children.remove(&index).unwrap_or_default() {
            let count = pending.get_mut(&child).expect("unresolved local parent");
            *count -= 1;
            if *count == 0 {
                pending.remove(&child);
                ready.push_back(child);
            }
        }
    }
    if let Some(first) = pending.keys().min() {
        return Err(invalid(
            &items[*first].1,
            "cycle in interface inheritance. Remove a parent to break the cycle",
        ));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::super::normalize;
    use hew_parser::ast::{Item, Program, TypeExpr};
    use hew_parser::module::{Module, ModuleGraph, ModuleImport, ModulePath};

    fn parse(source: &str) -> Program {
        let result = hew_parser::parse(source);
        assert!(result.errors.is_empty(), "{source}: {:?}", result.errors);
        result.program
    }

    #[test]
    fn interface_diamond_instantiates_once_in_parent_order() {
        let source = "interface Both: Left<i64> + Right { receive fn last(); }
                      interface Left<T>: Base<T> { receive fn left(); }
                      interface Right: Base<i64> { receive fn right(); }
                      interface Base<U> { receive fn read(key: U) -> Option<U>; }";
        let normalized = normalize(&parse(source)).unwrap().unwrap();
        let Item::Actor(both) = &normalized.program.items[0].0 else {
            panic!()
        };
        let Item::Actor(base) = &normalized.program.items[3].0 else {
            panic!()
        };
        assert_eq!(
            both.receive_fns
                .iter()
                .map(|s| s.name.to_string())
                .collect::<Vec<_>>(),
            ["read", "left", "right", "last"]
        );
        let inherited = &both.receive_fns[0];
        assert_ne!(inherited.span, base.receive_fns[0].span);
        assert_ne!(
            inherited.params[0].name_span,
            base.receive_fns[0].params[0].name_span
        );
        let TypeExpr::Named { path, .. } = &inherited.params[0].ty.0 else {
            panic!()
        };
        assert_eq!(path.to_string(), "i64");
        let origin = normalized.source_span(&inherited.params[0].ty.1).unwrap();
        assert_eq!(&source[origin.clone()], "Left");
    }

    #[test]
    fn interface_composition_refuses_invalid_contracts() {
        use super::TypeErrorKind;

        for (source, expected) in [
            (
                "interface A: B {} interface B: A {}",
                TypeErrorKind::ServiceInterface,
            ),
            ("interface A: Missing {}", TypeErrorKind::UndefinedType),
            (
                "actor Worker {} interface A: Worker {}",
                TypeErrorKind::UndefinedType,
            ),
            (
                "interface A<T> {} interface B: A {}",
                TypeErrorKind::ServiceInterface,
            ),
            (
                "interface A { receive fn f(x: i64 = 1); }",
                TypeErrorKind::ServiceInterface,
            ),
            (
                "interface A<T> { receive fn f() -> T; } interface B: A<i64> + A<bool> {}",
                TypeErrorKind::ServiceInterface,
            ),
            (
                "interface A { receive fn f(); } interface B: A { receive fn f(); }",
                TypeErrorKind::DuplicateDefinition,
            ),
        ] {
            let errors = normalize(&parse(source)).unwrap_err();
            assert!(
                errors.iter().any(|e| e.kind == expected),
                "{source}: {errors:?}"
            );
        }
    }

    #[test]
    fn interface_imports_project_composed_signatures_and_module_diagnostics() {
        let mut program = parse("import api as roles; interface Both: roles.Reader {}");
        let mut graph = ModuleGraph::new(ModulePath::root());
        let api = ModulePath::new(["api"]);
        let dependency =
            parse("interface Base { receive fn read() -> i64; } pub interface Reader: Base {}");
        graph
            .add_module(Module {
                id: api.clone(),
                items: dependency.items.into(),
                imports: vec![],
                source_paths: vec![],
                doc: None,
            })
            .unwrap();
        graph
            .add_module(Module {
                id: ModulePath::root(),
                items: program.items.clone().into(),
                imports: vec![ModuleImport {
                    target: api.clone(),
                    spec: None,
                    span: program.items[0].1.clone(),
                }],
                source_paths: vec![],
                doc: None,
            })
            .unwrap();
        graph.topo_order = vec![api.clone(), ModulePath::root()];
        program.module_graph = Some(graph);
        let normalized = normalize(&program).unwrap().unwrap();
        let Item::Actor(both) = &normalized.program.items[1].0 else {
            panic!()
        };
        assert_eq!(both.receive_fns[0].name.to_string(), "read");
        let graph = program.module_graph.as_mut().unwrap();
        graph.modules.get_mut(&api).unwrap().items =
            parse("pub interface Reader: Missing {}").items.into();
        let errors = normalize(&program).unwrap_err();
        assert_eq!(errors[0].source_module.as_deref(), Some("api"));
    }
}
