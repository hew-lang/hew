//! Declaration-site default expressions become ordinary checked function bodies.

#[allow(
    clippy::wildcard_imports,
    reason = "normalization helpers share their parent AST construction context"
)]
use super::*;
use hew_parser::ast::{Param, TraitItem, TypeParam};

pub(super) fn has(item: &Item) -> bool {
    let params = |params: &[Param]| params.iter().any(|param| param.default.is_some());
    match item {
        Item::Function(function) => params(&function.params),
        Item::Impl(implementation) => implementation.methods.iter().any(|f| params(&f.params)),
        Item::Actor(actor) => {
            actor.init.as_ref().is_some_and(|init| params(&init.params))
                || actor.receive_fns.iter().any(|f| params(&f.params))
                || actor.methods.iter().any(|f| params(&f.params))
        }
        Item::Supervisor(supervisor) => {
            params(&supervisor.params)
                || supervisor
                    .methods
                    .iter()
                    .any(|method| params(&method.params))
        }
        Item::Trait(declaration) => declaration
            .items
            .iter()
            .any(|item| matches!(item, TraitItem::Method(method) if params(&method.params))),
        _ => false,
    }
}
pub(super) fn contains_defaults(program: &Program) -> bool {
    program.items.iter().any(|(item, _)| has(item))
        || program.module_graph.as_ref().is_some_and(|graph| {
            graph
                .modules
                .values()
                .any(|module| module.items.iter().any(|(item, _)| has(item)))
        })
}

impl Builder {
    pub(super) fn normalize_defaults(
        &mut self,
        item: &mut Item,
        errors: &mut Vec<TypeError>,
    ) -> Vec<Spanned<Item>> {
        let mut free = Vec::new();
        match item {
            Item::Function(function) => {
                for helper in self.default_helpers(function, &[], false) {
                    let span = helper.fn_span.clone();
                    free.push((Item::Function(helper), span));
                }
            }
            Item::Impl(implementation) => {
                let mut associated = Vec::new();
                for method in &mut implementation.methods {
                    if let Some(bound) = &implementation.trait_bound {
                        for param in &method.params {
                            if let Some(default) = &param.default {
                                errors.push(TypeError::new(
                                    TypeErrorKind::TraitImplSignatureMismatch { trait_name: bound.path.to_string(), method_name: method.name.to_string(), detail: "default argument" },
                                    default.1.clone(),
                                    "trait impls inherit default arguments from the trait declaration. Remove this default".to_string(),
                                ));
                            }
                        }
                    } else {
                        associated.extend(self.default_helpers(
                            method,
                            implementation.type_params.as_deref().unwrap_or_default(),
                            true,
                        ));
                    }
                }
                implementation.methods.splice(0..0, associated);
            }
            Item::Actor(actor) => free.extend(self.actor_default_helpers(actor)),
            Item::Supervisor(supervisor) => {
                free.extend(self.supervisor_default_helpers(supervisor));
            }
            Item::Trait(declaration) => {
                let mut enclosing = declaration.type_params.clone().unwrap_or_default();
                let type_args = enclosing
                    .iter()
                    .map(|parameter| self.default_type(parameter.name))
                    .collect();
                enclosing.insert(
                    0,
                    TypeParam {
                        name: Ident::new("Self"),
                        span: 0..0,
                        bounds: vec![hew_parser::ast::TraitBound {
                            path: Path::single(declaration.name, self.span()),
                            type_args: Some(type_args),
                            assoc_type_bindings: Vec::new(),
                        }],
                    },
                );
                for member in &mut declaration.items {
                    let TraitItem::Method(method) = member else {
                        continue;
                    };
                    let mut function = FnDecl {
                        origin: DeclarationOrigin::Authored,
                        attributes: Vec::new(),
                        is_generator: false,
                        visibility: Visibility::Private,
                        name: method.name,
                        type_params: method.type_params.clone(),
                        params: method.params.clone(),
                        return_type: method.return_type.clone(),
                        where_clause: method.where_clause.clone(),
                        body: Block {
                            stmts: Vec::new(),
                            trailing_expr: None,
                        },
                        doc_comment: None,
                        decl_span: method.span.clone(),
                        fn_span: method.span.clone(),
                        intrinsic: None,
                        consumes_self: false,
                    };
                    for helper in self.default_helpers(&mut function, &enclosing, false) {
                        let span = helper.fn_span.clone();
                        free.push((Item::Function(helper), span));
                    }
                    method.params = function.params;
                }
            }
            _ => {}
        }
        free
    }

    fn supervisor_default_helpers(
        &mut self,
        supervisor: &mut hew_parser::ast::SupervisorDecl,
    ) -> Vec<Spanned<Item>> {
        let mut free = Vec::new();
        let span = supervisor
            .params
            .first()
            .map_or(0..0, |param| param.name_span.clone());
        free.extend(self.constructor_default_helpers(
            supervisor.name,
            &mut supervisor.params,
            &supervisor.type_params,
            &span,
        ));
        for method in &mut supervisor.methods {
            for helper in self.default_helpers(method, &supervisor.type_params, false) {
                let span = helper.fn_span.clone();
                free.push((Item::Function(helper), span));
            }
        }
        free
    }

    fn actor_default_helpers(
        &mut self,
        actor: &mut hew_parser::ast::ActorDecl,
    ) -> Vec<Spanned<Item>> {
        let mut free = Vec::new();
        if let Some(init) = &mut actor.init {
            free.extend(self.constructor_default_helpers(
                actor.name,
                &mut init.params,
                &actor.type_params,
                &init.span,
            ));
        }
        for receive in &mut actor.receive_fns {
            let mut function = FnDecl {
                origin: DeclarationOrigin::Authored,
                attributes: Vec::new(),
                is_generator: false,
                visibility: Visibility::Private,
                name: receive.name,
                type_params: receive.type_params.clone(),
                params: receive.params.clone(),
                return_type: receive.return_type.clone(),
                where_clause: receive.where_clause.clone(),
                body: Block {
                    stmts: Vec::new(),
                    trailing_expr: None,
                },
                doc_comment: None,
                decl_span: receive.span.clone(),
                fn_span: receive.span.clone(),
                intrinsic: None,
                consumes_self: false,
            };
            for helper in self.default_helpers(&mut function, &actor.type_params, false) {
                let span = helper.fn_span.clone();
                free.push((Item::Function(helper), span));
            }
            receive.params = function.params;
        }
        for method in &mut actor.methods {
            for helper in self.default_helpers(method, &actor.type_params, false) {
                let span = helper.fn_span.clone();
                free.push((Item::Function(helper), span));
            }
        }
        free
    }

    fn constructor_default_helpers(
        &mut self,
        name: Ident,
        params: &mut Vec<Param>,
        type_params: &[TypeParam],
        span: &Span,
    ) -> Vec<Spanned<Item>> {
        let mut function = FnDecl {
            origin: DeclarationOrigin::Authored,
            attributes: Vec::new(),
            is_generator: false,
            visibility: Visibility::Private,
            name,
            type_params: None,
            params: std::mem::take(params),
            return_type: None,
            where_clause: None,
            body: Block {
                stmts: Vec::new(),
                trailing_expr: None,
            },
            doc_comment: None,
            decl_span: span.clone(),
            fn_span: span.clone(),
            intrinsic: None,
            consumes_self: false,
        };
        let helpers = self.default_helpers(&mut function, type_params, false);
        *params = function.params;
        helpers
            .into_iter()
            .map(|helper| {
                let span = helper.fn_span.clone();
                (Item::Function(helper), span)
            })
            .collect()
    }

    fn default_type(&mut self, name: Ident) -> Spanned<TypeExpr> {
        (
            TypeExpr::Named {
                path: Path::single(name, self.span()),
                type_args: None,
            },
            self.span(),
        )
    }

    fn default_helpers(
        &mut self,
        function: &mut FnDecl,
        enclosing: &[TypeParam],
        associated: bool,
    ) -> Vec<FnDecl> {
        if !function
            .params
            .iter()
            .any(|param| param.default.is_some() && param.default_provider.is_none())
        {
            return Vec::new();
        }
        let template = function.clone();
        let mut helpers = Vec::new();
        for param in &mut function.params {
            let Some(default) = &param.default else {
                continue;
            };
            if param.default_provider.is_some() {
                continue;
            }
            let mut helper = template.clone();
            helper.name = Ident::new(&format!("_$default_{}", self.next_span));
            helper.origin = DeclarationOrigin::DefaultArgument {
                body_start: default.1.start,
                body_end: default.1.end,
            };
            helper.params.clear();
            helper.attributes.clear();
            helper.visibility = Visibility::Private;
            helper.intrinsic = None;
            helper.is_generator = false;
            helper.consumes_self = false;
            helper.doc_comment = None;
            helper.return_type = Some(param.ty.clone());
            helper.body = Block {
                stmts: Vec::new(),
                trailing_expr: Some(Box::new(default.clone())),
            };
            // Free helpers explicitly bind the trait's receiver and parameters.
            // Associated helpers retain the impl scope through normal registration.
            if !associated {
                let mut parameters = enclosing.to_vec();
                parameters.extend(helper.type_params.take().unwrap_or_default());
                helper.type_params = (!parameters.is_empty()).then_some(parameters);
            }
            let parameters = enclosing
                .iter()
                .chain(template.type_params.iter().flatten());
            let type_args = parameters
                .map(|parameter| {
                    let span = param.ty.1.clone();
                    (
                        TypeExpr::Named {
                            path: Path::single(parameter.name, span.clone()),
                            type_args: None,
                        },
                        span,
                    )
                })
                .collect();
            param.default_provider = Some((helper.name, type_args, associated));
            let start = self.next_span;
            self.refresh_generics(helper.type_params.as_mut(), helper.where_clause.as_mut());
            self.refresh_signature(&mut helper);
            helper.fn_span = start..self.next_span;
            let source = default.1.clone();
            self.source_spans
                .insert(helper.fn_span.clone(), source.clone());
            self.source_spans.insert(helper.decl_span.clone(), source);
            helpers.push(helper);
        }
        helpers
    }
}
