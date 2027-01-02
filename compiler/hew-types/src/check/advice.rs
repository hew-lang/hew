//! Help for programs that name something Hew spells another way: the method
//! or function another language has, and how to print a value without `Display`.

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use hew_parser::ast::{CallArg, Expr, Ident, Literal, Span, Symbol, Visibility};

use super::scope::Binding;
use super::types::TraitRef;
use super::Checker;
use crate::error::{find_similar, TypeErrorKind};
use crate::ty::TypeVar;
use crate::Ty;

type Site = (Option<String>, Span);

/// Relationships that a line number or span overlap cannot establish.
#[derive(Clone, Debug, Default)]
pub(super) struct DiagnosticSites {
    pub(super) actor_handles: HashSet<crate::env::TypeBindingId>,
    pub(super) vector_reads: Vec<(super::SpanKey, Span, Option<String>, bool)>,
    pub(super) closed_bindings: HashMap<(crate::ty::EffectBody, Ident), Span>,
    pub(super) unknown_bounds: HashMap<crate::TypeParamId, Site>,
    pub(super) vec_elements: HashSet<TypeVar>,
    pub(super) binding_holes: HashMap<Site, HashSet<TypeVar>>,
    pub(super) interpolations: HashMap<Site, String>,
}

/// How Hew does what `method` does on a receiver of type `receiver`, where
/// that is more than another method name.
pub(super) fn foreign_method_advice(receiver: &Ty, method: &str) -> Option<&'static str> {
    if matches!(
        method,
        "to_string" | "toString" | "to_str" | "str" | "string"
    ) {
        return Some("put the value into text with `f\"{value}\"`");
    }
    if receiver.as_option().is_some() {
        return option_advice(method);
    }
    if receiver.as_result().is_some() {
        return result_advice(method);
    }
    match receiver {
        Ty::String => string_advice(method),
        Ty::Named {
            head: crate::TypeHead::Builtin(crate::BuiltinType::Vec),
            ..
        } => vec_advice(method),
        Ty::Named {
            head: crate::TypeHead::Builtin(crate::BuiltinType::HashMap),
            ..
        } => map_advice(method),
        _ => None,
    }
}

fn option_advice(method: &str) -> Option<&'static str> {
    Some(match method {
        "unwrap_or" | "getOrElse" | "or_default" | "unwrap_or_default" => {
            "`??` supplies a default, as in `value ?? 0`"
        }
        "unwrap_or_else" => "`??` supplies a default and runs its right side only when needed",
        _ => return None,
    })
}

/// How to replace a failed `Result` with a value; `??` takes only an `Option`.
pub(super) const RESULT_DEFAULT: &str =
    "`handle` supplies a default for a failed `Result`, as in `value handle _ { fallback }`";

pub(super) const RESULT_RECOVERY: &str =
    "use `handle` to recover, with the error in hand, as in `value handle error { fallback }`";

fn result_advice(method: &str) -> Option<&'static str> {
    Some(match method {
        "unwrap_or" | "getOrElse" | "or_default" | "unwrap_or_default" => RESULT_DEFAULT,
        "unwrap_or_else" => {
            "`handle` runs its block only on failure, as in `value handle error { fallback }`"
        }
        _ => return None,
    })
}

fn string_advice(method: &str) -> Option<&'static str> {
    Some(match method {
        "substring" | "substr" | "slice" | "mid" => "take part of a string with `text[0..3]`",
        "charAt" | "char_at" | "at" => "read one character with `text[0]`",
        "chars" | "characters" => "loop over the characters with `for c in text { ... }`",
        "parse" | "parseInt" | "to_i64" | "toInt" | "atoi" => {
            "read a number with `text.to_int()` or `text.to_float()`"
        }
        "format" => "put values into text with `f\"total: {value}\"`",
        "concat" => "join strings with `+` or `f\"{first}{second}\"`",
        _ => return None,
    })
}

fn vec_advice(method: &str) -> Option<&'static str> {
    Some(match method {
        "sort" | "sorted" => "`import std.sort;` and call `sort.sort(values)`, which returns a sorted copy",
        "sort_by" | "sort_by_key" | "sortBy" => {
            "`import std.sort;` and call `sort.sort_by(values, |a, b| a < b)`, which returns a sorted copy"
        }
        "first" | "last" | "min" | "max" | "index_of" | "indexOf" => {
            "`import std.vec;` has `first`, `last`, `min`, `max` and `index_of`, as in `vec.first(values)`"
        }
        "extend" | "concat" | "addAll" | "push_all" => {
            "`append` adds every element of another `Vec`, as in `values.append([4, 5])`"
        }
        "slice" | "sub" | "take_while" => "take part of a `Vec` with `values[0..2]`",
        "forEach" | "for_each" | "each" => "loop over the elements with `for value in values { ... }`",
        _ => return None,
    })
}

fn map_advice(method: &str) -> Option<&'static str> {
    Some(match method {
        "items" | "entries" | "iter" | "iteritems" => {
            "loop over the pairs with `for (key, value) in map { ... }`"
        }
        _ => return None,
    })
}

/// How Hew spells a function or value another language has in scope.
pub(super) fn foreign_function_advice(name: &str) -> Option<&'static str> {
    Some(match name {
        "str" | "String" | "to_string" | "format" | "sprintf" => {
            "put values into text with `f\"total: {value}\"`"
        }
        "int" | "Integer" | "parseInt" | "parse_int" | "atoi" => {
            "read a number from text with `text.to_int()`, or convert one with `value as i64`"
        }
        "float" | "parseFloat" | "atof" => {
            "read a number from text with `text.to_float()`, or convert one with `value as f64`"
        }
        "len" | "length" => "`len` is a method, as in `values.len()`",
        "range" => "a range is written `0..n`",
        "print_line" | "printf" | "puts" | "echo" | "writeln" | "console" => {
            "print a line with `println(value)`, and text with values in it with `println(f\"total: {value}\")`"
        }
        "eprintln" | "eprint" => {
            "write to standard error with `io.write_err(text)` from `std.io`"
        }
        "this" => "a method or handler reaches its own value through `self`",
        _ => return None,
    })
}

impl Checker {
    /// Read the same resolved receiver as lowering, after inference and
    /// before machine spans are mapped back to their source.
    pub(super) fn check_vector_reads(
        &mut self,
        types: &crate::LayeredMap<super::SpanKey, crate::ResolvedTy>,
    ) {
        use crate::ResolvedTy as R;
        for (key, span, module, slice) in self.diagnostic_sites.vector_reads.drain(..) {
            let Some(R::Named {
                head: crate::TypeHead::Builtin(crate::BuiltinType::Vec),
                args,
                ..
            }) = types.get(&key)
            else {
                continue;
            };
            let Some(element) = args.first() else {
                continue;
            };
            match element {
                R::Never
                | R::CancellationToken
                | R::Slice(_)
                | R::Generator { .. }
                | R::GenericCallable { .. }
                | R::Pointer { .. }
                | R::Borrow { .. }
                | R::Task(_) => {}
                R::Function { .. } | R::Closure { .. } if slice => {}
                _ => continue,
            }
            if self
                .errors
                .iter()
                .any(|e| e.span == span && e.source_module == module)
            {
                continue;
            }
            let operation = if slice { "slice" } else { "index" };
            let mut error = crate::error::TypeError::new(TypeErrorKind::VecElementLimit, span,
                format!("cannot {operation} a `Vec<{}>` because the compiler cannot store this element for that operation", element.to_ty().user_facing()));
            error.source_module = module;
            self.errors.push(error);
        }
    }

    /// Drop reports that only repeat or follow from another one, so each
    /// mistake is reported once.
    pub(super) fn settle_errors(&mut self) {
        let mut seen = HashSet::default();
        self.errors.retain(|error| {
            seen.insert((
                error.source_module.clone(),
                error.span.start,
                error.span.end,
                error.message.clone(),
                // Two generators passed to one call differ only here.
                error.notes.clone(),
            ))
        });
        let sites = &self.diagnostic_sites;
        // A binding may have other holes. The element diagnostic covers
        // the binding only when it accounts for every unresolved variable.
        let covered = |error: &crate::error::TypeError| {
            sites
                .binding_holes
                .get(&(error.source_module.clone(), error.span.clone()))
                .is_some_and(|holes| holes.is_subset(&sites.vec_elements))
        };
        self.errors
            .retain(|error| error.kind != TypeErrorKind::InferenceFailed || !covered(error));
        self.warnings
            .retain(|warning| warning.kind != TypeErrorKind::UnusedVariable || !covered(warning));
        // A refused machine leaves the program's machines without states or
        // events to name.
        let undeclared = &self.undeclared_machine_names;
        self.errors.retain(|error| {
            error.kind != TypeErrorKind::ContextVariantNoType
                || !error
                    .message
                    .split('`')
                    .skip(1)
                    .step_by(2)
                    .any(|name| undeclared.contains(name.rsplit('.').next().unwrap_or(name)))
        });
        // A name its import does not have is one mistake, not one per use.
        let refused = &self.refused_import_names;
        self.errors.retain(|error| {
            let undefined = match error.kind {
                TypeErrorKind::UndefinedFunction => &["undefined function"][..],
                TypeErrorKind::UndefinedVariable => &["undefined variable"],
                TypeErrorKind::UndefinedType => &["unknown type", "undefined type"],
                _ => return true,
            };
            !refused.iter().any(|(module, name)| {
                *module == error.source_module
                    && (undefined
                        .iter()
                        .any(|undefined| error.message == format!("{undefined} `{name}`"))
                        || error
                            .message
                            .starts_with(&format!("type `{name}` is not in scope")))
            })
        });
        // Only the same expression can repeat the primary error. A second
        // close also reads a moved value. A misplaced yield used as a value
        // also supplies unit where another type was expected.
        let sites_of = |kind| -> HashSet<_> {
            self.errors
                .iter()
                .filter(|error| error.kind == kind)
                .map(|error| (error.source_module.clone(), error.span.clone()))
                .collect()
        };
        let closed_twice = sites_of(TypeErrorKind::UseAfterConsume);
        let invalid_yields = sites_of(TypeErrorKind::YieldOutsideGenerator);
        self.errors.retain(|error| {
            let primary = match &error.kind {
                TypeErrorKind::UseAfterMove => &closed_twice,
                TypeErrorKind::Mismatch { actual, .. } if actual == "()" => &invalid_yields,
                _ => return true,
            };
            !primary.contains(&(error.source_module.clone(), error.span.clone()))
        });
        // Code that failed to check may hold the assignment `var` is for.
        self.warnings.retain(|warning| {
            warning.kind != TypeErrorKind::UnusedMut
                || !self
                    .errors
                    .iter()
                    .any(|error| error.source_module == warning.source_module)
        });
    }

    /// Give up on the parts of `ty` that the refused annotation of its binding
    /// was there to say, so they are not reported as unknown too.
    pub(super) fn settle_unknown_parts(&mut self, ty: &Ty) {
        let mut unknown = HashSet::default();
        super::collect_unresolved_inference_vars(&self.subst.resolve(ty), &mut unknown);
        for var in unknown {
            // An unbound variable accepts any type.
            let _ = crate::unify::bind(&mut self.subst, var, &Ty::Error);
        }
    }

    fn written(&self, span: &Span) -> Option<&str> {
        self.lint_sources
            .source_for(self.current_diagnostic_source_module().as_deref())?
            .get(span.clone())
    }

    /// A plain string is legal, even with braces. Only offer interpolation
    /// if the exact binding visible here later earns an unused warning.
    pub(super) fn advise_print(
        &mut self,
        name: &str,
        args: &[CallArg],
        span: &Span,
        errors_before: usize,
    ) {
        let Some((text, bindings)) = self.print_interpolation(args) else {
            return;
        };
        let help = format!("Hew interpolates values in f-strings, as in `{name}(f\"{text}\")`");
        if args.len() == 1 {
            for definition in bindings {
                self.diagnostic_sites
                    .interpolations
                    .insert((self.current_module.clone(), definition), help.clone());
            }
        } else if let Some([error]) = self.errors.get_mut(errors_before..) {
            // A refused argument can still have a printable result type.
            if error.kind == TypeErrorKind::ArityMismatch && error.span == *span {
                error.suggestions.push(help);
            }
        }
    }

    /// Validate the entire string before offering help for any one binding.
    /// A call with extra arguments must have one empty slot per argument.
    /// Otherwise every slot must name a readable binding in this scope.
    fn print_interpolation(&mut self, args: &[CallArg]) -> Option<(String, HashSet<Span>)> {
        let (CallArg::Positional((Expr::Literal(Literal::String(_)), literal)), extra) =
            args.split_first()?
        else {
            return None;
        };
        let mut rest = self
            .written(literal)?
            .strip_prefix('"')?
            .strip_suffix('"')?;
        if !rest.contains('{') || rest.contains(['\n', '\r']) {
            return None;
        }
        let mut text = String::with_capacity(rest.len());
        let mut bindings = HashSet::default();
        let mut types = Vec::new();
        let mut values = extra.iter();
        while let Some((before, tail)) = rest.split_once('{') {
            if before.contains('}') || before.ends_with('\\') || before.ends_with("\\u") {
                return None;
            }
            let (slot, after) = tail.split_once('}')?;
            let value = if extra.is_empty() && simple_name(slot) {
                let binding = self.env.lookup_ref(Ident::new(slot))?;
                if binding.is_moved
                    || !binding.moved_places.is_empty()
                    || binding.init_state != crate::env::InitState::Assigned
                {
                    return None;
                }
                bindings.extend(binding.def_span.clone());
                types.push(binding.ty.clone());
                slot
            } else if slot.is_empty() {
                let CallArg::Positional(arg) = values.next()? else {
                    return None;
                };
                let value = self.written(&arg.1)?;
                if value.contains(['{', '}', '\n', '\r', '\\', '"', ':']) || value.contains("//") {
                    return None;
                }
                types.push(self.callee_value_type(arg)?);
                value
            } else {
                return None;
            };
            text.push_str(before);
            text.push('{');
            text.push_str(value);
            text.push('}');
            rest = after;
        }
        if rest.contains('}') || values.next().is_some() {
            return None;
        }
        text.push_str(rest);
        for ty in types {
            self.display_impl_type(&ty)?;
        }
        Some((text, bindings))
    }

    /// A bound can concern a part of the argument, such as the element
    /// of a vector. Only a callable argument can be called at this site.
    pub(super) fn report_uncalled_display_argument(&mut self, span: &Span, ty: &Ty) -> bool {
        ty.callable_signature().is_some()
            && self
                .expr_types
                .get(&super::SpanKey::in_module(span, self.current_module_idx))
                .is_some_and(|arg| self.subst.resolve(arg).callable_signature().is_some())
            && self.report_uncalled_function(TypeErrorKind::BoundsNotSatisfied, span, ty, None)
    }

    /// A function is a value in its own right. Only propose a call when
    /// the result fits the destination and the call needs no arguments.
    pub(super) fn report_uncalled_function(
        &mut self,
        kind: TypeErrorKind,
        span: &Span,
        actual: &Ty,
        expected: Option<&Ty>,
    ) -> bool {
        let Some((_, params, result)) = actual.callable_signature() else {
            return false;
        };
        let result = self.subst.resolve(result).materialize_literal_defaults();
        let fits = if let Some(expected) = expected {
            if expected.callable_signature().is_some()
                || result != expected.materialize_literal_defaults()
            {
                return false;
            }
            true
        } else {
            self.display_impl_type(&result).is_some()
        };
        let name = self.written(span).filter(|s| s.split('.').all(simple_name));
        let subject = name.map_or_else(|| "this value".to_string(), |s| format!("`{s}`"));
        let help = if !fits {
            "call the function to get its result, then convert the result to text".to_string()
        } else if !params.is_empty() {
            format!(
                "call it with {} to get its result",
                crate::error::count_of(params.len(), "argument")
            )
        } else if let Some(name) = name.filter(|_| !matches!(actual, Ty::GenericCallable { .. })) {
            format!("call it with `{name}()` to get its result")
        } else {
            "call the function to get its result".to_string()
        };
        self.report_error_with_suggestions(
            kind,
            span,
            format!(
                "{subject} is a function that returns `{}`",
                result.user_facing()
            ),
            vec![help],
        );
        true
    }

    /// How to print a value of `ty`, which has no `Display`.
    pub(super) fn printing_advice(&mut self, ty: &Ty) -> String {
        // An impl that covers the type can lack it only for a part.
        let part = self
            .lang_trait(crate::LangItem::Display)
            .and_then(|display| self.unmet_impl_condition(ty, &TraitRef::bare(display)))
            .map_or_else(|| ty.clone(), |(part, _)| part);
        // A parameter of the surrounding generic code takes a bound instead.
        if part != *ty && Self::is_abstract_leaf(&part) {
            return Self::add_bound_advice(&part, "Display");
        }
        let shown = part.user_facing().to_string();
        if matches!(ty, Ty::Task(_)) {
            return "wait for the task's result with `await`, and print that".to_string();
        }
        if !self.renders_structurally(ty) {
            return if can_implement_for(ty) {
                display_impl_advice(&shown)
            } else {
                "print a value that it holds or yields instead".to_string()
            };
        }
        let debug = "print its contents with `{value:?}`, as in `println(f\"{value:?}\")`";
        if can_implement_for(ty) {
            format!("{debug}, or {}", display_impl_advice(&shown))
        } else {
            debug.to_string()
        }
    }

    /// How to reach `name`, which nothing in scope binds, when a module this
    /// file imports whole declares it where this file may use it, or could if
    /// it were `pub`.
    pub(super) fn unqualified_name_advice(&self, name: &str) -> Vec<String> {
        let Some(file) = self.current_declaration_module() else {
            return Vec::new();
        };
        let item = Ident::new(name);
        self.scopes
            .modules_declaring(file, Symbol::intern(name))
            .into_iter()
            .filter_map(|module| {
                let binding = self.scopes.item(self.scopes.namespace_of(module), item)?;
                let (Binding::Fn(id) | Binding::Const(id) | Binding::Trait(id)) = binding else {
                    return None;
                };
                let path = self.defs.module_path(module).to_string();
                let leaf = path.rsplit('.').next().unwrap_or(&path);
                let own = self.defs.same_package(file, module);
                match self.defs.visibility(id) {
                    Visibility::Pub => Some(format!("`{path}` exports it: write `{leaf}.{name}`")),
                    Visibility::Package if own => {
                        Some(format!("`{path}` declares it: write `{leaf}.{name}`"))
                    }
                    Visibility::Private if own => Some(format!(
                        "`{path}` keeps it private: mark it `pub`, then write `{leaf}.{name}`"
                    )),
                    _ => None,
                }
            })
            .collect()
    }

    /// Exported functions and values of the module bound to `module` whose
    /// names are close to `name`.
    pub(super) fn similar_module_members(&self, module: &str, name: &str) -> Vec<String> {
        let head = self
            .scope_site()
            .and_then(|site| self.scopes.value_head(&self.env, site, Ident::new(module)));
        let id = match head {
            Some(super::scope::Resolution::Module(id)) => Some(id),
            _ => self
                .defs
                .module_for_path(&self.canonical_module_import_owner(Ident::new(module))),
        };
        let Some(id) = id else {
            return Vec::new();
        };
        let items = self.scopes.items(self.scopes.namespace_of(id));
        find_similar(
            name,
            items
                .iter()
                .filter(|(_, binding)| self.is_exported(*binding))
                .map(|(item, _)| item.as_str()),
        )
    }

    fn is_exported(&self, binding: Binding) -> bool {
        match binding {
            Binding::Fn(id) | Binding::Const(id) | Binding::Trait(id) => {
                self.defs.visibility(id) == hew_parser::ast::Visibility::Pub
            }
            _ => false,
        }
    }

    pub(super) fn report_not_iterable(
        &mut self,
        iterable: &hew_parser::ast::Spanned<hew_parser::ast::Expr>,
    ) {
        let key = super::types::SpanKey::in_module(&iterable.1, self.current_module_idx);
        let ty = self
            .expr_types
            .get(&key)
            .map_or(Ty::Error, |ty| self.subst.resolve(ty));
        if ty == Ty::Error {
            self.report_error(
                TypeErrorKind::NotIterable,
                &iterable.1,
                "a `for` loop cannot go over this value".to_string(),
            );
            return;
        }
        let help = if ty.is_integer() {
            Some("count with a range, as in `for i in 0..n`".to_string())
        } else if matches!(
            &ty,
            Ty::Named {
                head: crate::TypeHead::Builtin(
                    crate::BuiltinType::Vec
                        | crate::BuiltinType::HashMap
                        | crate::BuiltinType::HashSet
                ),
                ..
            }
        ) {
            Some("the loop copies each element, so its type has to implement `Clone`".to_string())
        } else {
            None
        };
        self.report_error_with_suggestions(
            TypeErrorKind::NotIterable,
            &iterable.1,
            format!(
                "a `for` loop cannot go over a value of type `{}`",
                ty.user_facing()
            ),
            help.into_iter().collect(),
        );
    }

    /// Types this file can write whose names are close to `name`, which may be
    /// qualified by a module it imports.
    pub(super) fn similar_types(&self, name: &str) -> Vec<String> {
        if let Some((module, leaf)) = name.rsplit_once('.') {
            let head = self
                .scope_site()
                .and_then(|site| self.scopes.value_head(&self.env, site, Ident::new(module)));
            let Some(super::scope::Resolution::Module(id)) = head else {
                return Vec::new();
            };
            let items = self.scopes.items(self.scopes.namespace_of(id));
            let types = items.iter().filter(|(_, binding)| match binding {
                Binding::Type(id) | Binding::Actor(id) => {
                    self.defs.visibility(id.declaration()) == hew_parser::ast::Visibility::Pub
                }
                _ => false,
            });
            return find_similar(leaf, types.map(|(item, _)| item.as_str()))
                .into_iter()
                .map(|leaf| format!("{module}.{leaf}"))
                .collect();
        }
        self.similar_scope_names(name, |binding| {
            matches!(
                binding,
                Binding::Type(_) | Binding::Actor(_) | Binding::Builtin(_)
            )
        })
    }

    /// Traits this file can write whose names are close to `name`.
    pub(super) fn similar_traits(&self, name: &str) -> Vec<String> {
        self.similar_scope_names(name, |binding| {
            matches!(binding, Binding::Trait(_) | Binding::Predicate(_))
        })
    }

    fn similar_scope_names(&self, name: &str, wanted: fn(&Binding) -> bool) -> Vec<String> {
        let Some(file) = self.current_declaration_module() else {
            return Vec::new();
        };
        let mut visible = self.scopes.visible_names(file, wanted);
        if wanted(&Binding::Builtin(crate::BuiltinType::I64)) {
            visible.extend(
                crate::builtin_type::builtin_types()
                    .iter()
                    .filter(|info| info.kind.is_primitive())
                    .map(|info| hew_parser::ast::Symbol::intern(info.canonical_name)),
            );
        }
        find_similar(name, visible.iter().map(|name| name.as_str()))
    }

    /// Report a field `receiver` does not have, offering the method of that
    /// name when there is one (`text.length` for `text.len()`).
    pub(super) fn report_missing_field(
        &mut self,
        receiver: &Ty,
        field: &str,
        span: &Span,
        field_span: Option<&Span>,
    ) {
        let method = std::iter::once(field)
            .chain(
                super::methods::named_method_resolution::foreign_method_aliases(field)
                    .iter()
                    .copied(),
            )
            .find(|name| self.has_method(receiver, name))
            .map(|name| format!("{name}()"));
        self.report_error_with_suggestions_at(
            TypeErrorKind::UndefinedField,
            span,
            field_span,
            format!("no field `{field}` on type `{}`", receiver.user_facing()),
            method.into_iter().collect(),
        );
    }

    fn has_method(&mut self, receiver: &Ty, name: &str) -> bool {
        // The collections answer `len` and its companions without a row in
        // the method table.
        let builtin = match receiver {
            Ty::String | Ty::Bytes => matches!(name, "len" | "is_empty"),
            Ty::Named {
                head: crate::TypeHead::Builtin(kind),
                ..
            } => {
                matches!(
                    kind,
                    crate::BuiltinType::Vec
                        | crate::BuiltinType::HashMap
                        | crate::BuiltinType::HashSet
                ) && matches!(name, "len" | "is_empty")
            }
            _ => false,
        };
        builtin
            || !matches!(
                self.select_method(receiver, name),
                super::dispatch_table::MethodSelection::Missing
                    | super::dispatch_table::MethodSelection::Hidden(_)
            )
    }

    /// The variants to offer for `name`, which `ty` does not have: the close
    /// spellings, or every variant of a small enum.
    pub(super) fn variant_advice(&self, ty: &Ty, name: &str) -> Vec<String> {
        let ty = self.subst.resolve(ty);
        let Some(mut variants) = self.enum_variant_payloads(&ty).map(|variants| {
            variants
                .into_iter()
                .map(|(name, _)| name)
                .collect::<Vec<_>>()
        }) else {
            return Vec::new();
        };
        let leaf = |variant: &String| variant.rsplit('.').next().unwrap_or_default().to_string();
        variants = variants.iter().map(leaf).collect();
        let similar = find_similar(name, variants.iter().map(String::as_str));
        if !similar.is_empty() {
            return similar.iter().map(|name| format!(".{name}")).collect();
        }
        if variants.is_empty() || variants.len() > 8 {
            return Vec::new();
        }
        // The table of variants is unordered; list them as declared.
        if let Some(owner) = ty.head().and_then(|head| head.declaration(&self.defs)) {
            let owner = owner.declaration();
            variants.sort_by_cached_key(|name| {
                let member = self
                    .defs
                    .member(owner, hew_parser::ast::Symbol::intern(name))
                    .and_then(|variant| self.defs.site(variant));
                (
                    member.map(crate::def_table::DeclarationOccurrence::ordinal),
                    name.clone(),
                )
            });
        }
        let listed: Vec<String> = variants.iter().map(|name| format!("`.{name}`")).collect();
        vec![format!("`{}` has {}", ty.user_facing(), listed.join(", "))]
    }
}

fn simple_name(name: &str) -> bool {
    name.starts_with(|c: char| c == '_' || c.is_alphabetic())
        && name.chars().all(|c| c == '_' || c.is_alphanumeric())
}

/// The type, state and event names of every machine in `program`.
pub(super) fn machine_names(program: &hew_parser::ast::Program) -> HashSet<String> {
    let imported = program
        .module_graph
        .iter()
        .flat_map(|graph| graph.modules.values())
        .flat_map(|module| module.items.iter());
    let mut names = HashSet::default();
    for (item, _) in program.items.iter().chain(imported) {
        let hew_parser::ast::Item::Machine(machine) = item else {
            continue;
        };
        names.insert(machine.name.to_string());
        names.extend(machine.states.iter().map(|state| state.name.to_string()));
        names.extend(
            machine
                .events
                .iter()
                .chain(&machine.emits)
                .map(|event| event.name.to_string()),
        );
        names.extend(
            machine
                .composite_groups
                .iter()
                .map(|group| group.name.to_string()),
        );
    }
    names
}

/// Whether the program can write its own `impl` for `ty`: a type declared
/// outside the standard library.
fn can_implement_for(ty: &Ty) -> bool {
    matches!(
        ty,
        Ty::Named {
            head: crate::TypeHead::Nominal(_),
            ..
        }
    ) && !ty.user_facing().to_string().starts_with("std.")
}

/// How to get at the value an operand still wraps.
pub(super) fn wrapped_operand_advice(left: &Ty, right: &Ty) -> Option<&'static str> {
    if left.as_result().is_some() || right.as_result().is_some() {
        Some("one side is a `Result`; get its value with `?`, `match`, or `.expect(\"reason\")`")
    } else if left.as_option().is_some() || right.as_option().is_some() {
        Some("one side is an `Option`; get its value with `??` and a default, or with `match`")
    } else {
        None
    }
}

/// Fields close to `name` that the initializer leaves out: a field it already
/// sets is not what the extra one was meant to be.
pub(super) fn similar_unfilled<'a, T>(
    name: &str,
    declared: impl Iterator<Item = &'a str>,
    written: &[(Ident, T)],
) -> Vec<String> {
    let available: Vec<_> = declared
        .filter(|field| written.iter().all(|(set, _)| set.name.as_str() != *field))
        .collect();
    if let [only] = available.as_slice() {
        return vec![(*only).to_owned()];
    }
    find_similar(name, available)
}

fn display_impl_advice(shown: &str) -> String {
    format!("write `impl Display for {shown} {{ fn fmt(self) -> string {{ ... }} }}`")
}

/// How to turn a value of type `actual` into the `expected` one, where Hew
/// asks for the step that some other languages take on their own.
pub(super) fn conversion_help(expected: &Ty, actual: &Ty) -> Option<&'static str> {
    Some(match (expected, actual) {
        (Ty::Bool, Ty::String) => {
            "a condition is a `bool`; test the text, as in `!text.is_empty()`"
        }
        (Ty::Bool, actual) if actual.is_integer() => {
            "a condition is a `bool`; compare the number, as in `count != 0`"
        }
        (Ty::Duration, actual) if actual.is_integer() => {
            "write the unit, as in `100ms`, `5s` or `2m`"
        }
        (Ty::Char, Ty::String) => "a character is written in single quotes, as in `'a'`",
        (Ty::String, Ty::Char | Ty::Bool) => "put the value into text with `f\"{value}\"`",
        (Ty::String, actual) if actual.is_numeric() => {
            "put the number into text with `f\"{value}\"`"
        }
        (expected, Ty::String) if expected.is_integer() => {
            "read a number from text with `text.to_int()`"
        }
        (expected, Ty::String) if expected.is_float() => {
            "read a number from text with `text.to_float()`"
        }
        _ => return None,
    })
}
