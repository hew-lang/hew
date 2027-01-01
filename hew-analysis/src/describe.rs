//! Hover text for what a name denotes, written the way the source declares it.

use std::fmt::Write;
use std::path::Path;

use hew_lexer::Token;
use hew_parser::ast::Item;
use hew_parser::ParseResult;
use hew_types::check::scope::Resolution;
use hew_types::check::{FnSig, ParamBounds, SpanKey, TypeDef, TypeDefKind};
use hew_types::{
    BuiltinType, DeclarationKind, DefId, DefTable, NominalId, ParamHead, ResolvedTy, Ty,
    TypeCheckOutput, TypeHead, VariantDef,
};

use crate::hover::{format_fn_hover_params, format_fn_sig_line};
use crate::OffsetSpan;

/// Gives the text of another file of the project.
pub type ReadFile<'a> = &'a dyn Fn(&Path) -> Option<String>;

/// The open file and the checker's facts about it.
#[derive(Clone, Copy)]
pub(crate) struct Viewed<'a> {
    pub source: &'a str,
    pub parsed: &'a ParseResult,
    pub output: &'a TypeCheckOutput,
    pub read: Option<ReadFile<'a>>,
}

impl Viewed<'_> {
    /// What the identifier at `span` denotes: a use the checker resolved, a
    /// declaration's own name, or a name an import brings in.
    pub(crate) fn denoted(self, word: &str, span: OffsetSpan) -> Option<Resolution> {
        let used = crate::identity::resolution_at(self.output, 0, span.start)
            .into_iter()
            .chain(crate::identity::resolution_at(self.output, 0, span.end))
            .find(|(found, _)| {
                found.start == span.start
                    && self
                        .source
                        .get(found.start..found.end)
                        .is_some_and(|text| text.trim_end() == word)
            })
            .map(|(_, resolution)| resolution);
        used.or_else(|| self.named(word, span))
    }

    /// What an identifier that is no use denotes: a declaration's own name, or
    /// a name an import brings in.
    pub(crate) fn named(self, word: &str, span: OffsetSpan) -> Option<Resolution> {
        self.imported(word, span).or_else(|| {
            crate::identity::declaration_at(self.output, self.source, self.parsed, span.start)
                .filter(|(found, _)| *found == span)
                .map(|(_, resolution)| resolution)
        })
    }

    /// The field or parameter that the label at `span` gives a value to, as in
    /// `Pair { left: 1 }` and `resize(width: 3)`, or that it declares in a
    /// variant. The checker resolves what stands before the opening bracket.
    pub(crate) fn label(self, word: &str, span: OffsetSpan) -> Option<String> {
        let tokens = hew_lexer::lex_with_interpolations(self.source);
        let at = tokens
            .iter()
            .position(|(_, token)| token.start == span.start && token.end == span.end)?;
        if !matches!(tokens.get(at + 1)?.0, Token::Colon) {
            return None;
        }
        let mut depth = 0_usize;
        let open = tokens[..at].iter().rposition(|(token, _)| match token {
            Token::RightParen | Token::RightBrace | Token::RightBracket => {
                depth += 1;
                false
            }
            Token::LeftParen | Token::LeftBrace | Token::LeftBracket if depth > 0 => {
                depth -= 1;
                false
            }
            Token::LeftParen | Token::LeftBrace | Token::LeftBracket => true,
            _ => false,
        })?;
        let (Token::Identifier(owner), owner_span) = &tokens[open.checked_sub(1)?] else {
            return None;
        };
        let owner_span = OffsetSpan {
            start: owner_span.start,
            end: owner_span.end,
        };
        let output = self.output;
        let (role, ty) = match self.denoted(owner, owner_span)? {
            Resolution::Variant(head, index) => {
                let definition = output.type_defs.get(&head.declaration(&output.defs)?)?;
                let target =
                    crate::identity::declaration_target(output, Resolution::Variant(head, index))?;
                let VariantDef::Struct(fields) = definition.variants.get(&target.name)? else {
                    return None;
                };
                let (_, ty) = fields.iter().find(|(name, _)| name == word)?;
                ("field", ty)
            }
            Resolution::Def(id) | Resolution::Member(id) => {
                let sig = output.sigs().of(output.defs.callable(id))?;
                let index = sig.param_names.iter().position(|name| name == word)?;
                ("parameter", &sig.params.get(index)?.ty)
            }
            _ => return None,
        };
        Some(code(&format!("({role}) {word}: {}", ty.user_facing())))
    }

    /// What a name written in an import denotes: `fs` in `import std.fs`,
    /// `Order` in `import orders.{Order}`.
    fn imported(self, word: &str, span: OffsetSpan) -> Option<Resolution> {
        let import = self
            .parsed
            .program
            .items
            .iter()
            .find_map(|(item, item_span)| match item {
                Item::Import(import)
                    if item_span.start <= span.start && span.end <= item_span.end =>
                {
                    Some(import)
                }
                _ => None,
            })?;
        let selected = import.spec.as_ref().and_then(|spec| {
            spec.items()
                .find(|name| name.name.name.as_str() == word)
                .map(|name| name.alias.unwrap_or(name.name))
        });
        let bound = selected.or_else(|| {
            import
                .module_binding()
                .filter(|name| name.name.as_str() == word)
        })?;
        self.output.visible_name(bound.name.as_str())
    }

    /// The hover text for the identifier at `span`, which denotes `resolution`.
    pub(crate) fn describe(
        self,
        word: &str,
        span: OffsetSpan,
        resolution: Resolution,
    ) -> Option<String> {
        let output = self.output;
        let defs = &output.defs;
        match resolution {
            Resolution::Local(_) => self.binding(word, span, resolution),
            Resolution::Field(owner, index) => {
                let definition = output.type_defs.get(&owner)?;
                let name = definition.field_order.get(index as usize)?;
                let ty = definition.fields.get(name)?;
                let text = format!("(field) {name}: {};", ty.user_facing());
                Some(documented(&text, self.written(resolution).doc.as_deref()))
            }
            Resolution::Module(module) => {
                Some(code(&format!("module {}", defs.module_path(module))))
            }
            Resolution::Param(parameter) if parameter.is_receiver() => {
                (word == "self").then(|| code("self: Self"))
            }
            Resolution::Param(parameter) => {
                let bounds = parameter.declaration_owner().and_then(|owner| {
                    output
                        .sigs()
                        .of(defs.callable(owner))
                        .map(|sig| &sig.bounds)
                        .or_else(|| {
                            output
                                .type_defs
                                .get(&NominalId::of_declaration(owner))
                                .map(|definition| &definition.bounds)
                        })
                });
                let bounds =
                    bounds.map_or_else(String::new, |bounds| bounds_text(defs, bounds, parameter));
                Some(code(&format!("(type parameter) {word}{bounds}")))
            }
            Resolution::Nominal(id) => {
                let text = type_text(output, TypeHead::of_declaration(defs, id))?;
                // The checker keeps no documentation for a machine.
                let machine = is_machine(defs, id.declaration());
                Some(match self.written(resolution).doc.filter(|_| machine) {
                    Some(doc) => with_doc(text, &doc),
                    None => text,
                })
            }
            Resolution::Builtin(builtin) => type_text(output, TypeHead::Builtin(builtin))
                .or_else(|| builtin_enum_text(builtin))
                .or_else(|| Some(code(&format!("type {word}")))),
            Resolution::Variant(head, index) => {
                let text = variant_text(output, head, index)?;
                Some(match self.written(resolution).doc {
                    Some(doc) => with_doc(text, &doc),
                    None => text,
                })
            }
            Resolution::Def(id) | Resolution::Member(id) => match defs.kind(id) {
                DeclarationKind::Trait => Some(self.trait_text(id)),
                DeclarationKind::Const => Some(self.constant(word, span, id)),
                _ => {
                    let sig = output.sigs().of(defs.callable(id))?;
                    Some(signature_text(output, Some(id), word, sig, false))
                }
            },
        }
    }

    /// A local or parameter with the type the checker settled on.
    fn binding(self, word: &str, span: OffsetSpan, resolution: Resolution) -> Option<String> {
        let output = self.output;
        let Resolution::Local(id) = resolution else {
            return None;
        };
        let key = SpanKey::in_module(&(span.start..span.end), 0);
        let ty = output
            .resolved_binding_types
            .get(&id)
            .cloned()
            .or_else(|| {
                let used = output.expr_types.get(&key)?;
                ResolvedTy::from_ty(used).ok()
            })?;
        let consumes = crate::identity::parameters(self.parsed)
            .iter()
            .any(|parameter| {
                parameter.is_consume
                    && parameter.name_span.start == span.start
                    && parameter.name_span.end == span.end
            });
        let consume = if consumes { "consume " } else { "" };
        let mut text = code(&format!("{consume}{word}: {}", ty.user_facing()));
        if let Some(target) = output.numeric_operand_coercions.get(&key) {
            let _ = write!(text, "\n\nWidened to `{}` here.", target.user_facing());
        }
        Some(text)
    }

    fn constant(self, word: &str, span: OffsetSpan, id: DefId) -> String {
        let written = self.written(Resolution::Def(id));
        let declared = written.rest.clone().or_else(|| {
            let ty = self
                .output
                .expr_types
                .get(&SpanKey::in_module(&(span.start..span.end), 0))?;
            Some(format!(": {}", ty.user_facing()))
        });
        let text = format!("const {word}{}", declared.unwrap_or_default());
        documented(&text, written.doc.as_deref())
    }

    /// What the source says at the declaration that `resolution` names, in this
    /// file or in the one that declares it.
    fn written(self, resolution: Resolution) -> Written {
        self.find_written(resolution).unwrap_or_default()
    }

    fn find_written(self, resolution: Resolution) -> Option<Written> {
        let target = crate::identity::declaration_target(self.output, resolution)?;
        if target.occurrence.module() == self.output.viewed_source() {
            let name = crate::identity::declaration_name_span(self.source, self.parsed, &target)?;
            return Some(Written::at(self.source, name));
        }
        let source = self.read?(target.source.as_deref()?)?;
        let parsed = hew_parser::parse(&source);
        let name = crate::identity::declaration_name_span(&source, &parsed, &target)?;
        Some(Written::at(&source, name))
    }

    fn trait_text(self, id: DefId) -> String {
        let output = self.output;
        let defs = &output.defs;
        let mut methods: Vec<_> = defs
            .members_of_kind(id, DeclarationKind::TraitMethod)
            .collect();
        methods.sort_by_key(|method| {
            defs.site(*method)
                .map(hew_types::DeclarationOccurrence::ordinal)
        });
        let mut text = format!("trait {}", defs.name(id));
        if !methods.is_empty() {
            text.push_str(" {\n");
            for method in methods {
                if let Some(sig) = output.sigs().of(defs.callable(method)) {
                    let name = defs.name(method);
                    let line = signature_line(output, Some(method), name.as_str(), sig, true);
                    let _ = writeln!(text, "    {line};");
                }
            }
            text.push('}');
        }
        documented(&text, self.written(Resolution::Def(id)).doc.as_deref())
    }
}

/// The parts of a declaration that the checker doesn't keep.
#[derive(Default)]
struct Written {
    doc: Option<String>,
    /// What follows the name on its line: the type and value of a constant.
    rest: Option<String>,
}

impl Written {
    fn at(source: &str, name: OffsetSpan) -> Self {
        let line = source[..name.start].rfind('\n').map_or(0, |end| end + 1);
        let after = source[name.end..].lines().next().unwrap_or_default();
        let mut depth = 0_usize;
        let mut value = None;
        let mut end = None;
        for (token, span) in hew_lexer::lex(after) {
            match token {
                Token::LeftParen | Token::LeftBrace | Token::LeftBracket => depth += 1,
                Token::RightParen | Token::RightBrace | Token::RightBracket => {
                    depth = depth.saturating_sub(1);
                }
                Token::Equal if depth == 0 => value = value.or(Some(span.start)),
                Token::Semicolon if depth == 0 => {
                    end = Some(span.start);
                    break;
                }
                _ => {}
            }
        }
        // A value that takes several lines is left out.
        let rest = end.or(value).map(|end| after[..end].trim_end().to_string());
        // `enum Pay { Cash; }` on one line: the comment above is about `Pay`.
        let first_on_line = !source[line..name.start].contains(['{', '}', ';', ',']);
        let mut doc: Vec<&str> = source[..line]
            .lines()
            .rev()
            .map(str::trim)
            .skip_while(|line| line.starts_with("#["))
            .map_while(|line| line.strip_prefix("///"))
            .map(|line| line.strip_prefix(' ').unwrap_or(line))
            .collect();
        doc.reverse();
        Self {
            doc: (first_on_line && !doc.is_empty()).then(|| doc.join("\n")),
            rest,
        }
    }
}

/// Whether `id` declares a machine, which the checker sees as an enum.
fn is_machine(defs: &DefTable, id: DefId) -> bool {
    defs.members_of_kind(id, DeclarationKind::MachineState)
        .next()
        .is_some()
}

/// A type's declaration: its fields or variants, and what can be called on it.
pub(crate) fn type_text(output: &TypeCheckOutput, head: TypeHead) -> Option<String> {
    let definition =
        hew_types::method_resolution::lookup_type_def(&output.defs, &output.type_defs, head)?;
    let owner = head.declaration(&output.defs).map(NominalId::declaration);
    let receiver = Ty::named_head(
        head,
        definition
            .type_params
            .iter()
            .copied()
            .map(Ty::param)
            .collect(),
    );
    let mut methods = definition.methods.clone();
    methods.extend(crate::method_lookup::collect_method_sigs_for_receiver(
        output, &receiver,
    ));
    let mut methods: Vec<_> = methods.into_iter().collect();
    // The compiler's own methods use names that no source can write.
    methods.retain(|(name, sig)| {
        !name.contains('$') && !sig.param_names.iter().any(|name| name.contains('$'))
    });
    methods.sort_by(|(left, _), (right, _)| left.cmp(right));
    let methods = methods.iter().map(|(name, sig)| {
        let id = sig
            .impl_method
            .as_ref()
            .map(|method| method.declaration)
            .or_else(|| {
                output
                    .defs
                    .member(owner?, hew_parser::ast::Symbol::intern(name))
            });
        signature_line(output, id, name, sig, definition.kind != TypeDefKind::Actor)
    });
    let is_interface = head
        .nominal()
        .is_some_and(|id| crate::is_service_interface(output, id));
    let order = |name: &str| {
        owner.and_then(|owner| {
            let id = output
                .defs
                .member(owner, hew_parser::ast::Symbol::intern(name))?;
            Some(output.defs.site(id)?.ordinal())
        })
    };
    let machine = owner.is_some_and(|owner| is_machine(&output.defs, owner));
    let mut text = type_header(&output.defs, &definition, machine, is_interface);
    let mut members = type_members(&definition, machine, order);
    if definition.has_unnamed_fields() {
        let fields: Vec<_> = definition
            .field_order
            .iter()
            .filter_map(|name| Some(definition.fields.get(name)?.user_facing().to_string()))
            .collect();
        let _ = write!(text, "({});", fields.join(", "));
        members.clear();
    }
    let members = members.into_iter().chain(methods).collect::<Vec<_>>();
    if !members.is_empty() {
        let _ = write!(text, " {{\n    {}\n}}", members.join("\n    "));
    }
    Some(documented(&text, definition.doc_comment.as_deref()))
}

fn type_header(defs: &DefTable, definition: &TypeDef, machine: bool, is_interface: bool) -> String {
    let kind = match definition.kind {
        _ if machine => "machine",
        TypeDefKind::Struct | TypeDefKind::Record => "type",
        TypeDefKind::Enum => "enum",
        TypeDefKind::Actor if is_interface => "interface",
        TypeDefKind::Actor => "actor",
        TypeDefKind::Supervisor => "supervisor",
        TypeDefKind::Machine => "machine",
    };
    let parameters = parameters_text(defs, &definition.type_params, &definition.bounds);
    format!("{kind} {}{parameters}", definition.name)
}

/// The fields and variants of a type, in the order it declares them.
fn type_members(
    definition: &TypeDef,
    machine: bool,
    order: impl Fn(&str) -> Option<u32>,
) -> Vec<String> {
    let mut fields: Vec<_> = definition.fields.iter().collect();
    fields.sort_by_key(|(name, _)| {
        let declared = definition
            .field_order
            .iter()
            .position(|field| field == *name);
        (declared.unwrap_or(usize::MAX), name.as_str())
    });
    let mut variants: Vec<_> = definition.variants.iter().collect();
    variants.sort_by_key(|(name, _)| (order(name).unwrap_or(u32::MAX), name.as_str()));
    fields
        .into_iter()
        .map(|(name, ty)| {
            // A definition does not say whether an actor's field is `let` or
            // `var`, so the text claims neither.
            if definition.kind == TypeDefKind::Actor {
                format!("// state {name}: {}", ty.user_facing())
            } else {
                format!("{name}: {};", ty.user_facing())
            }
        })
        .chain(variants.into_iter().map(|(name, payload)| {
            let variant = variant_declaration(name, payload);
            if machine {
                format!("state {variant}")
            } else {
                variant
            }
        }))
        .collect()
}

fn variant_declaration(name: &str, payload: &VariantDef) -> String {
    match payload {
        VariantDef::Unit => format!("{name};"),
        VariantDef::Tuple(types) => {
            let types: Vec<_> = types
                .iter()
                .map(|ty| ty.user_facing().to_string())
                .collect();
            format!("{name}({});", types.join(", "))
        }
        VariantDef::Struct(fields) => {
            let fields: Vec<_> = fields
                .iter()
                .map(|(name, ty)| format!("{name}: {};", ty.user_facing()))
                .collect();
            format!("{name} {{ {} }}", fields.join(" "))
        }
    }
}

/// `Option` or `Result`, which the compiler declares.
fn builtin_enum_text(builtin: BuiltinType) -> Option<String> {
    let family = builtin.generic_enum()?;
    let variants: Vec<_> = (0..family.variants.len())
        .filter_map(|index| builtin_variant(builtin, index))
        .collect();
    Some(code(&format!(
        "enum {}<{}> {{\n    {};\n}}",
        builtin.canonical_name(),
        family.type_params.join(", "),
        variants.join(";\n    ")
    )))
}

fn builtin_variant(builtin: BuiltinType, index: usize) -> Option<String> {
    let family = builtin.generic_enum()?;
    let variant = family.variants.get(index)?;
    let payload: Vec<_> = variant
        .payload_type_args
        .iter()
        .filter_map(|argument| family.type_params.get(*argument).copied())
        .collect();
    Some(if payload.is_empty() {
        variant.name.to_string()
    } else {
        format!("{}({})", variant.name, payload.join(", "))
    })
}

/// One variant, qualified by its enum.
fn variant_text(output: &TypeCheckOutput, head: TypeHead, index: u32) -> Option<String> {
    if let Some(builtin) = head.builtin() {
        let variant = builtin_variant(builtin, index as usize)?;
        return Some(code(&format!("{}.{variant}", builtin.canonical_name())));
    }
    let owner = head.declaration(&output.defs)?;
    let definition = output.type_defs.get(&owner)?;
    let target = crate::identity::declaration_target(output, Resolution::Variant(head, index))?;
    let payload = definition.variants.get(&target.name)?;
    let declaration = variant_declaration(&target.name, payload);
    Some(code(&format!(
        "{}.{}",
        definition.name,
        declaration.trim_end_matches(';')
    )))
}

/// A callable's signature and documentation. `method` says that it is called
/// on a value, which the signature of a library method doesn't record.
pub(crate) fn signature_text(
    output: &TypeCheckOutput,
    id: Option<DefId>,
    name: &str,
    sig: &FnSig,
    method: bool,
) -> String {
    documented(
        &signature_line(output, id, name, sig, method),
        sig.doc_comment.as_deref(),
    )
}

/// A signature as its declaration writes it, with the receiver and the generic
/// parameters that belong to it.
fn signature_line(
    output: &TypeCheckOutput,
    id: Option<DefId>,
    name: &str,
    sig: &FnSig,
    method: bool,
) -> String {
    let defs = &output.defs;
    let own: Vec<_> = sig
        .type_params
        .iter()
        .filter(|parameter| {
            let owner = parameter.id.declaration_owner();
            id.is_none_or(|id| owner.is_none_or(|owner| owner == defs.callable(id)))
        })
        .copied()
        .collect();
    let generics = parameters_text(defs, &own, &sig.bounds);
    let kind = id.map(|id| defs.kind(id));
    let method = method
        || matches!(
            kind,
            Some(
                DeclarationKind::ImplMethod
                    | DeclarationKind::TraitMethod
                    | DeclarationKind::DefaultImplMethod
            )
        );
    let mut parameters = format_fn_hover_params(sig);
    if method && !sig.associated {
        parameters.insert(0, receiver_text(sig).to_string());
    }
    let line = format_fn_sig_line(&format!("{name}{generics}"), &parameters, sig);
    if kind == Some(DeclarationKind::ActorReceive) {
        format!("receive {line}")
    } else {
        line
    }
}

/// The receiver as a method's declaration writes it.
fn receiver_text(sig: &FnSig) -> &'static str {
    if sig.consumes_receiver {
        "consume self"
    } else if sig.requires_mutable_receiver {
        "var self"
    } else {
        "self"
    }
}

/// The signature of a method that the compiler provides, as hover, `hew doc`
/// and `hew explain` show it.
#[must_use]
pub fn provided_method_signature(name: &str, sig: &FnSig) -> String {
    let mut parameters = format_fn_hover_params(sig);
    if !sig.associated {
        parameters.insert(0, receiver_text(sig).to_string());
    }
    format_fn_sig_line(name, &parameters, sig)
}

fn parameters_text(defs: &DefTable, parameters: &[ParamHead], bounds: &ParamBounds) -> String {
    if parameters.is_empty() {
        return String::new();
    }
    let parameters: Vec<_> = parameters
        .iter()
        .map(|parameter| {
            format!(
                "{}{}",
                parameter.spelling,
                bounds_text(defs, bounds, parameter.id)
            )
        })
        .collect();
    format!("<{}>", parameters.join(", "))
}

/// `: Ord + From<Low>`, or nothing for an unbounded parameter.
fn bounds_text(defs: &DefTable, bounds: &ParamBounds, parameter: hew_types::TypeParamId) -> String {
    let bounds: Vec<_> = bounds
        .of(parameter)
        .map(|bound| {
            let arguments: Vec<_> = bound
                .args
                .iter()
                .map(|ty| ty.user_facing().to_string())
                .chain(
                    bound
                        .assoc
                        .iter()
                        .map(|(name, ty)| format!("{name} = {}", ty.user_facing())),
                )
                .collect();
            let name = defs.name(bound.trait_id);
            if arguments.is_empty() {
                name.to_string()
            } else {
                format!("{name}<{}>", arguments.join(", "))
            }
        })
        .collect();
    if bounds.is_empty() {
        String::new()
    } else {
        format!(": {}", bounds.join(" + "))
    }
}

pub(crate) fn code(text: &str) -> String {
    format!("```hew\n{text}\n```")
}

fn documented(text: &str, doc: Option<&str>) -> String {
    let code = code(text);
    match doc {
        Some(doc) => with_doc(code, doc),
        None => code,
    }
}

fn with_doc(mut text: String, doc: &str) -> String {
    let _ = write!(text, "\n\n---\n\n{doc}");
    text
}
