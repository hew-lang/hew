//! Render [`DocModule`] items to HTML fragments.

use pulldown_cmark::{CodeBlockKind, Event, HeadingLevel, Options, Parser, Tag, TagEnd};
use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::fmt::Write as _;

use crate::util::html_escape;

use super::config::DocSiteConfig;
use super::extract::{
    DocActor, DocConst, DocField, DocFunction, DocImpl, DocMachine, DocMachineMember, DocMethod,
    DocModule, DocTrait, DocType, DocTypeAlias,
};
use super::highlight;
use super::template::highlight_signature;

/// Shift a pulldown-cmark heading level by `offset`, clamping to 1–6.
fn shift_level(level: HeadingLevel, offset: u8) -> HeadingLevel {
    let n = level as u8;
    let shifted = (n + offset).min(6);
    match shifted {
        1 => HeadingLevel::H1,
        2 => HeadingLevel::H2,
        3 => HeadingLevel::H3,
        4 => HeadingLevel::H4,
        5 => HeadingLevel::H5,
        _ => HeadingLevel::H6,
    }
}

fn shift_and_sanitize_event(event: Event<'_>, heading_offset: u8) -> Event<'_> {
    match event {
        Event::Start(Tag::Heading {
            level,
            id,
            classes,
            attrs,
        }) => Event::Start(Tag::Heading {
            level: shift_level(level, heading_offset),
            id,
            classes,
            attrs,
        }),
        Event::End(TagEnd::Heading(level)) => {
            Event::End(TagEnd::Heading(shift_level(level, heading_offset)))
        }
        Event::Start(Tag::Link {
            link_type,
            dest_url,
            title,
            id,
        }) => Event::Start(Tag::Link {
            link_type,
            dest_url: if super::is_safe_doc_url(&dest_url) {
                dest_url
            } else {
                "#".into()
            },
            title,
            id,
        }),
        Event::Start(Tag::Image {
            link_type,
            dest_url,
            title,
            id,
        }) => Event::Start(Tag::Image {
            link_type,
            dest_url: if super::is_safe_doc_url(&dest_url) {
                dest_url
            } else {
                "".into()
            },
            title,
            id,
        }),
        other => other,
    }
}

/// Raw HTML as the page shows it: comments are left out, `<br>` breaks the
/// line, and any other markup is text. `in_comment` carries a comment over the
/// lines of one HTML block, which arrive as separate events.
fn raw_html_event(raw: &str, in_comment: &mut bool) -> Option<Event<'static>> {
    let mut shown = String::new();
    let mut rest = raw;
    loop {
        if *in_comment {
            let Some(end) = rest.find("-->") else { break };
            rest = &rest[end + 3..];
            *in_comment = false;
        }
        let Some(start) = rest.find("<!--") else {
            shown.push_str(rest);
            break;
        };
        shown.push_str(&rest[..start]);
        rest = &rest[start + 4..];
        *in_comment = true;
    }
    let tag = shown.trim();
    let line_break = tag
        .strip_prefix('<')
        .and_then(|tag| tag.strip_suffix('>'))
        .is_some_and(|tag| {
            tag.trim_end_matches('/')
                .trim_end()
                .eq_ignore_ascii_case("br")
        });
    if line_break {
        Some(Event::HardBreak)
    } else if tag.is_empty() {
        None
    } else {
        Some(Event::Text(shown.into()))
    }
}

/// Convert a Markdown doc comment to an HTML fragment.
///
/// `heading_offset` is added to every heading level so that `# Examples`
/// inside a doc comment (which would normally emit `<h1>`) becomes `<h4>`
/// when the item heading is `<h3>` (offset = 3).  Pass `0` for no shift.
///
/// Code blocks with language `hew` (or no language) are highlighted using
/// the lexer-based Shiki-compatible highlighter.
fn markdown_to_html(md: &str, heading_offset: u8, references: &TypeIndex) -> String {
    let opts =
        Options::ENABLE_TABLES | Options::ENABLE_STRIKETHROUGH | Options::ENABLE_HEADING_ATTRIBUTES;
    let parser = Parser::new_ext(md, opts);

    let mut html = String::new();
    let mut in_code_block = false;
    let mut code_lang = String::new();
    let mut code_buf = String::new();
    let mut link_depth = 0usize;
    let mut in_comment = false;
    // Accumulate non-code-block events so push_html sees the full stream
    // and its table state machine stays intact across Event boundaries.
    let mut pending: Vec<Event<'_>> = Vec::new();

    for event in parser {
        let event = shift_and_sanitize_event(event, heading_offset);

        match event {
            Event::Start(Tag::CodeBlock(kind)) => {
                // Flush pending non-code events before the code block.
                pulldown_cmark::html::push_html(&mut html, pending.drain(..));
                in_code_block = true;
                code_buf.clear();
                code_lang = match kind {
                    CodeBlockKind::Fenced(lang) => lang.to_string(),
                    CodeBlockKind::Indented => String::new(),
                };
            }
            Event::End(TagEnd::CodeBlock) => {
                in_code_block = false;
                let primary_lang = code_lang.split(',').next().unwrap_or_default().trim();
                if primary_lang.is_empty() || primary_lang == "hew" {
                    html.push_str(&highlight::highlight(&code_buf));
                } else {
                    let language = primary_lang
                        .chars()
                        .filter(|character| {
                            character.is_ascii_alphanumeric() || "_+-".contains(*character)
                        })
                        .collect::<String>();
                    html.push_str("<pre><code");
                    if !language.is_empty() {
                        html.push_str(" class=\"language-");
                        html.push_str(&html_escape(&language));
                        html.push('"');
                    }
                    html.push('>');
                    html.push_str(&html_escape(&code_buf));
                    html.push_str("</code></pre>");
                }
            }
            Event::Text(text) if in_code_block => {
                code_buf.push_str(&text);
            }
            Event::Html(raw) | Event::InlineHtml(raw) => {
                pending.extend(raw_html_event(&raw, &mut in_comment));
            }
            Event::End(TagEnd::HtmlBlock) => {
                in_comment = false;
                pending.push(event);
            }
            Event::Start(Tag::Link { .. }) => {
                link_depth += 1;
                pending.push(event);
            }
            Event::End(TagEnd::Link) => {
                link_depth = link_depth.saturating_sub(1);
                pending.push(event);
            }
            Event::Code(code) if link_depth == 0 => {
                if let Some(href) = inline_reference(&code, references) {
                    pending.push(Event::Html(
                        format!(
                            "<a href=\"{}\"><code>{}</code></a>",
                            html_escape(href),
                            html_escape(&code)
                        )
                        .into(),
                    ));
                } else {
                    pending.push(Event::Code(code));
                }
            }
            event => {
                if !in_code_block {
                    pending.push(event);
                }
            }
        }
    }

    // Flush any remaining non-code events.
    pulldown_cmark::html::push_html(&mut html, pending.drain(..));

    html
}

fn inline_reference<'a>(code: &str, references: &'a TypeIndex) -> Option<&'a str> {
    if let Some(href) = references.get(code) {
        return Some(href);
    }
    if let Some((base, _)) = code.split_once('<') {
        if let Some(href) = references.get(base.trim()) {
            return Some(href);
        }
    }
    if let Some(call) = code.strip_suffix("()") {
        if call.contains('.') {
            return references.get(call).map(String::as_str);
        }
    }
    None
}

fn push_doc(out: &mut String, doc: Option<&String>, index: &TypeIndex) {
    if let Some(d) = doc {
        out.push_str("<div class=\"doc\">");
        // Items are rendered under <h3>; shift doc `#` → <h4> (offset 3).
        out.push_str(&markdown_to_html(d, 3, index));
        out.push_str("</div>\n");
    }
}

/// Render an inline doc fragment (used inside dl entries and method lists).
fn render_inline_doc(doc: Option<&String>, index: &TypeIndex) -> String {
    if let Some(d) = doc {
        // Method/field docs sit inside an <h4> context; shift doc `#` → <h5> (offset 4).
        format!(
            "<div class=\"inline-doc\">{}</div>\n",
            markdown_to_html(d, 4, index)
        )
    } else {
        String::new()
    }
}

fn render_fields_dl(fields: &[DocField], index: &TypeIndex) -> String {
    if fields.is_empty() {
        return String::new();
    }
    let mut out = String::from("<h4>Fields</h4>\n<dl class=\"fields\">\n");
    for field in fields {
        out.push_str("<dt>");
        out.push_str(&html_escape(&field.name));
        out.push_str(": <span class=\"ty\">");
        let highlighted = highlight_signature(&field.ty);
        out.push_str(&link_signature_types(&highlighted, index));
        out.push_str("</span></dt>\n");
        if let Some(doc) = &field.doc {
            out.push_str("<dd>");
            out.push_str(&markdown_to_html(doc, 4, index));
            out.push_str("</dd>\n");
        }
    }
    out.push_str("</dl>\n");
    out
}

/// Map from bare type name to its intra-page anchor href (`#type.Foo`).
///
/// Used by `link_signature_types` to wrap type-coloured tokens in signature
/// HTML with clickable anchors. Only same-module types are indexed; bare names
/// are always unique within one module so no disambiguation is needed.
type TypeIndex = HashMap<String, String>;

/// Cross-page destinations that are safe to link by an unqualified name.
///
/// A name is omitted as soon as two different declarations claim it. Local
/// declarations are added separately and always win while rendering their own
/// module.
#[derive(Debug, Default)]
pub struct ReferenceIndex {
    destinations: HashMap<String, String>,
    ambiguous: HashSet<String>,
}

impl ReferenceIndex {
    fn insert(&mut self, name: String, href: String) {
        if self.ambiguous.contains(&name) {
            return;
        }
        if let Some(existing) = self.destinations.get(&name) {
            if existing != &href {
                self.destinations.remove(&name);
                self.ambiguous.insert(name);
            }
        } else {
            self.destinations.insert(name, href);
        }
    }
}

fn add_type_reference(
    index: &mut ReferenceIndex,
    filename: &str,
    module_name: &str,
    alias: &str,
    name: &str,
    anchor: &str,
) {
    let href = format!("{filename}#{anchor}.{name}");
    index.insert(name.to_string(), href.clone());
    index.insert(format!("{module_name}.{name}"), href.clone());
    index.insert(format!("{alias}.{name}"), href);
}

fn impl_target_name(target: &str) -> &str {
    target
        .split('<')
        .next()
        .unwrap_or(target)
        .rsplit(['.', ':'])
        .find(|part| !part.is_empty())
        .unwrap_or(target)
        .trim()
}

/// Index `Type.method` for every trait method surfaced on a documented type.
///
/// A type's own entry carries the `method.Type.name` anchor whatever the
/// trait's visibility, so a reference to `Type.method` does not depend on
/// whether the trait that supplies it is public. Only `module.types` entries
/// list trait methods; a builtin, alias or machine target has no such anchor.
fn add_trait_method_references(
    index: &mut ReferenceIndex,
    module: &DocModule,
    filename: &str,
    module_name: &str,
    alias: &str,
) {
    for tr in &module.traits {
        for target in &tr.implementation_targets {
            let target = impl_target_name(target);
            if !module.types.iter().any(|ty| ty.name == target) {
                continue;
            }
            for method in &tr.methods {
                let href = format!("{filename}#method.{target}.{}", method.name);
                index.insert(format!("{target}.{}", method.name), href.clone());
                index.insert(
                    format!("{module_name}.{target}.{}", method.name),
                    href.clone(),
                );
                index.insert(format!("{alias}.{target}.{}", method.name), href);
            }
        }
    }
}

/// Build links for public types across all generated modules.
///
/// Bare names are retained only when they resolve to one destination. Fully
/// qualified module and method names remain available even when a bare name is
/// shared by several modules.
#[must_use]
pub fn build_reference_index(modules: &[DocModule]) -> ReferenceIndex {
    let mut index = ReferenceIndex::default();
    for module in modules {
        let filename = super::module_to_filename(&module.name, "html");
        let module_name = display_module_name(&module.name);
        index.insert(module_name.clone(), filename.clone());
        let alias = module_name.rsplit('.').next().unwrap_or(&module_name);

        for function in &module.functions {
            let href = format!("{filename}#fn.{}", function.name);
            index.insert(format!("{module_name}.{}", function.name), href.clone());
            index.insert(format!("{alias}.{}", function.name), href);
        }

        for ty in &module.types {
            add_type_reference(&mut index, &filename, &module_name, alias, &ty.name, "type");
        }
        for actor in &module.actors {
            add_type_reference(
                &mut index,
                &filename,
                &module_name,
                alias,
                &actor.name,
                "actor",
            );
        }
        for machine in &module.machines {
            add_type_reference(
                &mut index,
                &filename,
                &module_name,
                alias,
                &machine.name,
                "machine",
            );
        }
        for tr in module.traits.iter().filter(|tr| tr.is_public) {
            add_type_reference(
                &mut index,
                &filename,
                &module_name,
                alias,
                &tr.name,
                "trait",
            );
            for method in &tr.methods {
                index.insert(
                    format!("{}.{}", tr.name, method.name),
                    format!("{filename}#method.{}.{}", tr.name, method.name),
                );
            }
        }
        for type_alias in &module.type_aliases {
            add_type_reference(
                &mut index,
                &filename,
                &module_name,
                alias,
                &type_alias.name,
                "typealias",
            );
        }

        let declared = module
            .types
            .iter()
            .map(|ty| ty.name.as_str())
            .chain(module.actors.iter().map(|actor| actor.name.as_str()))
            .chain(module.machines.iter().map(|machine| machine.name.as_str()))
            .chain(module.type_aliases.iter().map(|alias| alias.name.as_str()))
            .collect::<HashSet<_>>();
        add_trait_method_references(&mut index, module, &filename, &module_name, alias);
        for implementation in &module.impls {
            let target = impl_target_name(&implementation.target);
            if !declared.contains(target) {
                let href = format!("{filename}#impl.{target}");
                index.insert(target.to_string(), href.clone());
                index.insert(format!("{module_name}.{target}"), href);
            }
            for method in &implementation.methods {
                index.insert(
                    format!("{target}.{}", method.name),
                    format!("{filename}#method.{target}.{}", method.name),
                );
            }
        }
    }
    index
}

/// Build a type index for the current module: maps bare type name → anchor href.
///
/// Types (`#type.Foo`), actors (`#actor.Foo`), and traits (`#trait.Foo`) are
/// all indexed. Same-module only; inter-module links are out of scope for this
/// feature — following cross-module refs would require a multi-module index not
/// available at per-module render time.
fn build_type_index(module: &DocModule, references: &ReferenceIndex) -> TypeIndex {
    let mut index = references.destinations.clone();
    for t in &module.types {
        index.insert(t.name.clone(), format!("#type.{}", t.name));
    }
    for a in &module.actors {
        index.insert(a.name.clone(), format!("#actor.{}", a.name));
    }
    for machine in &module.machines {
        index.insert(machine.name.clone(), format!("#machine.{}", machine.name));
    }
    for t in module.traits.iter().filter(|t| t.is_public) {
        index.insert(t.name.clone(), format!("#trait.{}", t.name));
    }
    for tr in &module.traits {
        for target in &tr.implementation_targets {
            let target = impl_target_name(target);
            if !module.types.iter().any(|ty| ty.name == target) {
                continue;
            }
            for method in &tr.methods {
                index.insert(
                    format!("{target}.{}", method.name),
                    format!("#method.{target}.{}", method.name),
                );
            }
        }
    }
    index
}

/// Post-process a highlighted signature HTML string, wrapping type-coloured
/// tokens with intra-page anchor links when the type appears in `index`.
///
/// The highlight step emits `<span style="color:#2dd4bf">TypeName</span>` for
/// `PascalCase` identifiers and built-in type names. This function scans for
/// those spans and replaces them with
/// `<a href="..."><span ...>TypeName</span></a>` when the unescaped content
/// matches an indexed type name.
fn link_signature_types(highlighted: &str, index: &TypeIndex) -> String {
    // The colour emitted by highlight_signature / token_color for type tokens.
    const TYPE_COLOR: &str = "#2dd4bf";
    let open_tag = format!("<span style=\"color:{TYPE_COLOR}\">");

    if index.is_empty() {
        return highlighted.to_string();
    }

    let mut out = String::with_capacity(highlighted.len() + index.len() * 30);
    let mut rest = highlighted;

    while let Some(pos) = rest.find(&open_tag) {
        out.push_str(&rest[..pos]);
        let after_open = &rest[pos + open_tag.len()..];
        // Find the matching </span>
        if let Some(end) = after_open.find("</span>") {
            let inner = &after_open[..end];
            // Reverse HTML-escape to get the plain type name for index lookup
            let name = inner
                .replace("&amp;", "&")
                .replace("&lt;", "<")
                .replace("&gt;", ">")
                .replace("&quot;", "\"");
            if let Some(href) = index.get(&name) {
                out.push_str("<a href=\"");
                out.push_str(href);
                out.push_str("\">");
                out.push_str(&open_tag);
                out.push_str(inner);
                out.push_str("</span></a>");
            } else {
                // Not in index — emit unchanged
                out.push_str(&open_tag);
                out.push_str(inner);
                out.push_str("</span>");
            }
            rest = &after_open[end + "</span>".len()..];
        } else {
            // Malformed span — emit as-is
            out.push_str(&rest[pos..]);
            return out;
        }
    }

    out.push_str(rest);
    out
}

/// Render a list of methods or handlers under a named heading. `owner` is
/// the parent item's name (trait or actor), used to namespace each
/// method's HTML `id` so two traits on the same page can expose methods
/// with overlapping names without colliding on the anchor.
fn render_methods_list(
    heading: &str,
    owner: &str,
    methods: &[DocMethod],
    index: &TypeIndex,
) -> String {
    if methods.is_empty() {
        return String::new();
    }
    let mut out = format!("<h4>{}</h4>\n", html_escape(heading));
    for m in methods {
        out.push_str("<div class=\"method\">\n<h5 class=\"sig\" id=\"method.");
        out.push_str(&html_escape(owner));
        out.push('.');
        out.push_str(&html_escape(&m.name));
        out.push_str("\">");
        let highlighted = highlight_signature(&m.signature);
        out.push_str(&link_signature_types(&highlighted, index));
        out.push_str("</h5>\n");
        out.push_str(&render_inline_doc(m.doc.as_ref(), index));
        out.push_str("</div>\n");
    }
    out
}

fn render_function(f: &DocFunction, index: &TypeIndex) -> String {
    let mut out = String::from("<div class=\"item\">\n<h3 id=\"fn.");
    out.push_str(&html_escape(&f.name));
    out.push_str("\">Function <code>");
    out.push_str(&html_escape(&f.name));
    out.push_str("</code></h3>\n");
    out.push_str("<span class=\"sig\">");
    let highlighted = highlight_signature(&f.signature);
    out.push_str(&link_signature_types(&highlighted, index));
    out.push_str("</span>\n");
    push_doc(&mut out, f.doc.as_ref(), index);
    out.push_str("</div>\n");
    out
}

/// Extract the type name of the first parameter from a formatted trait method
/// signature string such as `fn foo(val: Value, key: String) -> i32`.
///
/// Returns `None` when the parameter list is empty.  Used by
/// `traits_for_type` to decide whether a trait "belongs to" a given type.
fn first_param_type(sig: &str) -> Option<&str> {
    // Skip past 'fn name(' to the parameter list.
    let after_paren = sig.find('(').map(|i| &sig[i + 1..])?;
    // First param may be "name: Type" or just "Type".
    let (_, ty_part) = after_paren.split_once(':').unwrap_or(("", after_paren));
    // Take the first identifier token (stops at whitespace/punct).
    let ty_name = ty_part
        .trim_start()
        .split(|c: char| !c.is_alphanumeric() && c != '_')
        .next()?;
    if ty_name.is_empty() {
        None
    } else {
        Some(ty_name)
    }
}

/// Return the subset of `traits` whose methods have `type_name` as the type
/// of their first parameter.
///
/// This is the same-module heuristic used to surface trait methods directly
/// on an opaque type's entry.  Only same-module traits are considered; no
/// cross-module lookup is performed.
fn traits_for_type<'a>(traits: &'a [DocTrait], type_name: &str) -> Vec<&'a DocTrait> {
    traits
        .iter()
        .filter(|tr| {
            tr.implementation_targets
                .iter()
                .any(|target| impl_target_name(target) == type_name)
                || tr
                    .methods
                    .iter()
                    .any(|m| first_param_type(&m.signature) == Some(type_name))
        })
        .collect()
}

/// Render a type item (struct or enum).
///
/// When same-module traits expose methods that take this type as their first
/// parameter, a "Methods" block is rendered on the type's entry so users do
/// not need to navigate to a separate `Trait FooMethods` section.
fn render_type(
    t: &DocType,
    index: &TypeIndex,
    module_traits: &[DocTrait],
    method_anchors: &mut HashSet<String>,
) -> String {
    let mut out = String::from("<div class=\"item\">\n<h3 id=\"type.");
    out.push_str(&html_escape(&t.name));
    out.push_str("\">");
    out.push_str(if t.kind == "struct" { "Struct" } else { "Enum" });
    out.push_str(" <code>");
    out.push_str(&html_escape(&t.name));
    out.push_str("</code></h3>\n");
    push_doc(&mut out, t.doc.as_ref(), index);
    out.push_str(&render_fields_dl(&t.fields, index));
    if !t.variants.is_empty() {
        out.push_str("<h4>Variants</h4>\n<dl class=\"variants\">\n");
        for v in &t.variants {
            out.push_str("<dt><code>");
            out.push_str(&html_escape(&v.name));
            if !v.shape.is_empty() {
                let highlighted = highlight_signature(&v.shape);
                out.push_str(&link_signature_types(&highlighted, index));
            }
            out.push_str("</code></dt>\n");
            if let Some(doc) = &v.doc {
                out.push_str("<dd>");
                out.push_str(&markdown_to_html(doc, 4, index));
                out.push_str("</dd>\n");
            }
        }
        out.push_str("</dl>\n");
    }

    // Surface methods from same-module traits whose first parameter is this type.
    let implementors = traits_for_type(module_traits, &t.name);
    if !implementors.is_empty() {
        out.push_str("<h4>Methods</h4>\n");
        for tr in implementors {
            let applicable: Vec<&DocMethod> = tr
                .methods
                .iter()
                .filter(|m| {
                    tr.implementation_targets
                        .iter()
                        .any(|target| impl_target_name(target) == t.name.as_str())
                        || first_param_type(&m.signature) == Some(t.name.as_str())
                })
                .collect();
            if !applicable.is_empty() {
                if tr.is_public {
                    out.push_str("<p class=\"trait-ref\">via <a href=\"#trait.");
                    out.push_str(&html_escape(&tr.name));
                    out.push_str("\"><code>");
                    out.push_str(&html_escape(&tr.name));
                    out.push_str("</code></a></p>\n");
                }
                for m in applicable {
                    out.push_str("<div class=\"method\">\n<h5 class=\"sig\"");
                    let anchor = format!("method.{}.{}", t.name, m.name);
                    if method_anchors.insert(anchor.clone()) {
                        out.push_str(" id=\"");
                        out.push_str(&html_escape(&anchor));
                        out.push('"');
                    }
                    out.push('>');
                    let highlighted = highlight_signature(&m.signature);
                    out.push_str(&link_signature_types(&highlighted, index));
                    out.push_str("</h5>\n");
                    out.push_str(&render_inline_doc(m.doc.as_ref(), index));
                    out.push_str("</div>\n");
                }
            }
        }
    }

    out.push_str("</div>\n");
    out
}

fn render_actor(a: &DocActor, index: &TypeIndex) -> String {
    let mut out = String::from("<div class=\"item\">\n<h3 id=\"actor.");
    out.push_str(&html_escape(&a.name));
    out.push_str("\">Actor <code>");
    out.push_str(&html_escape(&a.name));
    out.push_str("</code></h3>\n");
    push_doc(&mut out, a.doc.as_ref(), index);
    out.push_str(&render_fields_dl(&a.fields, index));
    out.push_str(&render_methods_list(
        "Handlers",
        &a.name,
        &a.handlers,
        index,
    ));
    out.push_str("</div>\n");
    out
}

fn render_machine_members(
    heading: &str,
    members: &[DocMachineMember],
    index: &TypeIndex,
) -> String {
    if members.is_empty() {
        return String::new();
    }
    let mut out = format!(
        "<h4>{}</h4>\n<dl class=\"variants\">\n",
        html_escape(heading)
    );
    for member in members {
        out.push_str("<dt><code>");
        out.push_str(&html_escape(&member.name));
        let highlighted = highlight_signature(&member.shape);
        out.push_str(&link_signature_types(&highlighted, index));
        out.push_str("</code></dt>\n");
    }
    out.push_str("</dl>\n");
    out
}

fn render_machine(machine: &DocMachine, index: &TypeIndex) -> String {
    let mut out = String::from("<div class=\"item\">\n<h3 id=\"machine.");
    out.push_str(&html_escape(&machine.name));
    out.push_str("\">Machine <code>");
    out.push_str(&html_escape(&machine.name));
    out.push_str("</code></h3>\n<span class=\"sig\">");
    out.push_str(&highlight_signature(&machine.signature));
    out.push_str("</span>\n");
    out.push_str(&render_machine_members("States", &machine.states, index));
    out.push_str(&render_machine_members("Events", &machine.events, index));
    out.push_str(&render_machine_members("Outputs", &machine.outputs, index));
    out.push_str(
        "<p>See the <a href=\"language.machines.html\">machine reference</a> for generated step, report, output, and state-name APIs.</p>\n",
    );
    out.push_str("</div>\n");
    out
}

fn render_trait(t: &DocTrait, index: &TypeIndex) -> String {
    let mut out = String::from("<div class=\"item\">\n<h3 id=\"trait.");
    out.push_str(&html_escape(&t.name));
    out.push_str("\">Trait <code>");
    out.push_str(&html_escape(&t.name));
    out.push_str("</code></h3>\n");
    push_doc(&mut out, t.doc.as_ref(), index);
    out.push_str(&render_methods_list("Methods", &t.name, &t.methods, index));
    out.push_str("</div>\n");
    out
}

/// Render documented methods from an inherent implementation block.
fn render_impl(
    i: &DocImpl,
    index: &TypeIndex,
    include_target_anchor: bool,
    method_anchors: &mut HashSet<String>,
) -> String {
    let target = impl_target_name(&i.target);
    let mut out = String::from("<div class=\"item impl\">\n<h3");
    if include_target_anchor {
        out.push_str(" id=\"impl.");
        out.push_str(&html_escape(target));
        out.push('"');
    }
    out.push_str("><code>");
    out.push_str(&html_escape(&i.signature));
    out.push_str("</code></h3>\n");
    push_doc(&mut out, i.doc.as_ref(), index);
    for method in &i.methods {
        let anchor = format!("method.{target}.{}", method.name);
        out.push_str("<div class=\"method\">\n<h4 class=\"sig\"");
        if method_anchors.insert(anchor.clone()) {
            out.push_str(" id=\"");
            out.push_str(&html_escape(&anchor));
            out.push('"');
        }
        out.push('>');
        let highlighted = highlight_signature(&method.signature);
        out.push_str(&link_signature_types(&highlighted, index));
        out.push_str("</h4>\n");
        out.push_str(&render_inline_doc(method.doc.as_ref(), index));
        out.push_str("</div>\n");
    }
    out.push_str("</div>\n");
    out
}

fn render_const(c: &DocConst, index: &TypeIndex) -> String {
    let mut out = String::from("<div class=\"item\">\n<h3 id=\"const.");
    out.push_str(&html_escape(&c.name));
    out.push_str("\">Constant <code>");
    out.push_str(&html_escape(&c.name));
    out.push_str("</code></h3>\n");
    let sig = format!("{}const {}: {} = {}", c.visibility, c.name, c.ty, c.value);
    out.push_str("<span class=\"sig\">");
    let highlighted = highlight_signature(&sig);
    out.push_str(&link_signature_types(&highlighted, index));
    out.push_str("</span>\n");
    push_doc(&mut out, c.doc.as_ref(), index);
    out.push_str("</div>\n");
    out
}

fn render_type_alias(ta: &DocTypeAlias, index: &TypeIndex) -> String {
    let mut out = String::from("<div class=\"item\">\n<h3 id=\"typealias.");
    out.push_str(&html_escape(&ta.name));
    out.push_str("\">Type alias <code>");
    out.push_str(&html_escape(&ta.name));
    out.push_str("</code></h3>\n");
    let sig = format!("{}type {} = {}", ta.visibility, ta.name, ta.ty);
    out.push_str("<span class=\"sig\">");
    let highlighted = highlight_signature(&sig);
    out.push_str(&link_signature_types(&highlighted, index));
    out.push_str("</span>\n");
    push_doc(&mut out, ta.doc.as_ref(), index);
    out.push_str("</div>\n");
    out
}

fn display_module_name(name: &str) -> String {
    name.replace("::", ".")
}

fn doc_title(doc: Option<&str>) -> Option<&str> {
    doc?.lines()
        .map(str::trim)
        .find(|line| !line.is_empty())?
        .strip_prefix("# ")
}

fn doc_without_title(doc: &str) -> &str {
    let Some(position) = doc.find("# ") else {
        return doc;
    };
    let after_title = &doc[position..];
    after_title
        .find('\n')
        .map_or("", |newline| &after_title[newline + 1..])
}

/// Reader-facing title for a generated page.
#[must_use]
pub fn page_title(module: &DocModule, is_guide: bool) -> String {
    if is_guide {
        if let Some(title) = doc_title(module.doc.as_deref()) {
            return title.to_string();
        }
    }
    display_module_name(&module.name)
}

/// Render a full module page body (without the outer HTML wrapper).
#[cfg(test)]
#[must_use]
pub fn render_module(module: &DocModule) -> String {
    let references = build_reference_index(std::slice::from_ref(module));
    render_module_with_index(module, &references, false)
}

/// Render a module with links to unambiguous declarations in the complete
/// generated reference.
#[must_use]
#[expect(
    clippy::too_many_lines,
    reason = "sequential rendering of each item kind"
)]
pub fn render_module_with_index(
    module: &DocModule,
    references: &ReferenceIndex,
    is_guide: bool,
) -> String {
    let mut body = String::new();
    let index = build_type_index(module, references);

    if is_guide {
        body.push_str("<h1>");
        body.push_str(&html_escape(&page_title(module, true)));
        body.push_str("</h1>\n");
    } else {
        body.push_str("<h1>Module <code>");
        body.push_str(&html_escape(&display_module_name(&module.name)));
        body.push_str("</code></h1>\n");
    }

    if let Some(d) = &module.doc {
        body.push_str("<div class=\"doc\">");
        if is_guide {
            body.push_str(&markdown_to_html(doc_without_title(d), 0, &index));
        } else {
            // Module-level docs are under <h1>; shift doc `#` → <h2>.
            body.push_str(&markdown_to_html(d, 1, &index));
        }
        body.push_str("</div>\n");
    }

    // Table of contents
    let has_items = !module.functions.is_empty()
        || !module.types.is_empty()
        || !module.actors.is_empty()
        || !module.machines.is_empty()
        || module.traits.iter().any(|t| t.is_public)
        || !module.impls.is_empty()
        || !module.consts.is_empty()
        || !module.type_aliases.is_empty();
    if has_items {
        body.push_str("<h2>Contents</h2>\n<ul>\n");
        for f in &module.functions {
            body.push_str("<li><a href=\"#fn.");
            body.push_str(&html_escape(&f.name));
            body.push_str("\">fn ");
            body.push_str(&html_escape(&f.name));
            body.push_str("</a></li>\n");
        }
        for t in &module.types {
            body.push_str("<li><a href=\"#type.");
            body.push_str(&html_escape(&t.name));
            body.push_str("\">");
            body.push_str(t.kind);
            body.push(' ');
            body.push_str(&html_escape(&t.name));
            body.push_str("</a></li>\n");
        }
        for a in &module.actors {
            body.push_str("<li><a href=\"#actor.");
            body.push_str(&html_escape(&a.name));
            body.push_str("\">actor ");
            body.push_str(&html_escape(&a.name));
            body.push_str("</a></li>\n");
        }
        for machine in &module.machines {
            body.push_str("<li><a href=\"#machine.");
            body.push_str(&html_escape(&machine.name));
            body.push_str("\">machine ");
            body.push_str(&html_escape(&machine.name));
            body.push_str("</a></li>\n");
        }
        for t in module.traits.iter().filter(|t| t.is_public) {
            body.push_str("<li><a href=\"#trait.");
            body.push_str(&html_escape(&t.name));
            body.push_str("\">trait ");
            body.push_str(&html_escape(&t.name));
            body.push_str("</a></li>\n");
        }
        for c in &module.consts {
            body.push_str("<li><a href=\"#const.");
            body.push_str(&html_escape(&c.name));
            body.push_str("\">const ");
            body.push_str(&html_escape(&c.name));
            body.push_str("</a></li>\n");
        }
        for ta in &module.type_aliases {
            body.push_str("<li><a href=\"#typealias.");
            body.push_str(&html_escape(&ta.name));
            body.push_str("\">type ");
            body.push_str(&html_escape(&ta.name));
            body.push_str("</a></li>\n");
        }
        if !module.impls.is_empty() {
            body.push_str("<li><a href=\"#implementations\">inherent methods</a></li>\n");
        }
        body.push_str("</ul>\n");
    }

    if !module.functions.is_empty() {
        body.push_str("<h2>Functions</h2>\n");
        for f in &module.functions {
            body.push_str(&render_function(f, &index));
        }
    }

    // Type entries and inherent impls share one set so a trait method and an
    // inherent method of the same name on one type cannot repeat an id.
    let mut method_anchors = HashSet::default();
    if !module.types.is_empty() {
        body.push_str("<h2>Types</h2>\n");
        for t in &module.types {
            body.push_str(&render_type(t, &index, &module.traits, &mut method_anchors));
        }
    }

    if !module.actors.is_empty() {
        body.push_str("<h2>Actors</h2>\n");
        for a in &module.actors {
            body.push_str(&render_actor(a, &index));
        }
    }

    if !module.machines.is_empty() {
        body.push_str("<h2>Machines</h2>\n");
        for machine in &module.machines {
            body.push_str(&render_machine(machine, &index));
        }
    }

    if module.traits.iter().any(|t| t.is_public) {
        body.push_str("<h2>Traits</h2>\n");
        for t in module.traits.iter().filter(|t| t.is_public) {
            body.push_str(&render_trait(t, &index));
        }
    }

    if !module.impls.is_empty() {
        body.push_str("<h2 id=\"implementations\">Inherent methods</h2>\n");
        let mut target_anchors = HashSet::default();
        for i in &module.impls {
            let target = impl_target_name(&i.target).to_string();
            let include_target_anchor = target_anchors.insert(target);
            body.push_str(&render_impl(
                i,
                &index,
                include_target_anchor,
                &mut method_anchors,
            ));
        }
    }

    if !module.consts.is_empty() {
        body.push_str("<h2>Constants</h2>\n");
        for c in &module.consts {
            body.push_str(&render_const(c, &index));
        }
    }

    if !module.type_aliases.is_empty() {
        body.push_str("<h2>Type aliases</h2>\n");
        for ta in &module.type_aliases {
            body.push_str(&render_type_alias(ta, &index));
        }
    }

    body
}

/// Render an index page listing all documented modules, grouped by section.
#[must_use]
pub fn render_index(modules: &[DocModule], config: &DocSiteConfig) -> String {
    let mut body = format!("<h1>{}</h1>\n", html_escape(&config.index_title));
    if !config.index_description.trim().is_empty() {
        body.push_str("<p>");
        body.push_str(&html_escape(config.index_description.trim()));
        body.push_str("</p>\n");
    }
    if config.module_filter {
        body.push_str("<label class=\"search-label\" for=\"module-search\">Find a guide or module</label>\n<input id=\"module-search\" class=\"module-search\" type=\"search\" placeholder=\"Filter by name or description\" autocomplete=\"off\">\n<p id=\"search-status\" class=\"search-status\" aria-live=\"polite\"></p>\n");
    }

    let mut language_mods: Vec<&DocModule> = Vec::new();
    let mut root_mods: Vec<&DocModule> = Vec::new();
    let mut groups: std::collections::BTreeMap<String, Vec<&DocModule>> =
        std::collections::BTreeMap::new();

    for m in modules {
        if config.is_guide(&m.name) {
            language_mods.push(m);
            continue;
        }
        let after_root = m.name.find("::").map_or("", |i| &m.name[i + 2..]);
        if after_root.contains("::") {
            let category = after_root.split("::").next().unwrap_or(after_root);
            groups.entry(category.to_string()).or_default().push(m);
        } else {
            root_mods.push(m);
        }
    }
    language_mods.sort_by_key(|module| (config.guide_rank(&module.name), &module.name));

    render_guide_index(&mut body, &language_mods, config);

    body.push_str("<section class=\"doc-section\" id=\"modules\"><h2>");
    body.push_str(&html_escape(&config.module_title));
    body.push_str("</h2>\n<p>");
    body.push_str(&html_escape(&config.module_description));
    body.push_str("</p>\n");
    if !root_mods.is_empty() {
        body.push_str("<ul class=\"module-list\">\n");
        for m in &root_mods {
            render_index_entry(&mut body, m, false, config);
        }
        body.push_str("</ul>\n");
    }

    for (category, mods) in &groups {
        body.push_str("<h3 class=\"section-heading\">");
        body.push_str(&html_escape(category));
        body.push_str("</h3>\n<ul class=\"module-list\">\n");
        for m in mods {
            render_index_entry(&mut body, m, false, config);
        }
        body.push_str("</ul>\n");
    }
    body.push_str("</section>\n");

    if config.error_reference {
        body.push_str(
            "<section class=\"doc-section\" id=\"errors\"><h2>Error codes</h2>\n<p>Every coded compiler error, such as <code>error[E_OWN_USE_AFTER_MOVE]</code>, has a page that explains its cause and how to fix it. <a href=\"err/index.html\">Browse the error codes</a>, or run <code>hew explain &lt;CODE&gt;</code> in a terminal.</p>\n</section>\n",
        );
    }

    body
}

/// The sidebar's `current_module` for pages of the error code reference.
pub const ERROR_REFERENCE: &str = "::errors";

/// Render one error code page body: its code as the title, then the page.
#[must_use]
pub fn render_error_page(code: &str, body_markdown: &str) -> String {
    let mut html = format!("<h1><code>{}</code></h1>\n", html_escape(code));
    html.push_str(&link_error_pages(&markdown_to_html(
        body_markdown,
        0,
        &TypeIndex::default(),
    )));
    html
}

/// Render the error code index: every code with its summary.
#[must_use]
pub fn render_error_index(pages: &[(&str, String)]) -> String {
    let mut body = String::from(
        "<h1>Error codes</h1>\n<p>Every coded compiler error prints its code, as in <code>error[E_OWN_USE_AFTER_MOVE]</code>. Each page below explains what the error means and how to fix it. In a terminal, <code>hew explain &lt;CODE&gt;</code> shows the same page.</p>\n<label class=\"search-label\" for=\"module-search\">Find an error code</label>\n<input id=\"module-search\" class=\"module-search\" type=\"search\" placeholder=\"Filter by code or description\" autocomplete=\"off\">\n<p id=\"search-status\" class=\"search-status\" aria-live=\"polite\"></p>\n<ul class=\"module-list\">\n",
    );
    for (code, summary) in pages {
        let search = html_escape(&format!("{code} {summary}"));
        let code = html_escape(code);
        let _ = writeln!(
            body,
            "<li class=\"module-entry\" data-search=\"{search}\"><a class=\"module-link\" href=\"{code}.html\"><code>{code}</code></a><p>{}</p></li>",
            link_error_pages(&markdown_inline(summary))
        );
    }
    body.push_str("</ul>\n");
    body
}

/// Render one line of Markdown without a wrapping paragraph.
fn markdown_inline(text: &str) -> String {
    let html = markdown_to_html(text, 0, &TypeIndex::default());
    html.trim()
        .strip_prefix("<p>")
        .and_then(|inner| inner.strip_suffix("</p>"))
        .unwrap_or(html.trim())
        .to_string()
}

/// Point `E_CODE.md` links, which work on GitHub, at the HTML pages.
fn link_error_pages(html: &str) -> String {
    let mut out = String::with_capacity(html.len());
    let mut rest = html;
    while let Some(start) = rest.find("href=\"E_") {
        let (before, after) = rest.split_at(start + "href=\"".len());
        out.push_str(before);
        let end = after.find('"').unwrap_or(after.len());
        let target = &after[..end];
        match target.strip_suffix(".md") {
            Some(code) => {
                out.push_str(code);
                out.push_str(".html");
            }
            None => out.push_str(target),
        }
        rest = &after[end..];
    }
    out.push_str(rest);
    out
}

/// Render the persistent cross-page navigation for an HTML documentation site.
#[must_use]
pub fn render_sidebar(
    modules: &[DocModule],
    config: &DocSiteConfig,
    current_module: Option<&str>,
) -> String {
    let mut guides: Vec<&DocModule> = modules
        .iter()
        .filter(|module| config.is_guide(&module.name))
        .collect();
    guides.sort_by_key(|module| (config.guide_rank(&module.name), &module.name));

    let mut root_modules = Vec::new();
    let mut module_groups: std::collections::BTreeMap<String, Vec<&DocModule>> =
        std::collections::BTreeMap::new();
    for module in modules
        .iter()
        .filter(|module| !config.is_guide(&module.name))
    {
        let after_root = module
            .name
            .find("::")
            .map_or("", |index| &module.name[index + 2..]);
        if after_root.contains("::") {
            let category = after_root.split("::").next().unwrap_or(after_root);
            module_groups
                .entry(category.to_string())
                .or_default()
                .push(module);
        } else {
            root_modules.push(module);
        }
    }

    let index_current = current_module.is_none().then_some(" aria-current=\"page\"");
    let mut navigation = format!(
        "<nav class=\"docs-navigation\" aria-label=\"Reference pages\">\n<a class=\"docs-home\" href=\"index.html\"{}>Reference home</a>\n",
        index_current.unwrap_or("")
    );
    if config.error_reference {
        let current = if current_module == Some(ERROR_REFERENCE) {
            " aria-current=\"page\""
        } else {
            ""
        };
        let _ = writeln!(
            navigation,
            "<a class=\"docs-home\" href=\"err/index.html\"{current}>Error codes</a>"
        );
    }
    if !guides.is_empty() {
        navigation.push_str(
            "<div class=\"sidebar-section\"><p class=\"sidebar-title\">Guides</p>\n<ul>\n",
        );
        for guide in guides {
            render_sidebar_link(&mut navigation, guide, config, current_module, true);
        }
        navigation.push_str("</ul></div>\n");
    }

    navigation.push_str("<div class=\"sidebar-section\"><p class=\"sidebar-title\">");
    navigation.push_str(&html_escape(&config.module_title));
    navigation.push_str("</p>\n");
    if !root_modules.is_empty() {
        let open = current_module
            .is_some_and(|name| root_modules.iter().any(|module| module.name == name));
        render_sidebar_module_group(
            &mut navigation,
            "Core modules",
            &root_modules,
            config,
            current_module,
            open,
        );
    }
    for (category, modules) in module_groups {
        let open =
            current_module.is_some_and(|name| modules.iter().any(|module| module.name == name));
        render_sidebar_module_group(
            &mut navigation,
            &category,
            &modules,
            config,
            current_module,
            open,
        );
    }
    navigation.push_str("</div>\n</nav>");
    navigation
}

fn render_sidebar_module_group(
    output: &mut String,
    title: &str,
    modules: &[&DocModule],
    config: &DocSiteConfig,
    current_module: Option<&str>,
    open: bool,
) {
    output.push_str("<details class=\"sidebar-module-group\"");
    if open {
        output.push_str(" open");
    }
    output.push_str("><summary>");
    output.push_str(&html_escape(title));
    output.push_str("</summary>\n<ul>\n");
    for module in modules {
        render_sidebar_link(output, module, config, current_module, false);
    }
    output.push_str("</ul></details>\n");
}

fn render_sidebar_link(
    output: &mut String,
    module: &DocModule,
    config: &DocSiteConfig,
    current_module: Option<&str>,
    is_guide: bool,
) {
    let label = config.guide_entry(&module.name).map_or_else(
        || {
            if is_guide {
                page_title(module, true)
            } else {
                display_module_name(&module.name)
            }
        },
        |guide| guide.label.clone(),
    );
    output.push_str("<li><a href=\"");
    output.push_str(&html_escape(&super::module_to_filename(
        &module.name,
        "html",
    )));
    output.push('"');
    if current_module == Some(module.name.as_str()) {
        output.push_str(" aria-current=\"page\"");
    }
    output.push('>');
    output.push_str(&html_escape(&label));
    output.push_str("</a></li>\n");
}

fn render_guide_index(body: &mut String, guides: &[&DocModule], config: &DocSiteConfig) {
    if guides.is_empty() {
        return;
    }

    body.push_str(
        "<nav class=\"index-nav\" aria-label=\"Reference sections\"><a href=\"#guides\">",
    );
    body.push_str(&html_escape(&config.guide_title));
    body.push_str("</a><a href=\"#modules\">");
    body.push_str(&html_escape(&config.module_title));
    body.push_str("</a></nav>\n");
    body.push_str("<section class=\"doc-section\" id=\"guides\"><h2>");
    body.push_str(&html_escape(&config.guide_title));
    body.push_str("</h2>\n");

    let mut guide_intro = String::new();
    if let Some(start) = config
        .guide_start
        .as_deref()
        .and_then(|name| guides.iter().find(|module| module.name == name))
    {
        guide_intro.push_str("Start with <a href=\"");
        guide_intro.push_str(&html_escape(&super::module_to_filename(
            &start.name,
            "html",
        )));
        guide_intro.push_str("\">");
        guide_intro.push_str(&html_escape(&page_title(start, true)));
        guide_intro.push_str("</a>. ");
    }
    guide_intro.push_str(&html_escape(&config.guide_description));
    if !guide_intro.trim().is_empty() {
        body.push_str("<p>");
        body.push_str(guide_intro.trim());
        body.push_str("</p>\n");
    }

    if config.guide_groups.is_empty() {
        body.push_str("<ul class=\"module-list\">\n");
        for guide in guides {
            render_index_entry(body, guide, true, config);
        }
        body.push_str("</ul>\n");
    } else {
        render_guide_groups(body, guides, config);
    }
    body.push_str("</section>\n");
}

fn render_guide_groups(body: &mut String, guides: &[&DocModule], config: &DocSiteConfig) {
    for group in &config.guide_groups {
        body.push_str("<section class=\"guide-group\"><h3>");
        body.push_str(&html_escape(&group.title));
        body.push_str("</h3>\n<ul class=\"module-list\">\n");
        for guide in &group.guides {
            if let Some(module) = guides.iter().find(|module| module.name == guide.module) {
                render_index_entry(body, module, true, config);
            }
        }
        body.push_str("</ul></section>\n");
    }

    let remaining_guides: Vec<&&DocModule> = guides
        .iter()
        .filter(|module| config.guide_entry(&module.name).is_none())
        .collect();
    if !remaining_guides.is_empty() {
        body.push_str(
            "<section class=\"guide-group\"><h3>More guides</h3>\n<ul class=\"module-list\">\n",
        );
        for module in remaining_guides {
            render_index_entry(body, module, true, config);
        }
        body.push_str("</ul></section>\n");
    }
}

fn render_index_entry(body: &mut String, m: &DocModule, is_guide: bool, config: &DocSiteConfig) {
    let filename = super::module_to_filename(&m.name, "html");
    let guide = is_guide.then(|| config.guide_entry(&m.name)).flatten();
    let summary = if let Some(guide) = guide {
        guide.summary.clone()
    } else {
        module_summary(m.doc.as_deref())
    };
    let display_name = if let Some(guide) = guide {
        guide.label.clone()
    } else if is_guide {
        page_title(m, true)
    } else {
        display_module_name(&m.name)
    };
    body.push_str("<li class=\"module-entry\" data-search=\"");
    body.push_str(&html_escape(&format!("{display_name} {summary}")));
    body.push_str("\"><a href=\"");
    body.push_str(&html_escape(&filename));
    body.push_str("\">");
    if is_guide {
        body.push_str(&html_escape(&display_name));
    } else {
        body.push_str("<code>");
        body.push_str(&html_escape(&display_name));
        body.push_str("</code>");
    }
    body.push_str("</a>");
    if !summary.is_empty() {
        body.push_str("<span class=\"module-desc\">");
        body.push_str(&html_escape(&summary));
        body.push_str("</span>");
    }
    body.push_str("</li>\n");
}

fn module_summary(doc: Option<&str>) -> String {
    let Some(doc) = doc else {
        return String::new();
    };
    let mut lines = doc.lines().map(str::trim).peekable();
    while lines
        .peek()
        .is_some_and(|line| line.is_empty() || line.starts_with('#'))
    {
        lines.next();
    }
    let markdown = lines
        .take_while(|line| !line.is_empty())
        .collect::<Vec<_>>()
        .join(" ");
    let mut plain = String::new();
    for event in Parser::new_ext(&markdown, Options::ENABLE_STRIKETHROUGH) {
        match event {
            Event::Text(text) | Event::Code(text) => plain.push_str(&text),
            Event::SoftBreak | Event::HardBreak => plain.push(' '),
            _ => {}
        }
    }
    plain.split_whitespace().collect::<Vec<_>>().join(" ")
}

#[cfg(test)]
mod tests {
    use super::super::config::{GuideEntry, GuideGroup};
    use super::super::extract::extract_docs;
    use super::*;

    #[test]
    fn raw_html_shows_as_text_without_its_comments() {
        let html = markdown_to_html(
            "<!-- hidden\n\nstill hidden -->\n\none<br>two <!-- gone --> `Vec` <b>three</b>\n\n<script>alert(1)</script>\n",
            0,
            &TypeIndex::default(),
        );
        assert!(!html.contains("hidden") && !html.contains("gone"), "{html}");
        assert!(html.contains("one<br />\ntwo"), "{html}");
        assert!(html.contains("&lt;b&gt;three&lt;/b&gt;"), "{html}");
        assert!(html.contains("&lt;script&gt;"), "{html}");
        assert!(!html.contains("<script>"), "{html}");
    }

    #[test]
    fn render_contains_function() {
        let source = r"/// Adds numbers.
pub fn add(a: i32, b: i32) -> i32 {
    a + b
}
";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "math");
        let html = render_module(&module);
        assert!(html.contains("fn add"));
        assert!(html.contains("Adds numbers."));
    }

    #[test]
    fn render_index_links() {
        let module = DocModule {
            name: "std::math".to_string(),
            doc: Some("Math utilities.".to_string()),
            functions: vec![],
            types: vec![],
            actors: vec![],
            machines: vec![],
            traits: vec![],
            impls: vec![],
            consts: vec![],
            type_aliases: vec![],
        };
        let html = render_index(&[module], &DocSiteConfig::default());
        assert!(html.contains("std.math.html"));
        assert!(html.contains("std.math"));
        assert!(html.contains("Math utilities."));
        assert!(html.contains("module-search"));
    }

    #[test]
    fn index_summary_uses_plain_text_from_markdown() {
        let module = DocModule {
            name: "language::actors".to_string(),
            doc: Some(
                "# Actors\n\nMessages must satisfy [Send](language.ownership.html#send) and `Result`."
                    .to_string(),
            ),
            functions: vec![],
            types: vec![],
            actors: vec![],
            machines: vec![],
            traits: vec![],
            impls: vec![],
            consts: vec![],
            type_aliases: vec![],
        };
        let html = render_index(&[module], &DocSiteConfig::default());
        assert!(html.contains("Messages must satisfy Send and Result."));
        assert!(!html.contains("[Send]("));
    }

    #[test]
    fn render_index_uses_reader_facing_guide_groups() {
        let module = DocModule {
            name: "language::basics".to_string(),
            doc: Some("# Language basics\n\nA long technical introduction.".to_string()),
            functions: vec![],
            types: vec![],
            actors: vec![],
            machines: vec![],
            traits: vec![],
            impls: vec![],
            consts: vec![],
            type_aliases: vec![],
        };
        let advanced = DocModule {
            name: "language::advanced".to_string(),
            doc: Some("# Advanced topics\n\nExplore advanced behavior.".to_string()),
            functions: vec![],
            types: vec![],
            actors: vec![],
            machines: vec![],
            traits: vec![],
            impls: vec![],
            consts: vec![],
            type_aliases: vec![],
        };
        let config = DocSiteConfig {
            guide_title: "Learn Hew".to_string(),
            guide_order: vec!["language::advanced".to_string()],
            guide_groups: vec![GuideGroup {
                title: "Start here".to_string(),
                guides: vec![GuideEntry {
                    module: "language::basics".to_string(),
                    label: "Basics".to_string(),
                    summary: "Write a first program.".to_string(),
                }],
            }],
            ..DocSiteConfig::default()
        };

        let html = render_index(&[module, advanced], &config);
        assert!(html.contains("<h2>Learn Hew</h2>"));
        assert!(html.contains("aria-label=\"Reference sections\""));
        assert!(html.contains("href=\"#guides\""));
        assert!(html.contains("href=\"#modules\""));
        assert!(html.contains("<h3>Start here</h3>"));
        assert!(html.contains(">Basics</a>"));
        assert!(html.contains(">Write a first program.</span>"));
        assert!(html.contains("<h3>More guides</h3>"));
        assert!(html.contains(">Advanced topics</a>"));
        assert!(html.contains(">Explore advanced behavior.</span>"));
        assert!(!html.contains("A long technical introduction."));
        assert!(!html.contains("module-desc\"> —"));
    }

    #[test]
    fn sidebar_marks_current_page_and_groups_modules() {
        let guide = DocModule {
            name: "language::basics".to_string(),
            doc: Some("# Language basics".to_string()),
            functions: vec![],
            types: vec![],
            actors: vec![],
            machines: vec![],
            traits: vec![],
            impls: vec![],
            consts: vec![],
            type_aliases: vec![],
        };
        let module = DocModule {
            name: "std::net::http".to_string(),
            doc: Some("HTTP utilities.".to_string()),
            functions: vec![],
            types: vec![],
            actors: vec![],
            machines: vec![],
            traits: vec![],
            impls: vec![],
            consts: vec![],
            type_aliases: vec![],
        };
        let config = DocSiteConfig {
            guide_groups: vec![GuideGroup {
                title: "Start here".to_string(),
                guides: vec![GuideEntry {
                    module: "language::basics".to_string(),
                    label: "Basics".to_string(),
                    summary: "Write a first program.".to_string(),
                }],
            }],
            ..DocSiteConfig::default()
        };

        let html = render_sidebar(&[guide, module], &config, Some("std::net::http"));
        assert!(html.contains("aria-label=\"Reference pages\""));
        assert!(html.contains(">Basics</a>"));
        assert!(html.contains("<summary>net</summary>"));
        assert!(html.contains("href=\"std.net.http.html\" aria-current=\"page\""));
        assert!(!html.contains("docs-home\" href=\"index.html\" aria-current"));
    }

    #[test]
    fn render_enum_variants_with_docs() {
        let source = r"pub enum E {
    /// First variant.
    A;
    /// Second variant with payload.
    B(i64);
}
";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);
        assert!(html.contains("Variants"));
        assert!(html.contains("First variant."));
        assert!(html.contains("Second variant with payload."));
        assert!(html.contains('B'));
        assert!(html.contains("i64"));
    }

    #[test]
    fn render_trait_method_docs() {
        let source = r"pub trait T {
    /// Do the thing.
    fn do_it();
}
";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);
        assert!(html.contains("Do the thing."));
        assert!(html.contains("do_it"));
        assert!(html.contains("method.T.do_it"));
    }

    #[test]
    fn render_machine_surface_and_generated_api_link() {
        let source = r"pub machine Door {
    events { Open; }
    emits { Notice { text: string; } }
    state Shut;
    on Open: Shut => Shut reenter;
}
";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);
        assert!(html.contains("<h2>Machines</h2>"));
        assert!(html.contains("id=\"machine.Door\""));
        assert!(html.contains("<h4>States</h4>"));
        assert!(html.contains("<h4>Events</h4>"));
        assert!(html.contains("<h4>Outputs</h4>"));
        assert!(html.contains("language.machines.html"));
    }

    #[test]
    fn method_ids_are_namespaced_by_owner() {
        let source = r"pub trait A { fn shared(); }
pub trait B { fn shared(); }
";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);
        assert!(html.contains("method.A.shared"));
        assert!(html.contains("method.B.shared"));
    }

    #[test]
    fn api_search_destinations_are_heading_anchors() {
        let source = r"pub type Value {}
pub fn make(value: Value) -> Value { value }
pub trait ValueMethods { fn get(value: Value) -> i64; }
";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);
        assert!(html.contains("<h3 id=\"type.Value\">"));
        assert!(html.contains("<h3 id=\"fn.make\">"));
        assert!(html.contains("<h3 id=\"trait.ValueMethods\">"));
        assert!(html.contains("<h5 class=\"sig\" id=\"method.ValueMethods.get\">"));
    }

    #[test]
    fn render_const_and_type_alias() {
        let source = r"/// The answer.
pub const ANSWER: i32 = 42;

/// A user id.
pub type UserId = i64;
";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);
        assert!(html.contains("<h2>Constants</h2>"));
        assert!(html.contains("ANSWER"));
        assert!(html.contains("42"));
        assert!(html.contains("<h2>Type aliases</h2>"));
        assert!(html.contains("UserId"));
    }

    #[test]
    fn private_fn_omitted_from_html() {
        let source = "pub fn public() {}\nfn private_helper() {}\n";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);
        assert!(html.contains("public"));
        assert!(!html.contains("private_helper"));
    }

    #[test]
    fn markdown_renders_code_blocks() {
        let md = "Some text.\n\n```\nlet x = 1;\n```\n";
        let html = markdown_to_html(md, 0, &TypeIndex::default());
        assert!(html.contains("<code>"));
    }

    #[test]
    fn markdown_highlights_hew_fences_with_modifiers() {
        let html = markdown_to_html(
            "```hew,no_run\nlet value = 1;\n```\n",
            0,
            &TypeIndex::default(),
        );
        assert!(html.contains("class=\"shiki\""));
    }

    #[test]
    fn markdown_preserves_non_hew_fence_language() {
        let html = markdown_to_html("```json\n{\"ok\": true}\n```\n", 0, &TypeIndex::default());
        assert!(html.contains("<code class=\"language-json\">"));
        assert!(!html.contains("class=\"shiki\""));
    }

    #[test]
    fn markdown_renders_table_body_cells_as_td() {
        // pulldown-cmark maintains a table state machine across the event stream.
        // When push_html is called once per event the state resets and tbody cells
        // are emitted as <th> instead of <td>. Batching fixes this.
        let md = "| A | B |\n|---|---|\n| a1 | b1 |\n| a2 | b2 |\n";
        let html = markdown_to_html(md, 0, &TypeIndex::default());
        assert!(html.contains("<tbody>"), "table body must be present");
        // Count <td> occurrences — expect 4 for a 2-row, 2-col body
        let td_count = html.matches("<td>").count();
        assert!(
            td_count >= 4,
            "expected ≥4 <td> elements in tbody, got {td_count}"
        );
        // No <th> must appear inside <tbody>
        let tbody_start = html.find("<tbody>").expect("<tbody> must be present");
        let tbody_region = &html[tbody_start..];
        assert!(
            !tbody_region.contains("<th>"),
            "table body cells must be <td>, not <th>"
        );
    }

    // ── Feature 1: Markdown header demotion ──────────────────────────────────

    /// Doc `#` inside an item (h3 context) must not produce <h1>.
    #[test]
    fn doc_heading_demoted_under_item() {
        let source = r"/// # Examples
///
/// Some text.
pub fn foo() {}
";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);
        // # Examples → <h4> (offset 3), never <h1>
        assert!(
            !html.contains("<h1>Examples</h1>"),
            "h1 should not appear inside item doc"
        );
        assert!(
            html.contains("<h4>Examples</h4>"),
            "# Examples inside item doc must become <h4>"
        );
    }

    /// Doc `##` inside an item must become <h5>.
    #[test]
    fn doc_subheading_demoted_under_item() {
        let source = r"/// ## Sub
pub fn bar() {}
";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);
        assert!(
            html.contains("<h5>Sub</h5>"),
            "## Sub inside item doc must become <h5>"
        );
    }

    /// Module-level `#` doc heading must become <h2> (one below the page <h1>).
    #[test]
    fn module_doc_heading_demoted() {
        let source = "//! # Overview\n\npub fn x() {}\n";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);
        // Module docs get offset 1: # → <h2>
        assert!(
            !html.contains("<h1>Overview</h1>"),
            "module-doc # must not produce h1"
        );
        assert!(
            html.contains("<h2>Overview</h2>"),
            "module-doc # must become <h2>"
        );
    }

    // ── Feature 2: Cross-link types in signatures ─────────────────────────────

    /// Types defined in the same module are hyperlinked in function signatures.
    #[test]
    fn signature_types_are_linked() {
        let source = "pub type Value {}\npub fn stringify(val: Value) -> String;\n";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);
        assert!(
            html.contains("href=\"#type.Value\""),
            "Value in signature should link to #type.Value"
        );
    }

    /// Types not in the module are not given a (broken) link.
    #[test]
    fn unknown_type_not_linked() {
        let source = "pub fn foo(x: i32) -> i32 {}\n";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);
        // i32 is a built-in type coloured TY, but it's not in the module index
        assert!(
            !html.contains("href=\"#type.i32\""),
            "built-in i32 must not get a broken link"
        );
    }

    /// Types in trait method signatures are also linked.
    #[test]
    fn trait_method_signature_types_linked() {
        let source = "pub type Foo {}\ntrait FooMethods { fn get(v: Foo) -> Foo; }\n";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);
        // Both the param and return type should be linked
        assert!(
            html.contains("href=\"#type.Foo\""),
            "Foo in trait method signature must be linked"
        );
    }

    #[test]
    fn unique_cross_module_types_and_inline_references_are_linked() {
        let definition = hew_parser::parse("pub type Widget {}\n");
        let use_site =
            hew_parser::parse("//! Accept an `alpha.Widget`.\n\npub fn accept(value: Widget) {}\n");
        let modules = vec![
            extract_docs(&definition.program, "std::alpha"),
            extract_docs(&use_site.program, "std::consumer"),
        ];
        let references = build_reference_index(&modules);
        let html = render_module_with_index(&modules[1], &references, false);
        assert!(html.contains("href=\"std.alpha.html#type.Widget\""));
        assert!(
            html.contains("<a href=\"std.alpha.html#type.Widget\"><code>alpha.Widget</code></a>")
        );
    }

    #[test]
    fn ambiguous_cross_module_type_names_are_not_linked() {
        let first = hew_parser::parse("pub type Response {}\n");
        let second = hew_parser::parse("pub type Response {}\n");
        let use_site = hew_parser::parse("pub fn accept(value: Response) {}\n");
        let modules = vec![
            extract_docs(&first.program, "std::one"),
            extract_docs(&second.program, "std::two"),
            extract_docs(&use_site.program, "std::consumer"),
        ];
        let references = build_reference_index(&modules);
        let html = render_module_with_index(&modules[2], &references, false);
        assert!(!html.contains("href=\"std.one.html#type.Response\""));
        assert!(!html.contains("href=\"std.two.html#type.Response\""));
    }

    #[test]
    fn language_pages_use_their_reader_facing_title_once() {
        let source = "//! # Ownership and sending\n//!\n//! Start here.\n";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "language::ownership");
        let references = build_reference_index(std::slice::from_ref(&module));
        let html = render_module_with_index(&module, &references, true);
        assert_eq!(html.matches("<h1>Ownership and sending</h1>").count(), 1);
        assert!(!html.contains("Module <code>language.ownership</code>"));
    }

    // ── Feature 3: Methods on opaque types ────────────────────────────────────

    /// A `Methods` block appears on a type's entry when a same-module trait
    /// takes that type as the first parameter of its methods.
    #[test]
    fn opaque_type_surfaces_trait_methods() {
        let source = r"/// An opaque value.
pub type Value {}
/// Methods on Value.
trait ValueMethods {
    /// Serialize to JSON.
    fn stringify(val: Value) -> String;
    /// Extract integer.
    fn get_int(val: Value) -> i64;
}
";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);

        let type_pos = html
            .find("id=\"type.Value\"")
            .expect("type.Value anchor missing");
        let type_section = &html[type_pos..];
        assert!(
            type_section.contains("<h4>Methods</h4>"),
            "Methods heading must appear on the Value type entry"
        );
        assert!(
            type_section.contains("stringify"),
            "stringify must be listed"
        );
        assert!(type_section.contains("get_int"), "get_int must be listed");
        assert!(
            !html.contains("<h3>Trait <code>ValueMethods</code></h3>"),
            "private method traits must not be presented as public API"
        );
        assert_eq!(
            html.matches("id=\"method.ValueMethods.stringify\"").count(),
            0,
            "surfaced private methods must not create duplicate anchors"
        );
    }

    #[test]
    fn self_methods_link_from_their_public_type() {
        let source = r"/// A value. Call `Value.get()` to read it.
pub type Value { n: i64; }
trait ValueMethods {
    /// Read the value.
    fn get(self) -> i64;
}
impl ValueMethods for Value {
    fn get(self) -> i64 { self.n }
}
";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);

        assert!(html.contains("href=\"#method.Value.get\""));
        assert_eq!(html.matches("id=\"method.Value.get\"").count(), 1);
        assert!(html.contains("Read the value."));
    }

    #[test]
    fn public_trait_methods_link_from_their_type() {
        let source = r"/// A value. Call `Value.get()` to read it.
pub type Value { n: i64; }
/// Accessors.
pub trait ValueMethods {
    /// Read the value.
    fn get(self) -> i64;
}
impl ValueMethods for Value {
    fn get(self) -> i64 { self.n }
}
impl Value {
    /// Read it again.
    fn get(self) -> i64 { self.n }
}
";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);

        assert!(html.contains("href=\"#method.Value.get\""));
        assert_eq!(html.matches("id=\"method.Value.get\"").count(), 1);
        assert_eq!(html.matches("id=\"method.ValueMethods.get\"").count(), 1);
    }

    /// Only a documented type's entry lists trait methods, so a reference to a
    /// builtin's or an alias's trait method stays plain code.
    #[test]
    fn trait_methods_of_undocumented_targets_do_not_link() {
        for source in [
            "//! Use `i64.shout`.\npub trait Shout { fn shout(self) -> string; }\nimpl Shout for i64 { fn shout(self) -> string { \"x\" } }\n",
            "//! See `Meters.double`.\npub type Meters = f64;\npub trait Double { fn double(self) -> f64; }\nimpl Double for Meters { fn double(self) -> f64 { self * 2.0 } }\n",
        ] {
            let result = hew_parser::parse(source);
            let module = extract_docs(&result.program, "test");
            let html = render_module(&module);
            assert!(!html.contains("href=\"#method.i64.shout\""), "{html}");
            assert!(!html.contains("href=\"#method.Meters.double\""), "{html}");
        }
    }

    /// A trait whose methods do NOT take the type as first param does not
    /// produce a Methods block on that type.
    #[test]
    fn unrelated_trait_not_surfaced_on_type() {
        let source = r"pub type Foo {}
trait Other {
    fn helper(x: i32) -> i32;
}
";
        let result = hew_parser::parse(source);
        let module = extract_docs(&result.program, "test");
        let html = render_module(&module);

        let type_pos = html
            .find("id=\"type.Foo\"")
            .expect("type.Foo anchor missing");
        // The next top-level </div> closes the type item.
        let end = html[type_pos..]
            .find("</div>")
            .unwrap_or(html.len() - type_pos);
        let type_div = &html[type_pos..type_pos + end];
        assert!(
            !type_div.contains("<h4>Methods</h4>"),
            "unrelated trait must not produce a Methods block on Foo"
        );
    }

    /// `first_param_type` correctly extracts the type name from various signatures.
    #[test]
    fn first_param_type_extraction() {
        assert_eq!(
            first_param_type("fn foo(val: Value) -> String"),
            Some("Value")
        );
        assert_eq!(
            first_param_type("fn bar(x: i32, y: i32) -> i32"),
            Some("i32")
        );
        assert_eq!(first_param_type("fn baz()"), None);
        assert_eq!(
            first_param_type("fn qux(obj: Result) -> bool"),
            Some("Result")
        );
    }

    #[test]
    fn markdown_sanitizes_raw_html_and_unsafe_urls() {
        let md = concat!(
            "<script>alert(1)</script>\n\n",
            "Inline <img src=x onerror=alert(1)> text.\n\n",
            "[badjs](javascript:alert(1)) ",
            "[baddata](data:text/html,<script>x</script>) ",
            "[badvb](vbscript:msgbox(1)) ",
            "[obfuscated](java\tscript:alert(1)) ",
            "[safe](https://example.com) ",
            "![badimg](javascript:alert(1))"
        );
        let html = markdown_to_html(md, 0, &TypeIndex::default());
        assert!(!html.contains("<script>"), "{html}");
        assert!(!html.contains("<img src=x onerror"), "{html}");
        assert!(!html.contains("javascript:"), "{html}");
        assert!(!html.contains("data:text/html"), "{html}");
        assert!(!html.contains("vbscript:"), "{html}");
        assert!(html.contains("href=\"https://example.com\""), "{html}");
        assert!(
            html.contains("&lt;script&gt;alert(1)&lt;/script&gt;"),
            "{html}"
        );
    }
}
