//! Built-in attribute names and their legal positions. Other names resolve during macro expansion.

#[allow(
    clippy::wildcard_imports,
    reason = "grammar-area submodules share the parent parser namespace via the split"
)]
use super::*;

/// A syntactic position an attribute can appear in.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum AttrPosition {
    /// `type Name { .. }`.
    TypeDecl,
    /// An enum, including indirect and wire declarations.
    EnumDecl,
    /// A field inside a `type { .. }` body.
    Field,
    /// A free function (top-level `fn`, including `pub`/`package`).
    FreeFn,
    /// A `trait Name { .. }` declaration itself.
    TraitDecl,
    /// A method signature inside a `trait { .. }` body.
    TraitMethod,
    /// An `actor Name { .. }` declaration itself.
    ActorDecl,
    /// A service interface declaration.
    InterfaceDecl,
    /// A `machine Name { .. }` declaration.
    MachineDecl,
    /// A plain `fn` inside an actor body (lifecycle hooks).
    ActorMemberFn,
    /// An interceptor function inside a supervisor body.
    SupervisorMemberFn,
    /// A `receive fn` inside an actor body.
    ActorReceiveFn,
    /// A method inside an `impl { .. }` block.
    ImplMethod,
    /// A `fn` inside an `extern "C" { .. }` block.
    ExternFn,
    /// A position no attribute is legal in (`const`, `import`, `supervisor`,
    /// a type alias, a tuple-form record, an `impl`/`extern`
    /// block's own header, an actor `init`/`let`/`var` field).
    /// No table entry ever names this
    /// variant, so every attribute found here is unconditionally
    /// `E_UNKNOWN_ATTRIBUTE`.
    Unsupported,
}

/// Compiler-internal substrate attributes legal only inside the standard library (`std/`).
///
/// Single authoritative list shared between the parser's closed attribute table,
/// `hew-types::stdlib_authority`, and the type checker's non-`std/` gate.
pub const SUBSTRATE_ATTRIBUTES: &[&str] = &[
    "lang_item",
    "intrinsic",
    "runtime_capability",
    "runtime",
    "io_timeout",
];

/// Whether `name` is a compiler-internal substrate attribute legal only inside `std/`.
#[must_use]
pub fn is_substrate_attribute(name: &str) -> bool {
    SUBSTRATE_ATTRIBUTES.contains(&name)
}

// Keep spelling suggestions and placement checks on the same list.
const ATTRIBUTES: &[(&[&str], &[AttrPosition])] = {
    use AttrPosition::{
        ActorDecl, ActorMemberFn, ActorReceiveFn, EnumDecl, ExternFn, Field, FreeFn, ImplMethod,
        InterfaceDecl, MachineDecl, SupervisorMemberFn, TraitDecl, TraitMethod, TypeDecl,
    };
    // `#[lang_item]` can appear on every declaration shape tracked by
    // `hew-types::stdlib_authority::AuthorityDeclarationKind` (all of which
    // retain `lang_item` or `attributes` on the AST node). Narrower substrate
    // attributes (`#[intrinsic]`, `#[runtime_capability]`, `#[runtime]`) list
    // only positions whose AST nodes retain them so no substrate attribute is
    // ever silently dropped before the checker's `std/` gate runs.
    const LANG_ITEM_POSITIONS: &[AttrPosition] = &[
        TypeDecl,
        EnumDecl,
        TraitDecl,
        TraitMethod,
        FreeFn,
        ImplMethod,
        ExternFn,
    ];

    &[
        (&["open"], &[EnumDecl]),
        (
            &["repr", "resource", "linear", "opaque", "json", "yaml"],
            &[TypeDecl, EnumDecl],
        ),
        (
            &["wire"],
            &[
                TypeDecl,
                EnumDecl,
                MachineDecl,
                Field,
                ActorReceiveFn,
                InterfaceDecl,
            ],
        ),
        (
            &[
                "test",
                "bench",
                "export",
                "ignore",
                "should_panic",
                "real_time",
                "timeout",
            ],
            &[FreeFn],
        ),
        (&["serial"], &[FreeFn, TypeDecl, EnumDecl, Field]),
        (&["on"], &[ActorMemberFn, ImplMethod]),
        (&["intercept"], &[ActorMemberFn, SupervisorMemberFn]),
        (&["every"], &[ActorReceiveFn]),
        (&["max_heap", "background"], &[ActorDecl]),
        (
            &["nowait"],
            &[
                FreeFn,
                ImplMethod,
                ActorMemberFn,
                ActorReceiveFn,
                SupervisorMemberFn,
            ],
        ),
        (&["confined"], &[FreeFn, ActorDecl]),
        (&["extern_symbol"], &[ImplMethod, ExternFn]),
        (&["offload", "blocking_on"], &[ExternFn]),
        (&["lang_item"], LANG_ITEM_POSITIONS),
        (&["intrinsic", "io_timeout"], &[FreeFn, ImplMethod]),
        (
            &["runtime_capability"],
            &[ExternFn, FreeFn, ImplMethod, TraitMethod],
        ),
        (&["runtime"], &[ImplMethod]),
    ]
};

fn legal_positions(name: &str) -> Option<&'static [AttrPosition]> {
    ATTRIBUTES
        .iter()
        .find_map(|(names, positions)| names.contains(&name).then_some(*positions))
}

fn requires_test(name: &str, position: AttrPosition) -> bool {
    position == AttrPosition::FreeFn
        && matches!(
            name,
            "ignore" | "should_panic" | "real_time" | "timeout" | "serial"
        )
}

fn position_help(name: &str) -> String {
    let positions = legal_positions(name).unwrap_or_default();
    let places: Vec<_> = positions
        .iter()
        .map(|position| match position {
            AttrPosition::TypeDecl if name == "wire" => "a type with named fields",
            AttrPosition::TypeDecl => "a type",
            AttrPosition::EnumDecl => "an enum",
            AttrPosition::Field => "a field",
            AttrPosition::FreeFn if requires_test(name, *position) => {
                "a free function marked `#[test]` or `#[bench]`"
            }
            AttrPosition::FreeFn => "a free function",
            AttrPosition::TraitDecl => "a trait",
            AttrPosition::TraitMethod => "a trait method",
            AttrPosition::ActorDecl => "an actor",
            AttrPosition::InterfaceDecl => "an interface",
            AttrPosition::MachineDecl => "a machine",
            AttrPosition::ActorMemberFn => "an actor method",
            AttrPosition::SupervisorMemberFn => "a supervisor method",
            AttrPosition::ActorReceiveFn => "an actor `receive fn`",
            AttrPosition::ImplMethod if name == "on" => {
                "a linear type's `impl` method for `on(abandon)`"
            }
            AttrPosition::ImplMethod => "an `impl` method",
            AttrPosition::ExternFn => "an `extern` function",
            AttrPosition::Unsupported => unreachable!(),
        })
        .collect();
    let places = match places.split_last() {
        Some((last, [])) => (*last).to_owned(),
        Some((last, rest)) => format!("{} or {last}", rest.join(", ")),
        None => unreachable!(),
    };
    let scope = if is_substrate_attribute(name) {
        " in the standard library"
    } else {
        ""
    };
    format!("`#[{name}]` is allowed on {places}{scope}")
}

#[must_use]
pub fn is_builtin_attribute(name: &str) -> bool {
    legal_positions(name).is_some()
}

/// Whether `name` is legal on an actor `receive fn` according to the parser's
/// closed attribute table.
#[must_use]
pub fn is_valid_receive_attribute(name: &str) -> bool {
    legal_positions(name).is_some_and(|positions| positions.contains(&AttrPosition::ActorReceiveFn))
}

impl Parser<'_> {
    /// Validate literal shapes before positional strings lose their token kind.
    pub(crate) fn validate_attribute_arguments(
        &mut self,
        attr: &Attribute,
        argument_count: usize,
        quoted_arguments: bool,
    ) {
        let (valid, hint) = match attr.name.as_str() {
            "test" | "bench" | "real_time" | "offload" | "nowait" | "confined" | "background"
            | "resource" | "linear" | "opaque" | "open" | "intercept" => {
                (argument_count == 0, "remove the arguments")
            }
            "ignore" | "should_panic" => (
                argument_count <= 1 && quoted_arguments,
                "use no argument or one quoted string, such as (\"reason\")",
            ),
            "export" => (
                argument_count <= 1 && quoted_arguments,
                "use #[export] or a quoted C symbol name",
            ),
            "repr" => (
                matches!(attr.args.as_slice(), [AttributeArg::Positional(name)] if name == "C")
                    && !quoted_arguments,
                "use #[repr(C)]",
            ),
            "timeout" => (
                matches!(attr.args.as_slice(), [AttributeArg::Duration(ns)] if *ns > 0),
                "use one positive duration literal, such as #[timeout(5s)]",
            ),
            _ => return,
        };
        if !valid {
            self.error_at_with_kind_and_hint(
                format!(
                    "invalid arguments for `#[{}]` [E_ATTRIBUTE_ARGUMENT]",
                    attr.name
                ),
                attr.span.clone(),
                hint,
                ParseDiagnosticKind::AttributeArgument,
            );
        }
    }

    /// Validate every attribute in `attrs` against the closed table for
    /// `position`, emitting `E_UNKNOWN_ATTRIBUTE` for any name the table does
    /// not know, or that is not legal in `position`.
    ///
    /// This is the one diagnostic path every attribute-consuming call site
    /// routes through — no call site keeps its own bespoke allowlist.
    pub(crate) fn validate_attributes_for(&mut self, attrs: &[Attribute], position: AttrPosition) {
        let has_test = attrs.iter().any(|a| a.name == "test" || a.name == "bench");
        for attr in attrs {
            if !is_builtin_attribute(&attr.name) {
                if self.expander.is_some()
                    && (!matches!(
                        position,
                        AttrPosition::FreeFn
                            | AttrPosition::ImplMethod
                            | AttrPosition::TraitMethod
                            | AttrPosition::ActorMemberFn
                    ) || attrs.iter().any(|attr| attr.name == "on"))
                {
                    if let [AttributeArg::Tokens(call)] = attr.args.as_slice() {
                        let resolved = self
                            .expander
                            .as_ref()
                            .unwrap()
                            .borrow()
                            .resolve_attribute(call, &self.macro_source);
                        if let Err(message) = resolved {
                            self.attribute_expansion_error(attr, message);
                            continue;
                        }
                    }
                    let hint = if position == AttrPosition::ActorReceiveFn {
                        "; use #[intercept] for receive handlers"
                    } else {
                        ""
                    };
                    self.error_at(format!("E_ATTRIBUTE_MACRO_POSITION: attribute macros require a function body{hint}"), attr.span.clone());
                }
                continue;
            }
            if attr.name == "bench" && attrs.iter().any(|other| other.name == "test") {
                self.error_at_with_kind_and_hint(
                    "a function cannot be both a test and a benchmark [E_ATTRIBUTE_ARGUMENT]"
                        .into(),
                    attr.span.clone(),
                    "keep either #[test] or #[bench]",
                    ParseDiagnosticKind::AttributeArgument,
                );
            }
            let in_table = legal_positions(&attr.name).is_some_and(|p| p.contains(&position));
            let legal = in_table && (!requires_test(&attr.name, position) || has_test);
            if legal && attr.name == "wire" {
                self.validate_wire_arguments(attr, position);
            }
            if legal && attr.name == "serial" {
                match position {
                    AttrPosition::FreeFn if !attr.args.is_empty() => {
                        self.error_at_with_kind_and_hint(
                            "invalid arguments for `#[serial]` [E_ATTRIBUTE_ARGUMENT]".to_string(),
                            attr.span.clone(),
                            "remove the arguments",
                            ParseDiagnosticKind::AttributeArgument,
                        );
                    }
                    AttrPosition::Field => self.validate_serial_field(attr),
                    _ => {}
                }
            }
            if !legal {
                self.reject_attribute_position(attr);
            }
        }
    }

    fn validate_wire_arguments(&mut self, attr: &Attribute, position: AttrPosition) {
        let is_owner = |arg: &AttributeArg| matches!(arg, AttributeArg::KeyValue { key, .. } if key == "owner");
        let (message, hint) = match position {
            AttrPosition::InterfaceDecl => return,
            _ if attr.args.iter().any(is_owner) => (
                "a wire owner belongs on an interface declaration",
                "move the owner to the interface",
            ),
            _ if attr.args.is_empty() => return,
            AttrPosition::ActorReceiveFn => (
                "invalid arguments for `#[wire]` [E_ATTRIBUTE_ARGUMENT]",
                "remove the arguments; #[wire] on a receive fn takes no arguments",
            ),
            _ if matches!(
                attr.args.as_slice(),
                [AttributeArg::KeyValue { key, value }]
                    if key == "version" && value.parse::<u32>().is_ok()
            ) =>
            {
                return
            }
            _ => (
                "invalid arguments for `#[wire]` [E_ATTRIBUTE_ARGUMENT]",
                "use #[wire] or #[wire(version = N)]",
            ),
        };
        self.error_at_with_kind_and_hint(
            message.into(),
            attr.span.clone(),
            hint,
            ParseDiagnosticKind::AttributeArgument,
        );
    }

    fn reject_attribute_position(&mut self, attr: &Attribute) {
        if attr.name == "blocking_on" {
            self.error_at(
                "`#[blocking_on]` requires an extern C function [E_BLOCKING_ON_SIGNATURE]"
                    .to_string(),
                attr.span.clone(),
            );
        } else {
            self.error_at_with_hint(
                format!(
                    "attribute `#[{}]` is not allowed here [E_UNKNOWN_ATTRIBUTE]",
                    attr.name
                ),
                attr.span.clone(),
                position_help(&attr.name),
            );
        }
    }

    // Only suggest built-ins once macro lookup has failed.
    pub(super) fn attribute_expansion_error(&mut self, attr: &Attribute, message: String) {
        if message.starts_with("E_UNKNOWN_ATTRIBUTE:") {
            let candidates = ATTRIBUTES
                .iter()
                .flat_map(|(names, _)| names.iter().copied())
                .filter(|name| !is_substrate_attribute(name));
            let similar = crate::diagnostic::find_similar(&attr.name, candidates);
            let hint = if similar.is_empty() {
                "use a built-in attribute or an attribute macro in scope".to_string()
            } else {
                similar
                    .iter()
                    .map(|name| position_help(name))
                    .collect::<Vec<_>>()
                    .join(". ")
            };
            self.error_at_with_hint(message, attr.span.clone(), hint);
            return;
        }
        self.error_at(message, attr.span.clone());
    }
}

#[cfg(test)]
mod tests {
    use crate::{parse, ParseDiagnosticKind};

    #[test]
    fn open_is_an_argument_free_enum_attribute() {
        for decl in [
            "enum E { A; }",
            "pub indirect enum E { A; }",
            "#[wire] enum E { A @0; }",
        ] {
            let parsed = parse(&format!("#[open] {decl}"));
            assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        }
        for decl in [
            "#[open] type R { x: i64; }",
            "#[open] fn f() {}",
            "#[open(1)] enum E { A; }",
        ] {
            assert!(!parse(decl).errors.is_empty(), "{decl}");
        }
    }

    #[test]
    fn test_attributes_preserve_valid_literal_arguments() {
        for attribute in [
            "#[test]",
            "#[ignore]",
            "#[ignore(\"reason\")]",
            "#[should_panic]",
            "#[should_panic(\"IndexOutOfBounds\")]",
            "#[should_panic(r\"message\")]",
            "#[serial]",
            "#[real_time]",
            "#[timeout(1ns)]",
            "#[timeout(5s)]",
        ] {
            let source = format!("#[test]\n{attribute}\nfn example() {{}}\n");
            let parsed = parse(&source);
            assert!(parsed.errors.is_empty(), "{attribute}: {:?}", parsed.errors);
        }
    }

    #[test]
    fn test_attribute_argument_errors_name_the_attribute_and_repair() {
        for attribute in [
            "#[test(timeout = \"1ms\")]",
            "#[serial(1)]",
            "#[real_time(yes)]",
            "#[ignore(reason)]",
            "#[ignore(1)]",
            "#[ignore(\"a\", \"b\")]",
            "#[should_panic(expected = \"x\")]",
            "#[should_panic(IndexOutOfBounds)]",
            "#[should_panic(\"x\", \"y\")]",
            "#[should_panic(5s)]",
            "#[timeout]",
            "#[timeout(0s)]",
            "#[timeout(\"5s\")]",
            "#[timeout(5)]",
            "#[timeout(1s, 2s)]",
            "#[timeout(value = 5)]",
        ] {
            let source = format!("#[test]\n{attribute}\nfn example() {{}}\n");
            let parsed = parse(&source);
            let error = parsed
                .errors
                .iter()
                .find(|error| error.kind == ParseDiagnosticKind::AttributeArgument)
                .unwrap_or_else(|| panic!("{attribute}: {:?}", parsed.errors));
            assert_eq!(&source[error.span.clone()], attribute);
            assert_eq!(error.kind.as_kind_str(), "E_ATTRIBUTE_ARGUMENT");
            assert!(error.hint.as_ref().is_some_and(|hint| !hint.is_empty()));
        }
        let parsed = parse("#[timeout(1s)] fn ordinary() {}");
        assert!(parsed
            .errors
            .iter()
            .any(|error| error.message.contains("E_UNKNOWN_ATTRIBUTE")));
    }

    #[test]
    fn every_substrate_attribute_is_builtin_and_rejects_dropping_positions() {
        for name in super::SUBSTRATE_ATTRIBUTES {
            assert!(
                super::is_builtin_attribute(name),
                "substrate attribute `{name}` must be in the built-in table"
            );
            assert!(super::is_substrate_attribute(name));
        }
        for source in [
            r#"#[intrinsic("math.sqrt")] type Bad {}"#,
            r#"#[intrinsic("math.sqrt")] trait Bad {}"#,
            "#[runtime_capability(ambient)] type Bad {}",
            "#[runtime_capability(ambient)] trait Bad {}",
            "#[runtime(family = BytesLen)] fn free() {}",
        ] {
            let parsed = parse(source);
            assert!(
                parsed
                    .errors
                    .iter()
                    .any(|error| error.message.contains("E_UNKNOWN_ATTRIBUTE")),
                "expected E_UNKNOWN_ATTRIBUTE for `{source}`, got: {:?}",
                parsed.errors
            );
        }
        assert!(
            !super::is_builtin_attribute("returns_receiver"),
            "retired `#[returns_receiver]` must no longer be a built-in attribute"
        );
        assert!(!super::is_builtin_attribute("deprecated"));
    }

    #[test]
    fn zero_arg_attributes_validate_arguments() {
        for valid in [
            "#[resource] type Handle {}",
            "#[linear] type Ticket {}",
            "#[opaque] type Blob {}",
            "actor Guard { #[intercept] fn around() {} }",
        ] {
            let parsed = parse(valid);
            assert!(parsed.errors.is_empty(), "{valid}: {:?}", parsed.errors);
        }

        for invalid in [
            "#[resource(1)] type Handle {}",
            "#[resource(\"x\")] type Handle {}",
            "#[linear(1)] type Ticket {}",
            "#[linear(mode = strict)] type Ticket {}",
            "#[opaque(1)] type Blob {}",
            "#[opaque(raw)] type Blob {}",
            "actor Guard { #[intercept(1)] fn around() {} }",
            "actor Worker { #[wire(version = 2)] receive fn work() {} }",
            "#[wire(version = 2, min_version = 1)] type Old { x: i64; }",
            "#[wire(version = next)] enum Old { A; }",
        ] {
            let parsed = parse(invalid);
            assert!(
                parsed
                    .errors
                    .iter()
                    .any(|error| error.kind == ParseDiagnosticKind::AttributeArgument),
                "expected E_ATTRIBUTE_ARGUMENT for `{invalid}`, got: {:?}",
                parsed.errors
            );
        }
    }
}
