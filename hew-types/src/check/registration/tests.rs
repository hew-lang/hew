//! Unit tests for `registration`, split out of the source file.
#![allow(
    unused_imports,
    clippy::wildcard_imports,
    clippy::module_inception,
    reason = "re-exported for nested test modules' glob imports"
)]
use super::*;
use hew_parser::ast::Ident;

#[cfg(test)]
mod pre_registered_data_tests {
    use super::*;

    #[test]
    fn embedded_data_satisfies_serializable_bounds_without_member_refresh() {
        let parsed = hew_parser::parse(
            r#"
            fn retain<T: Serializable>(value: T) -> T { value }
            fn main() {
                let info = MachineStepInfo {
                    input: "Tick", rules: [0], disposition: .Taken
                };
                let _retained = retain(info);
            }
            "#,
        );
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let output = Checker::default().check_program(&parsed.program);
        assert!(
            output.errors.is_empty(),
            "ordinary embedded records and unit enums must have data layouts: {:?}",
            output.errors
        );
    }
}

#[cfg(test)]
mod canonical_type_publication_tests {
    use super::*;

    #[test]
    fn canonical_refresh_preserves_dispatched_methods() {
        let mut checker = Checker::default();
        let nominal = checker.test_declaration("greeting.Dog");
        let head = crate::TypeHead::of_declaration(&checker.defs, nominal);
        let method = crate::DefId::for_test("greeting.Dog::name");
        let name = hew_parser::ast::Symbol::intern("name");
        checker.dispatch.insert_generic(
            head,
            crate::check::dispatch_table::MethodOwner::Inherent,
            name,
            method,
        );
        checker.fn_sigs.insert(
            method,
            FnSig {
                return_type: Ty::String,
                ..FnSig::default()
            },
        );
        let source = TypeDef {
            kind: TypeDefKind::Struct,
            name: "Dog".to_string(),
            type_params: Vec::new(),
            bounds: crate::check::ParamBounds::default(),
            fields: HashMap::new(),
            field_order: Vec::new(),
            variants: HashMap::new(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::new(),
            doc_comment: None,
            is_indirect: false,
        };

        checker.register_canonical_type_def("greeting", "Dog", &source);

        assert!(checker.type_def_view().of(head).is_some());
        assert_eq!(
            checker
                .lookup_named_method_sig(head, &[], name.as_str())
                .expect("registered method survives canonical publication")
                .return_type,
            Ty::String
        );
    }
}

#[cfg(test)]
mod node_builtin_catalog_tests {
    use super::*;
    use crate::check::dispatch::CallTarget;

    #[test]
    fn emitted_node_builtins_are_catalogued_for_wasm_rejection() {
        let mut checker = Checker::default();
        checker.register_builtins();

        let mut emitted: Vec<&str> = checker
            .sigs()
            .entries()
            .map(|(key, _)| key)
            .filter(|name| name.starts_with("Node::"))
            .collect();
        emitted.sort_unstable();

        assert_eq!(
            emitted,
            [
                "Node::connect",
                "Node::id",
                "Node::identity_key",
                "Node::lookup",
                "Node::peer",
                "Node::register",
                "Node::shutdown",
                "Node::start",
                "Node::unregister",
            ]
        );

        for name in emitted {
            let CallTarget::Runtime(family) = checker.call_target_for_signature(name) else {
                panic!("registered Node builtin {name:?} must publish its runtime authority");
            };
            assert!(
                family.is_node_builtin(),
                "registered Node builtin {name:?} is not classified for wasm rejection"
            );
        }
        assert_eq!(
            checker.call_target_for_signature("Node::lookup"),
            CallTarget::Runtime(crate::runtime_call::RuntimeCallFamily::NodeLookup),
            "the concrete catalogue identity retains the canonical lookup runtime operation",
        );
    }
}

#[cfg(test)]
mod failure_surface_lockstep_tests {
    use super::FAILURE_HEW;

    /// R4 lockstep (M-5/M-7): the embedded `FAILURE_HEW` must declare the same
    /// type surface as the on-disk `std/failure.hew`, or module-graph and
    /// inline-test checking diverge. Pins the four type names the on-disk file
    /// declares — `CrashInfo`, `CrashAction`, `CrashNotification`, `CrashKind` —
    /// so adding/removing one from either copy without the other fails here.
    #[test]
    fn embedded_failure_surface_declares_full_type_set() {
        let parsed = hew_parser::parse(FAILURE_HEW);
        assert!(
            parsed.errors.is_empty(),
            "embedded FAILURE_HEW must parse cleanly: {:?}",
            parsed.errors
        );
        let declared: std::collections::HashSet<String> = parsed
            .program
            .items
            .iter()
            .filter_map(|(item, _)| match item {
                hew_parser::ast::Item::TypeDecl(decl) => Some(decl.name.to_string()),
                _ => None,
            })
            .collect();
        for expected in ["CrashInfo", "CrashAction", "CrashNotification", "CrashKind"] {
            assert!(
                declared.contains(expected),
                "embedded FAILURE_HEW is missing `{expected}` (drifted from std/failure.hew); \
                 declared: {declared:?}"
            );
        }
    }

    /// M-5: `CrashInfo` carries `kind: CrashKind` AND `message: string` in the
    /// embedded copy (the field-presence half of `wire-contract-test-presence`).
    #[test]
    fn embedded_crash_info_has_kind_and_message_fields() {
        let parsed = hew_parser::parse(FAILURE_HEW);
        let crash_info = parsed
            .program
            .items
            .iter()
            .find_map(|(item, _)| match item {
                hew_parser::ast::Item::TypeDecl(decl) if decl.name.name.as_str() == "CrashInfo" => {
                    Some(decl)
                }
                _ => None,
            })
            .expect("embedded FAILURE_HEW must declare CrashInfo");
        let field_names: Vec<&str> = crash_info
            .body
            .iter()
            .filter_map(|item| match item {
                hew_parser::ast::TypeBodyItem::Field { name, .. } => Some(name.name.as_str()),
                hew_parser::ast::TypeBodyItem::Variant(_) => None,
            })
            .collect();
        assert_eq!(
            field_names,
            vec!["kind", "trap", "message", "site", "trace"],
            "CrashInfo must carry the complete owned failure details"
        );
    }
}
