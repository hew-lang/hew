use hew_types::{
    module_registry::ModuleRegistry, BuiltinType, Checker, CloneKind, ResolvedTy, TypeFactContext,
    TypeFactService, TypeHead,
};

fn facts(source: &str) -> TypeFactService {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
    let output = checker.check_program(&parsed.program);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    TypeFactService::new(output.type_fact_context, output.type_facts)
}

fn checked_nominal(service: &TypeFactService, name: &str) -> hew_types::NominalId {
    service
        .context()
        .declarations()
        .keys()
        .copied()
        .find(|id| service.defs().path(id.declaration()) == name)
        .unwrap_or_else(|| panic!("missing checked declaration {name}"))
}

fn root_type(service: &TypeFactService, name: &str, args: Vec<ResolvedTy>) -> ResolvedTy {
    let nominal = checked_nominal(service, name);
    ResolvedTy::named_head(TypeHead::of_declaration(service.defs(), nominal), args)
}

#[test]
fn same_spelling_user_record_does_not_select_the_builtin_cursor() {
    let service = facts(
        "type VecIter<T> {\n    tail: T;\n    head: i64;\n}\n\nfn main() -> i64 {\n    0\n}\n",
    );
    let user = root_type(&service, "VecIter", vec![ResolvedTy::String]);
    let builtin = ResolvedTy::named_builtin(BuiltinType::VecIter, vec![ResolvedTy::String]);
    let (user_instance, fields) = service.record_fields(&user).unwrap();
    let (builtin_instance, _) = service.record_fields(&builtin).unwrap();
    assert_ne!(user_instance, builtin_instance);
    assert_eq!(
        fields,
        vec![
            ("tail".into(), ResolvedTy::String),
            ("head".into(), ResolvedTy::I64)
        ]
    );
    let range = ResolvedTy::named_builtin(BuiltinType::Range, vec![ResolvedTy::I64]);
    let (range_instance, range_fields) = service.record_fields(&range).unwrap();
    assert_eq!(range_instance, None);
    assert_eq!(range_fields.len(), 7);
}

#[test]
fn record_contract_requires_a_declaration_and_exact_arity() {
    let cursor = ResolvedTy::named_builtin(BuiltinType::VecIter, vec![ResolvedTy::I64]);
    let empty = TypeFactService::new(
        TypeFactContext::default(),
        std::collections::BTreeMap::default(),
    );
    assert!(empty.record_fields(&cursor).is_err());
    let service = facts("enum Item {\n    Empty;\n}\n\n#[opaque]\ntype Handle {\n}\n\nfn main() -> i64 {\n    0\n}\n");
    let mut missing_defs = service.defs().clone();
    let missing = missing_defs.mint_nominal_for_test("Missing");
    for ty in [
        ResolvedTy::named_builtin(BuiltinType::VecIter, vec![]),
        ResolvedTy::named_user(hew_types::NominalHead::new(missing, "Missing"), vec![]),
        root_type(&service, "Item", vec![]),
        ResolvedTy::named_opaque(
            hew_types::NominalHead::new(checked_nominal(&service, "Handle"), "Handle"),
            vec![],
        ),
    ] {
        assert!(service.record_fields(&ty).is_err(), "{ty:?}");
    }
}

#[test]
fn record_marker_belongs_to_the_container_declaration() {
    use hew_types::DeclarationMarker;
    let mut service = facts(
        "#[resource]\ntype Handle {\n    id: i64;\n}\n\nimpl Handle {\n    fn close(consume self) {}\n}\n\ntype Wrapper<T> {\n    value: T;\n}\n\nfn main() -> i64 {\n    0\n}\n",
    );
    let handle = root_type(&service, "Handle", vec![]);
    let wrapper = root_type(&service, "Wrapper", vec![handle.clone()]);
    assert_eq!(service.require(&handle).unwrap().clone, CloneKind::None);
    assert_eq!(service.require(&wrapper).unwrap().clone, CloneKind::None);
    assert_eq!(
        service.declaration_marker(&handle).unwrap(),
        DeclarationMarker::Resource
    );
    assert_eq!(
        service.declaration_marker(&wrapper).unwrap(),
        DeclarationMarker::None
    );
    assert!(service
        .declaration_marker(&root_type(&service, "Wrapper", vec![]))
        .is_err());
    let mut missing_defs = service.defs().clone();
    let missing = missing_defs.mint_nominal_for_test("Missing");
    assert!(service
        .declaration_marker(&ResolvedTy::named_user(
            hew_types::NominalHead::new(missing, "Missing"),
            vec![]
        ))
        .is_err());
}

#[test]
fn value_capabilities_preserve_selected_methods_and_derived_defaults() {
    use hew_types::{
        ValueCapability::{Eq, Hash},
        ValueMethodPlan::{Derived, User},
    };
    let mut service = facts(
        r"type Key {
    id: i64;
}

impl Hash for Key {
    fn hash(self) -> i64 {
        self.id % 10
    }
}

impl Eq for Key {
    fn eq(self, other: Key) -> bool {
        self.id % 10 == other.id % 10
    }
}

type Plain {
    id: i64;
}

type HashOnly {
    id: i64;
}

impl Hash for HashOnly {
    fn hash(self) -> i64 {
        0
    }
}

fn main() -> i64 {
    0
}
",
    );
    let key = root_type(&service, "Key", vec![]);
    let mut methods = Vec::new();
    for capability in [Hash, Eq] {
        let selection: hew_types::ValueMethodSelection =
            service.capability_plan(&key, capability).unwrap().unwrap();
        assert_eq!(selection.ty(), &key);
        assert_eq!(selection.capability(), capability);
        let User { method, type_args } = selection.plan() else {
            panic!("user override must be selected");
        };
        assert!(type_args.is_empty());
        methods.push(*method);
        let plain = root_type(&service, "Plain", vec![]);
        let derived = service
            .capability_plan(&plain, capability)
            .unwrap()
            .unwrap();
        assert_eq!(derived.ty(), &plain);
        assert_eq!(derived.capability(), capability);
        assert_eq!(derived.plan(), &Derived);
    }
    assert_ne!(methods[0], methods[1]);
    assert!(service.require(&key).unwrap().hash);
    assert!(service.require(&key).unwrap().eq);
    let hash_only = root_type(&service, "HashOnly", vec![]);
    assert!(matches!(
        service
            .capability_plan(&hash_only, Hash)
            .unwrap()
            .map(|selection| selection.plan().clone()),
        Some(User { .. })
    ));
    assert_eq!(
        service
            .capability_plan(&hash_only, Eq)
            .unwrap()
            .map(|selection| selection.plan().clone()),
        Some(Derived)
    );
}

#[test]
fn value_capabilities_infer_binders_for_disjoint_generic_and_concrete_impls() {
    use hew_types::{ValueCapability::Hash, ValueMethodPlan::User};
    let mut service = facts(
        r"type Key<A, B> {
    first: A;
    second: B;
}

impl<X, Y> Hash for Key<Vec<Y>, X> {
    fn hash(self) -> i64 {
        1
    }
}

impl Hash for Key<i64, string> {
    fn hash(self) -> i64 {
        2
    }
}

fn main() -> i64 {
    0
}
",
    );
    let generic = root_type(
        &service,
        "Key",
        vec![
            ResolvedTy::named_builtin(BuiltinType::Vec, vec![ResolvedTy::Bool]),
            ResolvedTy::I64,
        ],
    );
    let exact = root_type(&service, "Key", vec![ResolvedTy::I64, ResolvedTy::String]);
    let Some(User {
        method: generic_method,
        type_args,
    }) = service
        .capability_plan(&generic, Hash)
        .unwrap()
        .map(|selection| {
            assert_eq!(selection.ty(), &generic);
            assert_eq!(selection.capability(), Hash);
            selection.plan().clone()
        })
    else {
        panic!("generic impl");
    };
    assert_eq!(type_args, vec![ResolvedTy::I64, ResolvedTy::Bool]);
    let Some(User {
        method: exact_method,
        type_args,
    }) = service
        .capability_plan(&exact, Hash)
        .unwrap()
        .map(|selection| {
            assert_eq!(selection.ty(), &exact);
            assert_eq!(selection.capability(), Hash);
            selection.plan().clone()
        })
    else {
        panic!("concrete impl");
    };
    assert!(type_args.is_empty());
    assert_ne!(generic_method, exact_method);
}

#[test]
fn value_capabilities_refuse_unsupported_and_abstract_receivers() {
    use hew_types::{
        ValueCapability::{Eq, Hash},
        ValueMethodPlan::Derived,
    };
    let mut service = facts("type Vec {\n    id: i64;\n}\n\nenum Choice {\n    Empty;\n}\n\nfn main() -> i64 {\n    0\n}\n");
    let user = root_type(&service, "Vec", vec![]);
    assert_eq!(
        service
            .capability_plan(&user, Hash)
            .unwrap()
            .map(|selection| selection.plan().clone()),
        Some(Derived)
    );
    for ty in [
        ResolvedTy::Tuple(vec![ResolvedTy::I64]),
        ResolvedTy::named_builtin(BuiltinType::Vec, vec![ResolvedTy::I64]),
    ] {
        assert_eq!(
            service
                .capability_plan(&ty, Hash)
                .unwrap()
                .map(|selection| selection.plan().clone()),
            Some(Derived),
            "{ty:?}"
        );
        assert!(service.require(&ty).unwrap().hash);
    }
    let choice = root_type(&service, "Choice", vec![]);
    assert_eq!(
        service
            .capability_plan(&choice, Hash)
            .unwrap()
            .map(|selection| selection.plan().clone()),
        Some(Derived)
    );
    assert!(service.require(&choice).unwrap().hash);
    let mut foreign_defs = service.defs().clone();
    let foreign = foreign_defs.mint_nominal_for_test("elsewhere.Vec");
    for capability in [Hash, Eq] {
        assert!(service
            .capability_plan(
                &ResolvedTy::TypeParam {
                    name: hew_types::ParamHead::for_test("T")
                },
                capability
            )
            .is_err());
        assert!(service
            .capability_plan(
                &ResolvedTy::named_user(
                    hew_types::NominalHead::new(foreign, "elsewhere.Vec"),
                    vec![]
                ),
                capability
            )
            .is_err());
    }
}

#[test]
fn value_capabilities_refuse_unresolved_method_binders_independently() {
    use hew_types::{
        ClassError,
        ValueCapability::{Eq, Hash},
        ValueMethodPlan::Derived,
    };
    let mut service = facts(
        r"type Key {
    value: i64;
}

impl Hash for Key {
    fn hash<T>(self) -> i64 {
        1
    }
}

fn main() -> i64 {
    0
}
",
    );
    let key = root_type(&service, "Key", vec![]);
    assert!(matches!(
        service.capability_plan(&key, Hash),
        Err(ClassError::TypeParam { param }) if param.spelling.as_str() == "T"
    ));
    assert_eq!(
        service
            .capability_plan(&key, Eq)
            .unwrap()
            .map(|selection| selection.plan().clone()),
        Some(Derived)
    );
    assert!(service.require(&key).is_err());
    let abstract_fn = ResolvedTy::Function {
        capabilities: hew_parser::ast::CallableCapabilities::default(),
        params: vec![hew_types::CallableParameter::borrowed(
            ResolvedTy::TypeParam {
                name: hew_types::ParamHead::for_test("U"),
            },
        )],
        ret: Box::new(ResolvedTy::Unit),
    };
    assert!(matches!(
        service.capability_plan(&abstract_fn, Eq),
        Err(ClassError::TypeParam { param }) if param.spelling.as_str() == "U"
    ));
}

#[test]
fn value_capabilities_derive_substituted_records_without_authorizing_opaque_hashing() {
    use hew_types::{ValueCapability::Hash, ValueMethodPlan::Derived};
    let mut service = facts(
        r"type Key<T> {
    value: T;
}

#[opaque]
type Handle {
}

fn main() -> i64 {
    0
}
",
    );
    let key = root_type(&service, "Key", vec![ResolvedTy::I64]);
    assert_eq!(
        service
            .capability_plan(&key, Hash)
            .unwrap()
            .map(|selection| selection.plan().clone()),
        Some(Derived)
    );
    assert!(service.require(&key).unwrap().hash);
    let opaque = ResolvedTy::named_opaque(
        hew_types::NominalHead::new(checked_nominal(&service, "Handle"), "Handle"),
        vec![],
    );
    assert_eq!(service.capability_plan(&opaque, Hash).unwrap(), None);
    assert!(!service.require(&opaque).unwrap().hash);
}

#[test]
fn value_capabilities_keep_trait_identity_when_a_lookalike_method_is_registered_later() {
    use hew_types::{ValueCapability::Hash, ValueMethodPlan::User};
    let parsed = hew_parser::parse(
        r"type Key {
    id: i64;
}

impl Hash for Key {
    fn hash(self) -> i64 {
        1
    }
}

trait Other {
    fn hash(self) -> i64;
}

impl Other for Key {
    fn hash(self) -> i64 {
        2
    }
}

fn main() -> i64 {
    0
}
",
    );
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let output = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let selected = output
        .defs
        .lookup_path("Key::<impl Hash for Key>::hash")
        .unwrap();
    let lookalike = output
        .defs
        .lookup_path("Key::<impl Other for Key>::hash")
        .unwrap();
    assert_ne!(selected, lookalike);
    let mut service = TypeFactService::new(output.type_fact_context, output.type_facts);
    assert_eq!(
        service
            .capability_plan(&root_type(&service, "Key", vec![]), Hash)
            .unwrap()
            .map(|selection| selection.plan().clone()),
        Some(User {
            method: selected,
            type_args: vec![]
        })
    );
}

#[test]
fn value_capabilities_substitute_nested_impl_patterns_and_derive_for_a_nonmatching_receiver() {
    use hew_types::{ValueCapability::Hash, ValueMethodPlan::User};
    let mut service = facts(
        r"type Key<T> {
    value: T;
}

impl<T> Hash for Key<Vec<T>> {
    fn hash(self) -> i64 {
        1
    }
}

fn main() -> i64 {
    0
}
",
    );
    let nested = root_type(
        &service,
        "Key",
        vec![ResolvedTy::named_builtin(
            BuiltinType::Vec,
            vec![ResolvedTy::I64],
        )],
    );
    let Some(User { type_args, .. }) = service
        .capability_plan(&nested, Hash)
        .unwrap()
        .map(|selection| selection.plan().clone())
    else {
        panic!("nested binder")
    };
    assert_eq!(type_args, vec![ResolvedTy::I64]);
    let nonmatching = root_type(&service, "Key", vec![ResolvedTy::I64]);
    let selected = service
        .capability_plan(&nonmatching, Hash)
        .unwrap()
        .unwrap();
    assert_eq!(selected.plan(), &hew_types::ValueMethodPlan::Derived);
}

#[test]
#[allow(
    clippy::too_many_lines,
    reason = "one selected member capability fixture"
)]
fn derived_value_capabilities_compose_selected_member_methods_independently() {
    use hew_types::{
        ValueCapability::{Eq, Hash},
        ValueMethodPlan::{Derived, User},
    };
    let mut service = facts(
        r"type Leaf {
    callback: fn() -> i64;
}

impl Eq for Leaf {
    fn eq(self, other: Leaf) -> bool {
        true
    }
}

impl Hash for Leaf {
    fn hash(self) -> i64 {
        1
    }
}

type EqLeaf {
    callback: fn() -> i64;
}

impl Eq for EqLeaf {
    fn eq(self, other: EqLeaf) -> bool {
        true
    }
}

type Wrapper<T> {
    value: T;
}

enum Choice {
    SomeLeaf(Leaf);
    Empty;
}

type Unsupported {
    callback: fn() -> i64;
}

fn main() -> i64 {
    0
}
",
    );
    let leaf = root_type(&service, "Leaf", vec![]);
    for capability in [Hash, Eq] {
        assert!(matches!(
            service
                .capability_plan(&leaf, capability)
                .unwrap()
                .map(|selection| selection.plan().clone()),
            Some(User { .. })
        ));
        let wrapper = root_type(&service, "Wrapper", vec![leaf.clone()]);
        assert_eq!(
            service
                .capability_plan(&wrapper, capability)
                .unwrap()
                .map(|selection| selection.plan().clone()),
            Some(Derived)
        );
        let row = service.require(&wrapper).unwrap();
        assert!(row.hash && row.eq);
        assert_eq!(
            service
                .capability_plan(&root_type(&service, "Unsupported", vec![]), capability)
                .unwrap(),
            None
        );
    }
    let eq_only = root_type(
        &service,
        "Wrapper",
        vec![root_type(&service, "EqLeaf", vec![])],
    );
    assert_eq!(
        service
            .capability_plan(&eq_only, Eq)
            .unwrap()
            .map(|selection| selection.plan().clone()),
        Some(Derived)
    );
    assert_eq!(service.capability_plan(&eq_only, Hash).unwrap(), None);
    let row = service.require(&eq_only).unwrap();
    assert!(row.eq && !row.hash);
    for container in [
        ResolvedTy::Tuple(vec![leaf.clone()]),
        ResolvedTy::named_builtin(BuiltinType::Vec, vec![leaf]),
        root_type(&service, "Choice", vec![]),
    ] {
        assert_eq!(
            service
                .capability_plan(&container, Eq)
                .unwrap()
                .map(|selection| selection.plan().clone()),
            Some(Derived)
        );
        assert_eq!(
            service
                .capability_plan(&container, Hash)
                .unwrap()
                .map(|selection| selection.plan().clone()),
            Some(Derived)
        );
    }
}

#[test]
fn selected_value_methods_require_impl_and_method_where_obligations() {
    use hew_types::{
        ValueCapability::{Eq, Hash},
        ValueMethodPlan::User,
    };
    let mut service = facts(
        r"type Inline<T> {
    value: T;
}

impl<T: Hash> Hash for Inline<T> {
    fn hash(self) -> i64 {
        1
    }
}

type Where<T> {
    value: T;
}

impl<T> Hash for Where<T> where T: Hash {
    fn hash(self) -> i64 {
        1
    }
}

type Method<T> {
    value: T;
}

impl<T> Eq for Method<T> {
    fn eq(self, other: Method<T>) -> bool where T: Hash {
        true
    }
}

type Custom<T> {
    value: T;
}

trait Other {
}

impl Other for i64 {
}

impl<T: Other> Hash for Custom<T> {
    fn hash(self) -> i64 {
        1
    }
}

fn main() -> i64 {
    0
}
",
    );
    let non_hash = ResolvedTy::Function {
        capabilities: hew_parser::ast::CallableCapabilities::default(),
        params: vec![],
        ret: Box::new(ResolvedTy::I64),
    };
    for (name, capability) in [("Inline", Hash), ("Where", Hash), ("Method", Eq)] {
        let good = root_type(&service, name, vec![ResolvedTy::I64]);
        let bad = root_type(&service, name, vec![non_hash.clone()]);
        assert!(matches!(
            service
                .capability_plan(&good, capability)
                .unwrap()
                .map(|selection| selection.plan().clone()),
            Some(User { .. })
        ));
        assert!(service.capability_plan(&bad, capability).is_err());
        assert!(service.require(&bad).is_err());
    }
    let custom = root_type(&service, "Custom", vec![ResolvedTy::I64]);
    let selected = service.capability_plan(&custom, Hash).unwrap().unwrap();
    assert!(matches!(selected.plan(), User { type_args, .. } if type_args == &[ResolvedTy::I64]));
}

#[test]
fn enums_derive_or_select_hash_unless_indirect() {
    use hew_types::ValueCapability::Hash;
    use hew_types::ValueMethodPlan::{Derived, User};
    let mut service = facts(
        r"enum Choice {
    Empty;
}

impl Hash for Choice {
    fn hash(self) -> i64 {
        1
    }
}

enum Shape {
    Point;
    Circle(f64);
    Named(Option<string>);
}

enum Holder {
    Callback(fn() -> i64);
}

indirect enum Tree {
    Leaf;
    Node(Tree, Tree);
}

impl Hash for Tree {
    fn hash(self) -> i64 {
        1
    }
}

fn main() -> i64 {
    0
}
",
    );
    let plan = |service: &mut TypeFactService, name: &str| {
        let ty = root_type(service, name, vec![]);
        service
            .capability_plan(&ty, Hash)
            .unwrap()
            .map(|selection| selection.plan().clone())
    };
    assert!(matches!(plan(&mut service, "Choice"), Some(User { .. })));
    assert_eq!(plan(&mut service, "Shape"), Some(Derived));
    assert_eq!(plan(&mut service, "Holder"), None);
    assert_eq!(plan(&mut service, "Tree"), None);
    for (name, hash) in [
        ("Choice", true),
        ("Shape", true),
        ("Holder", false),
        ("Tree", false),
    ] {
        let ty = root_type(&service, name, vec![]);
        assert_eq!(service.require(&ty).unwrap().hash, hash, "{name}");
    }
}

#[test]
fn concrete_comparisons_and_capability_queries_select_the_same_eq_impl() {
    use hew_types::{UserComparisonDispatch, ValueCapability::Eq, ValueMethodPlan::User};
    let parsed = hew_parser::parse(
        r"type Key<T> {
    value: T;
}

impl Eq for Key<i64> {
    fn eq(self, other: Key<i64>) -> bool {
        false
    }
}

fn same(a: Key<i64>, b: Key<i64>) -> bool {
    a == b
}
",
    );
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let output = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let selected = output
        .defs
        .lookup_path("Key::<impl Eq for Key<i64>>::eq")
        .unwrap();
    assert!(output.user_comparison_dispatch.values().any(
        |dispatch| matches!(dispatch, UserComparisonDispatch::Eq { method } if *method == selected)
    ));
    let mut service = TypeFactService::new(output.type_fact_context, output.type_facts);
    assert_eq!(
        service
            .capability_plan(&root_type(&service, "Key", vec![ResolvedTy::I64]), Eq)
            .unwrap()
            .map(|selection| selection.plan().clone()),
        Some(User {
            method: selected,
            type_args: vec![]
        })
    );
}

#[test]
fn shared_capability_members_preserve_selected_generic_method_evidence() {
    let mut service = facts(
        r"type Key<T> { value: T; }
impl<T> Hash for Key<T> { fn hash(self) -> i64 { 1 } }
type Pair { first: Key<i64>; again: Key<i64>; other: Key<string>; }
fn main() {}",
    );
    let pair = root_type(&service, "Pair", vec![]);
    let selection = service
        .capability_plan(&pair, hew_types::ValueCapability::Hash)
        .unwrap()
        .unwrap();
    assert_eq!(selection.plan(), &hew_types::ValueMethodPlan::Derived);
    let calls = selection.calls();
    assert_eq!(
        calls.len(),
        2,
        "shared members select each method instance once"
    );
    assert_eq!(calls[0].0, calls[1].0);
    let arguments: std::collections::BTreeSet<_> =
        calls.iter().map(|(_, args)| args.clone()).collect();
    assert_eq!(
        arguments,
        std::collections::BTreeSet::from([vec![ResolvedTy::I64], vec![ResolvedTy::String]])
    );
}
