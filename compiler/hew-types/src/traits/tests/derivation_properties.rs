//! Marker derivation against a table of what each type asks of its parts,
//! settled by plain sweeps, over generated declarations that may be generic
//! and refer to themselves and each other.

use super::*;
use crate::ty::{EffectBody, TraitObjectBound, TypeVar};
use crate::{CallableCapabilities, ParamHead, TypeHead};
use proptest::prelude::*;
use MarkerTrait as M;

const DECLARATIONS: usize = 3;
const MARKERS: [M; 15] = [
    M::Send,
    M::Sync,
    M::Copy,
    M::Clone,
    M::Eq,
    M::PartialOrd,
    M::Ord,
    M::Num,
    M::Hash,
    M::Display,
    M::Debug,
    M::Drop,
    M::Decode,
    M::Encode,
    M::Resource,
];

#[derive(Debug, Clone, PartialEq)]
enum Shape {
    Leaf(usize),
    Of(Container, Vec<Shape>),
    /// A generated declaration and its arguments, which it may take fewer of.
    Declared(usize, Vec<Shape>),
    /// A parameter of the declaration being written.
    Param(usize),
}

#[derive(Debug, Clone, Copy, PartialEq)]
enum Container {
    Tuple,
    Array,
    Slice,
    Range,
    Stream,
    Sink,
    ActorFn,
    Task,
    Vec,
    HashMap,
    HashSet,
    Option,
    Result,
    Rc,
    Weak,
    Closure { clone: bool },
}

#[derive(Debug, Clone, Copy, PartialEq)]
enum Kind {
    Plain,
    Record,
    Resource,
    Linear,
    Without(M),
    Actor,
    Opaque,
    Dropped,
    Foreign,
}

#[derive(Debug, Clone)]
struct Declaration {
    kind: Kind,
    params: usize,
    fields: Vec<Shape>,
}

/// What a type asks for one marker.
enum Ask {
    Is(bool),
    /// Every part has at least one of these.
    Each(&'static [M]),
    /// Some part has it.
    Any(M),
}

/// Types without generated parts, each with the markers it has.
fn leaves() -> Vec<(Ty, Vec<M>)> {
    let but = |without: &[M]| -> Vec<M> {
        let mut markers = MARKERS.to_vec();
        markers.retain(|marker| !without.contains(marker));
        markers
    };
    let hidden = || Box::new(Ty::I32);
    let builtin = |kind| Ty::builtin_named(kind, vec![]);
    let function = |clone, send| Ty::Function {
        capabilities: CallableCapabilities {
            clone,
            send,
            ..CallableCapabilities::default()
        },
        params: vec![],
        ret: hidden(),
    };
    let object = |predicate: Option<crate::Predicate>| Ty::TraitObject {
        traits: std::iter::once(None)
            .chain(predicate.map(Some))
            .map(|predicate| TraitObjectBound {
                // A declared trait may be spelled like a marker.
                trait_name: "Send".to_string(),
                trait_id: predicate.map(crate::DefTable::predicate),
                args: vec![],
                assoc_bindings: vec![],
            })
            .collect(),
    };
    let handle = vec![M::Send, M::Sync, M::Copy, M::Clone, M::Debug];
    let identity = vec![
        M::Send,
        M::Sync,
        M::Copy,
        M::Clone,
        M::Eq,
        M::Hash,
        M::Display,
        M::Debug,
    ];
    vec![
        (Ty::I64, but(&[M::Resource])),
        (Ty::F64, but(&[M::Ord, M::Resource])),
        (Ty::Bool, but(&[M::Num, M::Resource])),
        (builtin(BuiltinType::Instant), but(&[M::Num, M::Resource])),
        (Ty::String, but(&[M::Copy, M::Num, M::Drop, M::Resource])),
        (
            Ty::Bytes,
            vec![
                M::Send,
                M::Sync,
                M::Clone,
                M::Eq,
                M::Hash,
                M::Debug,
                M::Encode,
                M::Decode,
            ],
        ),
        (
            Ty::CancellationToken,
            vec![M::Send, M::Sync, M::Clone, M::Debug, M::Resource],
        ),
        (
            builtin(BuiltinType::StartKeys),
            vec![M::Send, M::Resource, M::Drop],
        ),
        (Ty::actor_for_test("Worker", vec![]), handle.clone()),
        (builtin(BuiltinType::Children), handle),
        (builtin(BuiltinType::NodeId), identity.clone()),
        (builtin(BuiltinType::Location), identity),
        (
            builtin(BuiltinType::DataValue),
            vec![M::Send, M::Sync, M::Clone, M::Drop],
        ),
        (
            Ty::Pointer {
                pointee: hidden(),
                is_mutable: false,
            },
            vec![M::Copy],
        ),
        (Ty::Borrow { pointee: hidden() }, vec![M::Copy]),
        (function(false, false), vec![]),
        (function(true, false), vec![M::Clone]),
        (function(false, true), vec![M::Send]),
        (object(None), vec![]),
        (object(Some(crate::Predicate::Send)), vec![M::Send]),
        (object(Some(crate::Predicate::Clone)), vec![M::Clone]),
        (Ty::Var(TypeVar(0)), vec![]),
        (Ty::user_for_test("Unregistered", vec![]), vec![]),
        // Its bounds in scope, see `bound`.
        (Ty::param(free()), vec![M::Send, M::Clone]),
        (Ty::param(ParamHead::for_test("Unbounded")), vec![]),
    ]
}

fn free() -> ParamHead {
    ParamHead::for_test("Bounded")
}

fn bound(ty: &Ty, marker: M) -> bool {
    *ty == Ty::param(free()) && matches!(marker, M::Send | M::Clone)
}

fn same(marker: M) -> Ask {
    let at = MARKERS.iter().position(|each| *each == marker).unwrap();
    Ask::Each(&MARKERS[at..=at])
}

impl Container {
    fn ask(self, marker: M) -> Ask {
        match (self, marker) {
            (_, M::Num) => Ask::Is(false),
            (Self::Array, M::Eq | M::Ord | M::PartialOrd)
            | (Self::Slice, M::Copy)
            | (Self::Vec | Self::HashMap | Self::HashSet, M::Copy | M::Ord | M::PartialOrd) => {
                Ask::Is(false)
            }
            (Self::Option | Self::Result, M::Resource) => Ask::Any(M::Resource),
            (
                Self::Tuple
                | Self::Array
                | Self::Slice
                | Self::Vec
                | Self::HashMap
                | Self::HashSet
                | Self::Option
                | Self::Result,
                _,
            )
            | (Self::Range, M::Send | M::Sync | M::Copy | M::Clone)
            | (Self::Closure { .. }, M::Send | M::Sync) => same(marker),
            (Self::Closure { clone: true }, M::Clone) => Ask::Each(&[M::Copy, M::Clone]),
            // What travels through a handle crosses to another actor.
            (Self::Stream | Self::Sink | Self::ActorFn | Self::Task, M::Send | M::Sync) => {
                Ask::Each(&[M::Send])
            }
            (Self::Stream | Self::Sink, M::Resource | M::Debug)
            | (Self::Sink | Self::Rc | Self::Weak, M::Clone)
            | (Self::ActorFn, M::Resource)
            | (Self::Rc | Self::Weak, M::Drop) => Ask::Is(true),
            _ => Ask::Is(false),
        }
    }

    fn arity(self) -> std::ops::Range<usize> {
        match self {
            Self::Tuple | Self::Closure { .. } => 0..4,
            Self::ActorFn | Self::HashMap | Self::Result => 2..3,
            _ => 1..2,
        }
    }

    fn ty(self, mut parts: Vec<Ty>) -> Ty {
        let kind = match self {
            Self::Tuple => return Ty::Tuple(parts),
            Self::Array => return Ty::Array(Box::new(parts.remove(0)), 2),
            Self::Slice => return Ty::Slice(Box::new(parts.remove(0))),
            Self::Task => return Ty::Task(Box::new(parts.remove(0))),
            Self::Closure { clone } => {
                return Ty::Closure {
                    capabilities: CallableCapabilities {
                        clone,
                        ..CallableCapabilities::default()
                    },
                    params: vec![],
                    ret: Box::new(Ty::rc(Ty::I32)),
                    captures: parts,
                    identity: EffectBody::Closure(crate::check::SpanKey::default()),
                }
            }
            Self::Range => BuiltinType::Range,
            Self::Stream => BuiltinType::Stream,
            Self::Sink => BuiltinType::Sink,
            Self::ActorFn => BuiltinType::ActorFn,
            Self::Vec => BuiltinType::Vec,
            Self::HashMap => BuiltinType::HashMap,
            Self::HashSet => BuiltinType::HashSet,
            Self::Option => BuiltinType::Option,
            Self::Result => BuiltinType::Result,
            Self::Rc => BuiltinType::Rc,
            Self::Weak => BuiltinType::Weak,
        };
        Ty::builtin_named(kind, parts)
    }
}

impl Kind {
    /// The parts are the fields and the arguments.
    fn ask(self, marker: M, spawn: bool) -> Ask {
        let shared = matches!(marker, M::Send | M::Sync | M::Clone | M::Debug);
        match self {
            _ if marker == M::Num => Ask::Is(false),
            Self::Resource | Self::Linear if marker == M::Copy => Ask::Is(false),
            Self::Without(denied) if marker == denied => Ask::Is(false),
            Self::Record if marker == M::Resource => Ask::Is(false),
            Self::Actor if matches!(marker, M::Send | M::Sync) => Ask::Is(true),
            // A program's own foreign handle only moves into an actor that starts.
            Self::Foreign if matches!(marker, M::Send | M::Sync | M::Copy | M::Clone) => {
                Ask::Is(spawn && marker == M::Send)
            }
            Self::Opaque => Ask::Is(shared || marker == M::Copy),
            Self::Dropped => Ask::Is(shared || marker == M::Drop),
            _ => same(marker),
        }
    }
}

fn head(declaration: usize) -> TypeHead {
    let name = format!("Declared{declaration}");
    Ty::user_for_test(&name, vec![]).head().unwrap()
}

fn parameter(index: usize) -> ParamHead {
    ParamHead::for_test(["First", "Second"][index])
}

struct Model {
    leaves: Vec<(Ty, Vec<M>)>,
    declarations: Vec<Declaration>,
}

impl Model {
    fn ty(&self, shape: &Shape) -> Ty {
        let all = |shapes: &[Shape]| shapes.iter().map(|shape| self.ty(shape)).collect();
        match shape {
            Shape::Leaf(leaf) => self.leaves[*leaf].0.clone(),
            Shape::Of(container, parts) => container.ty(all(parts)),
            Shape::Declared(at, args) => {
                Ty::named_head(head(*at), all(&args[..self.declarations[*at].params]))
            }
            Shape::Param(index) => Ty::param(parameter(*index)),
        }
    }

    fn registry(&self) -> TraitRegistry {
        let mut registry = TraitRegistry::new();
        for (at, declaration) in self.declarations.iter().enumerate() {
            let head = head(at);
            let nominal = head.nominal().unwrap();
            registry.register_type_params(head, (0..declaration.params).map(parameter).collect());
            let fields = declaration.fields.iter().map(|field| self.ty(field));
            registry.register_type(head, fields.collect());
            match declaration.kind {
                Kind::Plain => {}
                Kind::Record => registry.register_record_type(head),
                Kind::Resource => registry.register_resource_type(nominal),
                Kind::Linear => registry.register_linear_type(nominal),
                Kind::Without(marker) => registry.register_negative_impl(head, marker),
                Kind::Actor => registry.register_actor(head),
                Kind::Opaque => registry.register_handle_type(head),
                Kind::Dropped => registry.register_drop_type(head),
                Kind::Foreign => {
                    registry.user_handles.insert(nominal);
                }
            }
        }
        registry
    }

    /// What `shape` asks for `marker`: one part of every group must have its
    /// marker, so an empty group refuses.
    fn asks(&self, shape: &Shape, marker: M, spawn: bool) -> Vec<Vec<(Shape, M)>> {
        let (ask, parts) = match shape {
            Shape::Leaf(leaf) => (Ask::Is(self.leaves[*leaf].1.contains(&marker)), vec![]),
            Shape::Of(container, parts) => (container.ask(marker), parts.clone()),
            Shape::Declared(at, args) => {
                let declaration = &self.declarations[*at];
                let args = &args[..declaration.params];
                let fields = declaration.fields.iter().map(|field| put(field, args));
                let parts = fields.chain(args.iter().cloned()).collect();
                (declaration.kind.ask(marker, spawn), parts)
            }
            Shape::Param(_) => unreachable!("every use of a declaration has arguments"),
        };
        match ask {
            Ask::Is(true) => vec![],
            Ask::Is(false) => vec![vec![]],
            Ask::Any(marker) => vec![parts.into_iter().map(|part| (part, marker)).collect()],
            Ask::Each(markers) => parts
                .into_iter()
                .map(|part| markers.iter().map(|each| (part.clone(), *each)).collect())
                .collect(),
        }
    }

    /// Every question starts as granted. Sweep over them until no more fall.
    fn holds(&self, root: &Shape, marker: M, spawn: bool) -> bool {
        let mut questions = vec![(root.clone(), marker)];
        let mut asks: Vec<Vec<Vec<usize>>> = Vec::new();
        while let Some((shape, marker)) = questions.get(asks.len()).cloned() {
            let groups = self.asks(&shape, marker, spawn).into_iter().map(|group| {
                let numbered = group.into_iter().map(|question| {
                    let known = questions.iter().position(|known| *known == question);
                    known.unwrap_or_else(|| {
                        questions.push(question);
                        questions.len() - 1
                    })
                });
                numbered.collect()
            });
            let groups = groups.collect();
            asks.push(groups);
        }
        let mut granted = vec![true; asks.len()];
        loop {
            let before = granted.clone();
            for (at, groups) in asks.iter().enumerate() {
                granted[at] = groups
                    .iter()
                    .all(|group| group.iter().any(|&part| granted[part]));
            }
            if granted == before {
                return granted[0];
            }
        }
    }
}

/// `shape` with the arguments of a use in place of the parameters, and an
/// integer in place of any parameter past them.
fn put(shape: &Shape, args: &[Shape]) -> Shape {
    let all = |shapes: &[Shape]| shapes.iter().map(|shape| put(shape, args)).collect();
    match shape {
        Shape::Leaf(_) => shape.clone(),
        Shape::Of(container, parts) => Shape::Of(*container, all(parts)),
        Shape::Declared(at, parts) => Shape::Declared(*at, all(parts)),
        Shape::Param(index) => args.get(*index).cloned().unwrap_or(Shape::Leaf(0)),
    }
}

fn containers() -> impl Strategy<Value = Container> {
    use Container as C;
    prop::sample::select(vec![
        C::Tuple,
        C::Array,
        C::Slice,
        C::Range,
        C::Stream,
        C::Sink,
        C::ActorFn,
        C::Task,
        C::Vec,
        C::HashMap,
        C::HashSet,
        C::Option,
        C::Result,
        C::Rc,
        C::Weak,
        C::Closure { clone: true },
        C::Closure { clone: false },
    ])
}

fn leaf() -> impl Strategy<Value = Shape> + Clone {
    // Most leaves have most markers, so that most answers hang on one part.
    prop_oneof![
        3 => (0..5_usize).prop_map(Shape::Leaf),
        1 => (0..leaves().len()).prop_map(Shape::Leaf),
    ]
}

fn contained(inner: impl Strategy<Value = Shape> + Clone + 'static) -> BoxedStrategy<Shape> {
    containers()
        .prop_flat_map(move |container| {
            prop::collection::vec(inner.clone(), container.arity())
                .prop_map(move |parts| Shape::Of(container, parts))
        })
        .boxed()
}

/// A field's use of a declaration takes parameters as they are: wrapping one
/// can grow at each step, which is refused and which the model can't follow.
fn field() -> impl Strategy<Value = Shape> {
    let atom = || prop_oneof![leaf(), (0..2_usize).prop_map(Shape::Param)];
    let arg = prop_oneof![2 => atom(), 1 => contained(leaf())];
    let used = (0..DECLARATIONS, prop::collection::vec(arg, 2))
        .prop_map(|(at, args)| Shape::Declared(at, args));
    prop_oneof![atom(), used].prop_recursive(2, 6, 3, contained)
}

fn declaration() -> impl Strategy<Value = Declaration> {
    let kind = prop_oneof![
        3 => Just(Kind::Plain),
        3 => Just(Kind::Record),
        4 => prop_oneof![
            Just(Kind::Resource),
            Just(Kind::Linear),
            prop::sample::select(MARKERS.to_vec()).prop_map(Kind::Without),
            Just(Kind::Actor),
            Just(Kind::Opaque),
            Just(Kind::Dropped),
            Just(Kind::Foreign),
        ],
    ];
    (kind, 0..=2_usize, prop::collection::vec(field(), 0..4)).prop_map(|(kind, params, fields)| {
        let own: Vec<_> = (0..params).map(Shape::Param).collect();
        Declaration {
            kind,
            params,
            fields: fields.iter().map(|field| put(field, &own)).collect(),
        }
    })
}

fn root() -> impl Strategy<Value = Shape> {
    leaf().prop_recursive(3, 12, 3, |inner| {
        let args = prop::collection::vec(inner.clone(), 2);
        prop_oneof![
            2 => (0..DECLARATIONS, args).prop_map(|(at, args)| Shape::Declared(at, args)),
            1 => contained(inner),
        ]
    })
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(1000))]

    #[test]
    fn a_type_has_the_markers_that_its_parts_allow(
        declarations in prop::collection::vec(declaration(), DECLARATIONS),
        root in root(),
    ) {
        let model = Model { leaves: leaves(), declarations };
        let registry = model.registry();
        let ty = model.ty(&root);
        for marker in MARKERS {
            prop_assert_eq!(
                registry.implements_marker_with_bounds(&ty, marker, &bound),
                model.holds(&root, marker, false),
                "{} for {:?}", marker, ty
            );
        }
        prop_assert_eq!(
            registry.spawn_transfer(&ty, &bound),
            model.holds(&root, M::Send, true),
            "a start with {:?}", ty
        );
    }
}
