//! Compiler-provided signatures for checking, documentation and editor queries.
//! A concrete receiver substitutes its own arguments. Documentation supplies
//! the same builtin binders the type checker uses for generic declarations.

use super::{
    desc, int_method_width, ArgTemplate, Checker, CollectionKind, CollectionMethodDesc,
    CollectionTyCx, FloatMethodOp, FnSig, IntArithKind, IntBitOp, RetTemplate, Ty,
};
use crate::check::RcIntrinsicOp;
use crate::range_value::RangeAdapter;
use crate::runtime_call::MathIntrinsic;
use crate::{BuiltinType, CallableParameter, RuntimeCallFamily, TypeHead};

type CollectionEntry = (&'static str, CollectionMethodDesc, &'static str);

use ArgTemplate::{Elem, Key, Value};
use RetTemplate::{
    Bool, OptionalValue, SelfTy, Unit, VecOfElem, VecOfKey, VecOfPair, VecOfVal, I64,
};
const MAP: &[CollectionEntry] = &[
    (
        "insert",
        desc(Some(2), &[Key, Value], Unit),
        "Store a value under a key, replacing any previous value.",
    ),
    (
        "get",
        desc(Some(1), &[Key], OptionalValue),
        "Look up this key without removing it. Return `.None` if it is absent.",
    ),
    (
        "remove",
        desc(Some(1), &[Key], OptionalValue),
        "Remove the entry and return its value, or `.None` if the key is absent.",
    ),
    (
        "contains_key",
        desc(Some(1), &[Key], Bool),
        "Return whether the map contains this key.",
    ),
    (
        "keys",
        desc(Some(0), &[], VecOfKey),
        "Collect the keys into a vector.",
    ),
    (
        "values",
        desc(Some(0), &[], VecOfVal),
        "Collect the values into a vector.",
    ),
    (
        "entries",
        desc(Some(0), &[], VecOfPair),
        "Collect the key and value of each entry as a pair.",
    ),
    (
        "clone",
        desc(Some(0), &[], SelfTy),
        "Return a copy of the map.",
    ),
    (
        "len",
        desc(None, &[], I64),
        "Return the number of entries in the map.",
    ),
    (
        "is_empty",
        desc(Some(0), &[], Bool),
        "Return true if the map has no entries.",
    ),
    (
        "clear",
        desc(Some(0), &[], Unit),
        "Remove every entry from the map.",
    ),
];
const SET: &[CollectionEntry] = &[
    (
        "insert",
        desc(Some(1), &[Elem], Bool),
        "Add an element and return whether it was new.",
    ),
    (
        "contains",
        desc(Some(1), &[Elem], Bool),
        "Return whether the set contains this element.",
    ),
    (
        "remove",
        desc(Some(1), &[Elem], Bool),
        "Remove an element and return whether it was present.",
    ),
    (
        "clone",
        desc(Some(0), &[], SelfTy),
        "Return a copy of the set.",
    ),
    (
        "to_vec",
        desc(Some(0), &[], VecOfElem),
        "Collect the elements into a vector.",
    ),
    (
        "len",
        desc(None, &[], I64),
        "Return the number of elements in the set.",
    ),
    (
        "is_empty",
        desc(None, &[], Bool),
        "Return true if the set has no elements.",
    ),
    (
        "clear",
        desc(Some(0), &[], Unit),
        "Remove every element from the set.",
    ),
];
impl CollectionKind {
    fn methods(self) -> &'static [CollectionEntry] {
        match self {
            Self::HashMap => MAP,
            Self::HashSet => SET,
        }
    }
}

pub(super) fn collection_method_desc(
    kind: CollectionKind,
    method: &str,
) -> Option<CollectionMethodDesc> {
    // Index lookup and move-out removal have dedicated admission paths.
    kind.methods().iter().find_map(|&(name, row, _)| {
        (name == method && row.ret != RetTemplate::OptionalValue).then_some(row)
    })
}

impl RetTemplate {
    pub(super) fn instantiate(
        self,
        kind: CollectionKind,
        cx: &CollectionTyCx,
        make_vec: impl FnOnce(Ty) -> Ty,
    ) -> Ty {
        match self {
            Self::Unit => Ty::Unit,
            Self::Bool => Ty::Bool,
            Self::I64 => Ty::I64,
            Self::OptionalValue => Ty::option(cx.val.clone()),
            Self::VecOfKey => make_vec(cx.key.clone()),
            Self::VecOfVal => make_vec(cx.val.clone()),
            Self::VecOfElem => make_vec(cx.elem.clone()),
            Self::VecOfPair => make_vec(Ty::Tuple(vec![cx.key.clone(), cx.val.clone()])),
            Self::SelfTy => cx.receiver_with_args(kind),
        }
    }
}

fn collection_signatures(kind: CollectionKind, cx: &CollectionTyCx) -> Vec<(String, FnSig)> {
    kind.methods()
        .iter()
        .map(|&(name, row, doc)| {
            let mut sig = FnSig {
                return_type: row
                    .ret
                    .instantiate(kind, cx, |ty| Ty::builtin_named(BuiltinType::Vec, vec![ty])),
                doc_comment: Some(doc.into()),
                ..FnSig::default()
            };
            for arg in row.arg_templates {
                let label = match arg {
                    ArgTemplate::Key => "key",
                    ArgTemplate::Value => "value",
                    ArgTemplate::Elem => "element",
                };
                sig.param_names.push(label.to_string());
                sig.params
                    .push(CallableParameter::borrowed(Checker::collection_arg_ty(
                        *arg, cx,
                    )));
            }
            (name.to_owned(), sig)
        })
        .collect()
}

const FLOAT: &[(&str, RuntimeCallFamily, Ty, &str)] = &[
    (
        "to_bits",
        RuntimeCallFamily::FloatMethod(FloatMethodOp::ToBits),
        Ty::U64,
        "Return the raw bits of the floating-point value.",
    ),
    (
        "is_nan",
        RuntimeCallFamily::FloatMethod(FloatMethodOp::IsNan),
        Ty::Bool,
        "Return true for a NaN value.",
    ),
    (
        "is_finite",
        RuntimeCallFamily::FloatMethod(FloatMethodOp::IsFinite),
        Ty::Bool,
        "Return true for a finite number.",
    ),
    (
        "is_infinite",
        RuntimeCallFamily::FloatMethod(FloatMethodOp::IsInfinite),
        Ty::Bool,
        "Return true for positive or negative infinity.",
    ),
    (
        "is_sign_negative",
        RuntimeCallFamily::FloatMethod(FloatMethodOp::IsSignNegative),
        Ty::Bool,
        "Return true when the sign bit is set, including for negative zero.",
    ),
    (
        "abs",
        RuntimeCallFamily::MathIntrinsic(MathIntrinsic::AbsF64),
        Ty::F64,
        "Return the absolute value.",
    ),
];

pub(in crate::check) fn float_method(name: &str) -> Option<(RuntimeCallFamily, Ty)> {
    FLOAT
        .iter()
        .find(|row| row.0 == name)
        .map(|row| (row.1, row.2.clone()))
}

const BITS: &[(&str, IntBitOp, &str)] = &[
    (
        "count_ones",
        IntBitOp::CountOnes,
        "Count the bits set to one.",
    ),
    (
        "count_zeros",
        IntBitOp::CountZeros,
        "Count the bits set to zero.",
    ),
    (
        "leading_zeros",
        IntBitOp::LeadingZeros,
        "Count consecutive zeros from the most significant bit.",
    ),
    (
        "trailing_zeros",
        IntBitOp::TrailingZeros,
        "Count consecutive zeros from the least significant bit.",
    ),
    ("swap_bytes", IntBitOp::SwapBytes, "Reverse the byte order."),
    (
        "reverse_bits",
        IntBitOp::ReverseBits,
        "Reverse the order of the bits.",
    ),
    (
        "rotate_left",
        IntBitOp::RotateLeft,
        "Rotate the bits left by the given count.",
    ),
    (
        "rotate_right",
        IntBitOp::RotateRight,
        "Rotate the bits right by the given count.",
    ),
];

pub(super) fn bit_method(name: &str) -> Option<IntBitOp> {
    BITS.iter().find(|row| row.0 == name).map(|row| row.1)
}

const ARITHMETIC: &[(&str, IntArithKind, &str)] = &[
    (
        "wrapping_add",
        IntArithKind::WrappingAdd,
        "Add, wrapping on overflow.",
    ),
    (
        "wrapping_sub",
        IntArithKind::WrappingSub,
        "Subtract, wrapping on overflow.",
    ),
    (
        "wrapping_mul",
        IntArithKind::WrappingMul,
        "Multiply, wrapping on overflow.",
    ),
    (
        "saturating_add",
        IntArithKind::SaturatingAdd,
        "Add, clamping to the nearest representable value.",
    ),
    (
        "saturating_sub",
        IntArithKind::SaturatingSub,
        "Subtract, clamping to the nearest representable value.",
    ),
    (
        "saturating_mul",
        IntArithKind::SaturatingMul,
        "Multiply, clamping to the nearest representable value.",
    ),
    (
        "checked_add",
        IntArithKind::CheckedAdd,
        "Add, returning `.None` on overflow.",
    ),
    (
        "checked_sub",
        IntArithKind::CheckedSub,
        "Subtract, returning `.None` on overflow.",
    ),
    (
        "checked_mul",
        IntArithKind::CheckedMul,
        "Multiply, returning `.None` on overflow.",
    ),
];

pub(super) fn arithmetic_method(name: &str) -> Option<IntArithKind> {
    ARITHMETIC.iter().find(|row| row.0 == name).map(|row| row.1)
}

fn integer_signatures(ty: &Ty) -> Vec<(String, FnSig)> {
    let mut methods = Vec::new();
    for &(name, op, doc) in BITS {
        let mut sig = FnSig {
            doc_comment: Some(doc.into()),
            ..FnSig::default()
        };
        sig.return_type = match op {
            IntBitOp::CountOnes
            | IntBitOp::CountZeros
            | IntBitOp::LeadingZeros
            | IntBitOp::TrailingZeros => Ty::U32,
            IntBitOp::RotateLeft | IntBitOp::RotateRight => {
                sig.params.push(CallableParameter::borrowed(Ty::U32));
                sig.param_names.push("count".into());
                ty.clone()
            }
            IntBitOp::SwapBytes | IntBitOp::ReverseBits => ty.clone(),
        };
        methods.push((name.into(), sig));
    }
    for &(name, _, doc) in ARITHMETIC {
        methods.push((
            name.into(),
            FnSig {
                doc_comment: Some(doc.into()),
                params: vec![CallableParameter::borrowed(ty.clone())],
                param_names: vec!["other".into()],
                return_type: if name.starts_with("checked_") {
                    Ty::option(ty.clone())
                } else {
                    ty.clone()
                },
                ..FnSig::default()
            },
        ));
    }
    methods
}

fn signature(result: Ty, argument: Option<(&str, Ty)>, doc: &str) -> FnSig {
    let mut sig = FnSig {
        return_type: result,
        doc_comment: Some(doc.into()),
        ..FnSig::default()
    };
    if let Some((name, ty)) = argument {
        sig.param_names.push(name.into());
        sig.params.push(CallableParameter::borrowed(ty));
    }
    sig
}

type ReferenceMethod = (&'static str, RcIntrinsicOp, &'static str);

pub(super) fn reference_methods(owner: BuiltinType) -> &'static [ReferenceMethod] {
    use RcIntrinsicOp as Op;
    match owner {
        BuiltinType::Rc => &[
            (
                "clone",
                Op::Clone,
                "Share the value through another strong reference.",
            ),
            (
                "get",
                Op::GetCopy,
                "Copy the contained value. This requires `T: Copy`.",
            ),
            (
                "set",
                Op::Set,
                "Set the value seen through the shared references.",
            ),
            (
                "downgrade",
                Op::Downgrade,
                "Create a weak reference that does not keep the value alive.",
            ),
            (
                "strong_count",
                Op::StrongCount,
                "Count the strong references to the value.",
            ),
            (
                "weak_count",
                Op::WeakCount,
                "Count the weak references to the value.",
            ),
            (
                "is_unique",
                Op::IsUnique,
                "Return whether the strong reference is unique.",
            ),
        ],
        BuiltinType::Weak => &[
            (
                "clone",
                Op::WeakClone,
                "Make another weak reference to the same value.",
            ),
            (
                "upgrade",
                Op::WeakUpgrade,
                "Obtain a strong reference, or `.None` if the value has been dropped.",
            ),
        ],
        _ => &[],
    }
}

pub(super) fn reference_signature(entry: ReferenceMethod, inner: &Ty) -> FnSig {
    use RcIntrinsicOp as Op;
    let (_, op, doc) = entry;
    let result = match op {
        Op::New | Op::Clone => Ty::rc(inner.clone()),
        Op::Set => Ty::Unit,
        Op::GetCopy => inner.clone(),
        Op::StrongCount | Op::WeakCount => Ty::I64,
        Op::IsUnique => Ty::Bool,
        Op::WeakUpgrade => Ty::option(Ty::rc(inner.clone())),
        Op::Downgrade | Op::WeakClone => Ty::weak(inner.clone()),
    };
    signature(
        result,
        (op == Op::Set).then(|| ("value", inner.clone())),
        doc,
    )
}

const RANGE: &[(&str, RangeAdapter, &str)] = &[
    (
        "rev",
        RangeAdapter::Reverse,
        "Visit the selected values in reverse order.",
    ),
    (
        "step_by",
        RangeAdapter::Step,
        "Visit every nth value from the first. The step must be positive.",
    ),
];

pub(super) fn range_adapter(method: &str) -> Option<RangeAdapter> {
    RANGE.iter().find(|row| row.0 == method).map(|row| row.1)
}

pub(super) const GENERATOR_NEXT: &str = "next";

pub(super) const EXACT: &str = "try_to_";
pub(super) const WRAP: &str = "wrapping_as_";
pub(super) const SATURATE: &str = "saturating_as_";

pub(super) fn conversion_target(suffix: &str, family: &str) -> Option<Ty> {
    // Conversions accept only canonical widths, never primitive aliases.
    Ty::from_name(suffix).filter(|ty| {
        ty.canonical_lowering_name() == Some(suffix)
            && (ty.is_integer() || (family == EXACT && ty.is_float()))
    })
}

fn conversions(receiver: &Ty, methods: &mut Vec<(String, FnSig)>) {
    for (family, doc) in [
        (
            EXACT,
            "Convert exactly, returning `.None` if the value cannot be represented.",
        ),
        (WRAP, "Convert with wrapping to the target integer width."),
        (
            SATURATE,
            "Convert to the target integer, clamping to its minimum or maximum.",
        ),
    ] {
        if family != EXACT && !receiver.is_integer() {
            continue;
        }
        for info in crate::builtin_type::builtin_types()
            .iter()
            .filter(|info| info.kind.is_primitive())
        {
            let width = info.canonical_name;
            if let Some(target) = conversion_target(width, family) {
                let result = if family == EXACT {
                    Ty::option(target)
                } else {
                    target
                };
                methods.push((format!("{family}{width}"), signature(result, None, doc)));
            }
        }
    }
}

pub(crate) fn provided_methods(receiver: &Ty) -> Vec<(String, FnSig)> {
    let mut methods = match receiver {
        Ty::Named {
            head: TypeHead::Builtin(owner @ (BuiltinType::Rc | BuiltinType::Weak)),
            args,
        } if args.len() == 1 => reference_methods(*owner)
            .iter()
            .map(|&entry| (entry.0.into(), reference_signature(entry, &args[0])))
            .collect(),
        Ty::Named {
            head: TypeHead::Builtin(BuiltinType::Range),
            args,
        } if args.len() == 1 => RANGE
            .iter()
            .map(|&(name, adapter, doc)| {
                let step = (adapter == RangeAdapter::Step).then(|| ("step", args[0].clone()));
                (name.into(), signature(receiver.clone(), step, doc))
            })
            .collect(),
        ty if ty.as_generator().is_some() => {
            let (item, _) = ty.as_generator().expect("generator guard");
            vec![(
                GENERATOR_NEXT.into(),
                signature(
                    Ty::option(item.clone()),
                    None,
                    "Resume the generator and return its next value, or `.None` when it finishes.",
                ),
            )]
        }
        Ty::Named {
            head: TypeHead::Builtin(BuiltinType::HashMap),
            args,
        } if args.len() == 2 => collection_signatures(
            CollectionKind::HashMap,
            &CollectionTyCx::hashmap(args[0].clone(), args[1].clone()),
        ),
        Ty::Named {
            head: TypeHead::Builtin(BuiltinType::HashSet),
            args,
        } if args.len() == 1 => collection_signatures(
            CollectionKind::HashSet,
            &CollectionTyCx::hashset(args[0].clone()),
        ),
        Ty::F64 => FLOAT
            .iter()
            .map(|(name, _, ty, doc)| {
                (
                    (*name).to_owned(),
                    FnSig {
                        return_type: ty.clone(),
                        doc_comment: Some((*doc).into()),
                        ..FnSig::default()
                    },
                )
            })
            .collect(),
        ty if int_method_width(ty).is_some() => integer_signatures(ty),
        _ => Vec::new(),
    };
    if receiver.is_numeric() {
        conversions(receiver, &mut methods);
    }
    methods
}

/// Generic signatures for the reference. Use the same templates as a call.
#[must_use]
pub fn compiler_methods() -> Vec<(Ty, Vec<(String, FnSig)>)> {
    let mut groups = Vec::new();
    for info in crate::builtin_type::builtin_types() {
        let param = |i, name| Ty::param(crate::DefTable::builtin_parameter(info.kind, i, name));
        let receiver = match info.kind {
            BuiltinType::HashMap => {
                Ty::builtin_named(info.kind, vec![param(0, "K"), param(1, "V")])
            }
            BuiltinType::HashSet | BuiltinType::Rc | BuiltinType::Weak | BuiltinType::Range => {
                Ty::builtin_named(info.kind, vec![param(0, "T")])
            }
            BuiltinType::Generator => Ty::generator(param(0, "Y"), param(1, "R")),
            kind if kind.is_primitive() => {
                let Some(ty) = Ty::from_name(info.canonical_name) else {
                    continue;
                };
                ty
            }
            _ => continue,
        };
        let methods = provided_methods(&receiver);
        if !methods.is_empty() {
            groups.push((receiver, methods));
        }
    }
    for owner in crate::builtin_names::builtin_named_types() {
        let def = crate::builtin_names::builtin_type_def(owner.kind);
        let Some(kind) = crate::builtin_type::lookup_builtin_type(owner.canonical_name) else {
            continue;
        };
        let receiver = Ty::builtin_named(
            kind,
            def.type_params.iter().copied().map(Ty::param).collect(),
        );
        let mut methods: Vec<_> = def.methods.clone().into_iter().collect();
        methods.sort_by(|a, b| a.0.cmp(&b.0));
        groups.push((receiver, methods));
    }
    groups
}
