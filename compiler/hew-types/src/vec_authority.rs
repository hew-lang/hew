//! `Vec<T>` method surface and element classification.
//!
//! The method surface comes from the real `impl<T> Vec<T>` declaration in
//! `std/builtins.hew`. This module adds the compiler-owned element ABI
//! classification shared by the checker and MIR monomorphization, and decides
//! which elements `Vec.clone` can copy.

use std::sync::OnceLock;

use hew_parser::ast::{Item, TypeExpr};

use crate::check::dispatch::{RuntimeAbi, VecMethod};
use crate::extern_symbol::ExternSymbolTemplate;
use crate::ty::Ty;

const BUILTINS_HEW_SOURCE: &str = include_str!("../../../std/builtins.hew");

/// The runtime ABI class of one `Vec<T>` element.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum VecElementToken {
    Bool,
    I8,
    U8,
    I16,
    U16,
    I32,
    I64,
    F32,
    F64,
    Str,
    Ptr,
    Layout,
}

/// Source-derived metadata for one runtime-backed Vec method.
#[derive(Debug, Clone)]
pub struct VecMethodSpec {
    pub method: VecMethod,
    pub name: String,
    pub template: ExternSymbolTemplate,
}

impl VecMethod {
    pub const ALL: [Self; 15] = [
        Self::IsUnique,
        Self::CursorRead,
        Self::Swap,
        Self::Push,
        Self::Pop,
        Self::Len,
        Self::Get,
        Self::Set,
        Self::Remove,
        Self::Contains,
        Self::IsEmpty,
        Self::Clear,
        Self::Clone,
        Self::Append,
        Self::Join,
    ];

    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            Self::IsUnique => "cursor_is_unique",
            Self::CursorRead => "cursor_read",
            Self::Swap => "swap",
            Self::Push => "push",
            Self::Pop => "pop",
            Self::Len => "len",
            Self::Get => "get",
            Self::Set => "set",
            Self::Remove => "remove",
            Self::Contains => "contains",
            Self::IsEmpty => "is_empty",
            Self::Clear => "clear",
            Self::Clone => "clone",
            Self::Append => "append",
            Self::Join => "join",
        }
    }

    #[must_use]
    pub fn from_name(name: &str) -> Option<Self> {
        Some(match name {
            "cursor_is_unique" => Self::IsUnique,
            "cursor_read" => Self::CursorRead,
            "swap" => Self::Swap,
            "push" => Self::Push,
            "pop" => Self::Pop,
            "len" => Self::Len,
            "get" => Self::Get,
            "set" => Self::Set,
            "remove" => Self::Remove,
            "contains" => Self::Contains,
            "is_empty" => Self::IsEmpty,
            "clear" => Self::Clear,
            "clone" => Self::Clone,
            "append" => Self::Append,
            "join" => Self::Join,
            _ => return None,
        })
    }

    #[must_use]
    pub const fn runtime_abi(self) -> RuntimeAbi {
        match self {
            Self::Swap
            | Self::Push
            | Self::Pop
            | Self::Set
            | Self::Remove
            | Self::Clear
            | Self::Append => RuntimeAbi::ByRefMut,
            Self::IsUnique
            | Self::CursorRead
            | Self::Len
            | Self::Get
            | Self::Contains
            | Self::IsEmpty
            | Self::Clone
            | Self::Join => RuntimeAbi::ByRef,
        }
    }
}

/// Classify a concrete Vec element using the same typed verdict for
/// constructor selection, checker method resolution, and MIR monomorphization.
#[must_use]
pub fn classify_element(ty: &Ty, types: crate::check::TypeDefView<'_>) -> Option<VecElementToken> {
    classify_element_with(ty, &|head, _args| types.of(head).map(|td| td.is_indirect))
}

/// Classify a concrete Vec element token over an abstract nominal-indirection
/// lookup, so the checker (which resolves user nominals through its `TypeDef`
/// table) and the MIR monomorphization re-resolver (which resolves them through
/// its record/enum layout registries) share ONE element-token classifier
/// (`dedup-semantic-boundary`). `nominal_indirect(name)` returns `Some(true)`
/// for a registered indirect enum, `Some(false)` for a registered inline
/// record/enum, and `None` when the name resolves to no user layout in scope.
/// The lookup receives the nominal's type ARGUMENTS as well as its name so a
/// consumer keying its layout registry by the monomorphized mangle (`W$$i64`)
/// can form the concrete key; a consumer keying by base name (the checker's
/// `TypeDef` table) ignores them.
#[must_use]
#[allow(
    clippy::match_same_arms,
    reason = "tuple, Option/Result, and nested-collection layout cases stay explicit"
)]
pub fn classify_element_with(
    ty: &Ty,
    nominal_indirect: &dyn Fn(crate::TypeHead, &[Ty]) -> Option<bool>,
) -> Option<VecElementToken> {
    Some(match ty {
        Ty::Bool => VecElementToken::Bool,
        Ty::I8 => VecElementToken::I8,
        Ty::U8 => VecElementToken::U8,
        Ty::I16 => VecElementToken::I16,
        Ty::U16 => VecElementToken::U16,
        Ty::Char | Ty::I32 | Ty::U32 => VecElementToken::I32,
        Ty::I64 | Ty::U64 | Ty::Isize | Ty::Usize | Ty::Duration => VecElementToken::I64,
        Ty::Named {
            head: crate::TypeHead::Builtin(crate::builtin_type::BuiltinType::Instant),
            ..
        } => VecElementToken::I64,
        Ty::F32 => VecElementToken::F32,
        Ty::F64 => VecElementToken::F64,
        Ty::String => VecElementToken::Str,
        Ty::TraitObject { .. } => VecElementToken::Layout,
        Ty::Tuple(_) => VecElementToken::Layout,
        // `Option<T>` / `Result<T, E>` lower to an inline tagged-union value
        // (a fixed-size `{ tag, payload }` struct), exactly like a user
        // record/enum — so they ride the layout-descriptor element family. The
        // `Copy` gate downstream (`is_copy_layout`) keeps an all-bit-copy
        // instantiation (`Option<i64>`) on the plain `_layout` ops while a
        // heap-owning payload (`Option<string>`) stays fail-closed (no owned
        // thunk path for a builtin nominal). Without this arm `Vec<Option<T>>`
        // fell through to the user-nominal lookup, which has no `Option`
        // `TypeDef`, and the element was rejected as unclassifiable.
        Ty::Named {
            head:
                crate::TypeHead::Builtin(
                    crate::builtin_type::BuiltinType::Option
                    | crate::builtin_type::BuiltinType::Result,
                ),
            ..
        } => VecElementToken::Layout,
        // Pipe halves are pointer-sized but use descriptor-backed Vec
        // storage. Sink has a clone/drop pair; Stream is deliberately
        // drop-only (its descriptor carries a null clone thunk). Keeping both
        // off the plain pointer lane lets Vec teardown own the slot close.
        Ty::Named {
            head:
                crate::TypeHead::Builtin(
                    crate::builtin_type::BuiltinType::Sink
                    | crate::builtin_type::BuiltinType::Stream,
                ),
            ..
        } => VecElementToken::Layout,
        // An actor handle is one `*mut HewActor` word.
        Ty::Named {
            head: crate::TypeHead::Actor(_),
            ..
        } => VecElementToken::Ptr,
        Ty::Named {
            head: crate::TypeHead::Builtin(crate::builtin_type::BuiltinType::Vec),
            args,
            ..
        } if args
            .first()
            .is_some_and(|e| matches!(e, Ty::Function { .. } | Ty::Closure { .. })) =>
        {
            VecElementToken::Ptr
        }
        Ty::Named {
            head:
                crate::TypeHead::Builtin(
                    crate::builtin_type::BuiltinType::Vec
                    | crate::builtin_type::BuiltinType::HashMap
                    | crate::builtin_type::BuiltinType::HashSet,
                ),
            ..
        } => VecElementToken::Layout,
        Ty::Function { .. } | Ty::Closure { .. } => VecElementToken::Ptr,
        Ty::Named { head, args } => match nominal_indirect(*head, args) {
            Some(true) => VecElementToken::Ptr,
            Some(false) => VecElementToken::Layout,
            None => return None,
        },
        _ => return None,
    })
}

#[must_use]
pub fn method_specs() -> &'static [VecMethodSpec] {
    static SPECS: OnceLock<Vec<VecMethodSpec>> = OnceLock::new();
    SPECS.get_or_init(load_method_specs)
}

#[must_use]
///
/// # Panics
///
/// Panics if `std/builtins.hew` does not declare exactly one annotated method
/// for the requested runtime-backed Vec operation.
pub fn method_spec(method: VecMethod) -> &'static VecMethodSpec {
    method_specs()
        .iter()
        .find(|spec| spec.method == method)
        .unwrap_or_else(|| {
            panic!(
                "std/builtins.hew is missing Vec::{} #[extern_symbol] metadata",
                method.name()
            )
        })
}

fn load_method_specs() -> Vec<VecMethodSpec> {
    let parsed = hew_parser::parse(BUILTINS_HEW_SOURCE);
    assert!(
        parsed.errors.is_empty(),
        "std/builtins.hew failed to parse while loading Vec authority: {:?}",
        parsed.errors
    );

    let mut specs = Vec::new();
    for (item, _) in parsed.program.items {
        let Item::Impl(impl_decl) = item else {
            continue;
        };
        if impl_decl.trait_bound.is_some() {
            continue;
        }
        let TypeExpr::Named { path, .. } = &impl_decl.target_type.0 else {
            continue;
        };
        let name = &path.to_string();
        if name != "Vec" {
            continue;
        }
        for method in impl_decl.methods {
            let Some(method_kind) = VecMethod::from_name(method.name.name.as_str()) else {
                continue;
            };
            let attr = method
                .attributes
                .iter()
                .find(|attr| attr.name == "extern_symbol")
                .unwrap_or_else(|| {
                    panic!(
                        "std/builtins.hew Vec::{} is missing #[extern_symbol]",
                        method.name
                    )
                });
            assert_eq!(
                attr.args.len(),
                1,
                "Vec::{} #[extern_symbol] must have one template",
                method.name
            );
            let raw = attr.args[0].as_str();
            let template = ExternSymbolTemplate::parse(raw).unwrap_or_else(|error| {
                panic!(
                    "invalid Vec::{} #[extern_symbol] template {raw:?}: {error:?}",
                    method.name
                )
            });
            specs.push(VecMethodSpec {
                method: method_kind,
                name: method.name.to_string(),
                template,
            });
        }
    }

    for method in VecMethod::ALL {
        assert_eq!(
            specs.iter().filter(|spec| spec.method == method).count(),
            1,
            "std/builtins.hew must declare exactly one runtime-backed Vec::{} method",
            method.name()
        );
    }
    specs
}

/// Element facts the checker needs to admit `Vec.clone`.
#[derive(Debug, Clone, Copy)]
#[allow(
    clippy::struct_excessive_bools,
    reason = "orthogonal ABI, ownership, layout, function, and abstraction facts"
)]
pub struct VecElementProfile {
    pub abi: Option<VecElementToken>,
    pub is_owned: bool,
    /// Whether a layout element is bit-copyable. The §1.1 class table remains
    /// the one authority for whether a type is bit-copyable.
    pub is_copy_layout: bool,
    pub is_function_like: bool,
    pub is_abstract: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VecUnsupported {
    /// The element owns a closure environment, so a shallow buffer copy would
    /// leave two owners of one environment.
    FunctionSharedCopy,
    /// A layout element that neither owns a clone nor copies bitwise.
    CloneWithoutCopy,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VecCloneVerdict {
    Admitted,
    /// The element mentions a type parameter; monomorphization decides.
    Deferred,
    Unsupported(VecUnsupported),
}

/// Decide whether `Vec.clone` can copy every element of this profile.
#[must_use]
pub fn clone_verdict(profile: VecElementProfile) -> VecCloneVerdict {
    if profile.is_function_like {
        return VecCloneVerdict::Unsupported(VecUnsupported::FunctionSharedCopy);
    }
    if profile.is_abstract {
        return VecCloneVerdict::Deferred;
    }
    // A `Ptr`-token element (an indirect enum node, an actor handle) clones
    // its pointer slot, even when its value class reports an ownership
    // obligation: the class rule reads the declaration's members, not its
    // indirection.
    let is_owned = profile.is_owned && profile.abi != Some(VecElementToken::Ptr);
    if !is_owned && profile.abi == Some(VecElementToken::Layout) && !profile.is_copy_layout {
        return VecCloneVerdict::Unsupported(VecUnsupported::CloneWithoutCopy);
    }
    VecCloneVerdict::Admitted
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::builtin_type::BuiltinType;

    /// Agreement pin: the SHARED element-token classifier
    /// [`classify_element_with`] — the single seam the checker (over its
    /// `TypeDef` table) and the MIR monomorphization resolver (over its
    /// record/enum layout registries) both consult — classifies a composite
    /// type-parameter instantiation the SAME way regardless of which side's
    /// nominal lookup backs it. A record/enum nominal is `Layout` when inline,
    /// `Ptr` when indirect, `None` when unregistered; `Option`/`Result` are
    /// inline tagged-union `Layout` elements independent of the nominal lookup.
    /// This is the classification whose eager-on-the-generic-spine divergence
    /// from the constructor produced the clone-thunk panic; pinning the ONE
    /// classifier keeps both sides congruent by construction
    /// (`dedup-semantic-boundary`).
    #[test]
    fn shared_classifier_agrees_on_composite_instantiations() {
        let composite = Ty::named_for_test("W", vec![Ty::I64]);
        // A registered inline record/enum → layout-descriptor element.
        assert_eq!(
            classify_element_with(&composite, &|_, _| Some(false)),
            Some(VecElementToken::Layout)
        );
        // A registered indirect enum → heap-boxed pointer element.
        assert_eq!(
            classify_element_with(&composite, &|_, _| Some(true)),
            Some(VecElementToken::Ptr)
        );
        // Unregistered nominal → unclassifiable (fail closed downstream).
        assert_eq!(classify_element_with(&composite, &|_, _| None), None);

        // `Option<T>` / `Result<T, E>` are inline tagged-union layout elements
        // independent of the nominal lookup (they carry a builtin tag and are
        // classified before the user-nominal arm). Was: `None` → the element
        // rejected as unclassifiable, `Vec<Option<T>>` NYI.
        for builtin in [BuiltinType::Option, BuiltinType::Result] {
            let ty = Ty::Named {
                head: crate::TypeHead::Builtin(builtin),
                args: vec![Ty::I64, Ty::I64],
            };
            assert_eq!(
                classify_element_with(&ty, &|_, _| None),
                Some(VecElementToken::Layout),
                "{builtin:?} must classify as an inline layout Vec element"
            );
        }
    }

    #[test]
    fn source_declares_each_runtime_backed_vec_method_once() {
        assert_eq!(method_specs().len(), VecMethod::ALL.len());
    }

    fn profile(abi: Option<VecElementToken>) -> VecElementProfile {
        VecElementProfile {
            abi,
            is_owned: false,
            is_copy_layout: false,
            is_function_like: false,
            is_abstract: false,
        }
    }

    #[test]
    fn clone_admits_scalar_owned_and_copy_layout_elements() {
        for abi in [
            Some(VecElementToken::I64),
            Some(VecElementToken::Str),
            Some(VecElementToken::Ptr),
            None,
        ] {
            assert_eq!(clone_verdict(profile(abi)), VecCloneVerdict::Admitted);
        }
        let copy_layout = VecElementProfile {
            is_copy_layout: true,
            ..profile(Some(VecElementToken::Layout))
        };
        assert_eq!(clone_verdict(copy_layout), VecCloneVerdict::Admitted);
        let owned_layout = VecElementProfile {
            is_owned: true,
            ..profile(Some(VecElementToken::Layout))
        };
        assert_eq!(clone_verdict(owned_layout), VecCloneVerdict::Admitted);
    }

    #[test]
    fn clone_refuses_layout_without_copy_even_for_owned_ptr_elements() {
        assert_eq!(
            clone_verdict(profile(Some(VecElementToken::Layout))),
            VecCloneVerdict::Unsupported(VecUnsupported::CloneWithoutCopy)
        );
        // An indirect enum reports itself owned, but its slot is a pointer:
        // it clones like any pointer element.
        let owned_ptr = VecElementProfile {
            is_owned: true,
            ..profile(Some(VecElementToken::Ptr))
        };
        assert_eq!(clone_verdict(owned_ptr), VecCloneVerdict::Admitted);
    }

    #[test]
    fn clone_refuses_function_elements_before_deferring() {
        let function = VecElementProfile {
            is_function_like: true,
            is_abstract: true,
            ..profile(Some(VecElementToken::Ptr))
        };
        assert_eq!(
            clone_verdict(function),
            VecCloneVerdict::Unsupported(VecUnsupported::FunctionSharedCopy)
        );
        let abstract_element = VecElementProfile {
            is_abstract: true,
            ..profile(None)
        };
        assert_eq!(clone_verdict(abstract_element), VecCloneVerdict::Deferred);
    }
}
