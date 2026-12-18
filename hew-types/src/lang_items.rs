//! Compiler-recognized "lang item" registry.
//!
//! Trait declarations and trait methods can carry a `#[lang_item("key")]`
//! attribute that names them for compiler-special handling. This registry
//! collects those tags during trait registration so downstream passes
//! (HIR lowering in particular) can discover the trait/method symbols by
//! their **role** rather than by hard-coding the surface names.
//!
//! Two kinds of entries coexist in one map:
//!
//! * Trait-level: `#[lang_item("display")]` on a `trait Foo { ... }` →
//!   `{"display" → LangItemBinding { trait_name: "Foo", method_name: None }}`.
//! * Method-level: `#[lang_item("display_fmt")]` on `fn bar(...)` inside a
//!   tagged trait → `{"display_fmt" → LangItemBinding { trait_name: "Foo",
//!   method_name: Some("bar") }}`. The trait name is propagated from the
//!   enclosing trait so HIR can derive the impl symbol
//!   (`<SelfType>::<method_name>`).
//!
//! The HIR f-string lowering pass consults two well-known keys
//! ([`LANG_ITEM_DISPLAY`] and [`LANG_ITEM_DISPLAY_FMT`]) so renaming the
//! `Display` trait or its `fmt` method in stdlib only requires moving the
//! attributes — no code change.

use std::collections::HashMap;

use crate::DefId;

use strum::{EnumIter, IntoEnumIterator};

/// Closed compiler-recognized lang-item key vocabulary.
///
/// The stdlib may move these attributes between declarations, but adding a new
/// semantic hook requires a compiler change so misspelled keys fail closed.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, EnumIter)]
pub enum LangItem {
    Add,
    AddAdd,
    Sub,
    SubSub,
    Neg,
    NegNeg,
    Mul,
    MulMul,
    Div,
    DivDiv,
    Rem,
    RemRem,
    MulBy,
    MulByMulBy,
    DivBy,
    DivByDivBy,
    Index,
    IndexGet,
    IndexAt,
    Display,
    DisplayFmt,
    From,
    FromFrom,
    Option,
    OptionIsSome,
    OptionIsNone,
    OptionExpect,
    Result,
    ResultIsOk,
    ResultIsErr,
    ResultExpect,
    VecIterState,
    Iterator,
    Machine,
    IteratorNext,
    IntoIterator,
    Error,
    CollectionNew,
    MarkerSend,
    MarkerSync,
    MarkerCopy,
    MarkerClone,
    MarkerEq,
    MarkerPartialOrd,
    MarkerOrd,
    MarkerNum,
    MarkerHash,
    MarkerDebug,
    MarkerDrop,
    MarkerDecode,
    MarkerEncode,
    MarkerSerializable,
    MarkerResource,
}

impl LangItem {
    pub(crate) const ARITHMETIC: [Self; 8] = [
        Self::Add,
        Self::Sub,
        Self::Neg,
        Self::Mul,
        Self::Div,
        Self::Rem,
        Self::MulBy,
        Self::DivBy,
    ];

    #[must_use]
    pub const fn key(self) -> &'static str {
        match self {
            Self::Add => "add",
            Self::AddAdd => "add_add",
            Self::Sub => "sub",
            Self::SubSub => "sub_sub",
            Self::Neg => "neg",
            Self::NegNeg => "neg_neg",
            Self::Mul => "mul",
            Self::MulMul => "mul_mul",
            Self::Div => "div",
            Self::DivDiv => "div_div",
            Self::Rem => "rem",
            Self::RemRem => "rem_rem",
            Self::MulBy => "mul_by",
            Self::MulByMulBy => "mul_by_mul_by",
            Self::DivBy => "div_by",
            Self::DivByDivBy => "div_by_div_by",
            Self::Index => "index",
            Self::IndexGet => "index_get",
            Self::IndexAt => "index_at",
            Self::Display => "display",
            Self::DisplayFmt => "display_fmt",
            Self::From => "from",
            Self::FromFrom => "from.from",
            Self::Option => "option",
            Self::OptionIsSome => "option.is_some",
            Self::OptionIsNone => "option.is_none",
            Self::OptionExpect => "option.expect",
            Self::Result => "result",
            Self::ResultIsOk => "result.is_ok",
            Self::ResultIsErr => "result.is_err",
            Self::ResultExpect => "result.expect",
            Self::VecIterState => "vec.iter_state",
            Self::Iterator => "iterator",
            Self::Machine => "machine",
            Self::IteratorNext => "iterator.next",
            Self::IntoIterator => "into_iterator",
            Self::Error => "error",
            Self::CollectionNew => "collection.new",
            Self::MarkerSend => "marker.send",
            Self::MarkerSync => "marker.sync",
            Self::MarkerCopy => "marker.copy",
            Self::MarkerClone => "marker.clone",
            Self::MarkerEq => "marker.eq",
            Self::MarkerPartialOrd => "marker.partial_ord",
            Self::MarkerOrd => "marker.ord",
            Self::MarkerNum => "marker.num",
            Self::MarkerHash => "marker.hash",
            Self::MarkerDebug => "marker.debug",
            Self::MarkerDrop => "marker.drop",
            Self::MarkerDecode => "marker.decode",
            Self::MarkerEncode => "marker.encode",
            Self::MarkerSerializable => "marker.serializable",
            Self::MarkerResource => "marker.resource",
        }
    }

    #[must_use]
    pub fn from_key(key: &str) -> Option<Self> {
        Self::iter().find(|item| item.key() == key)
    }
}

/// Well-known lang-item key for the trait through which f-string
/// interpolation dispatches.
pub const LANG_ITEM_DISPLAY: &str = LangItem::Display.key();

/// Well-known lang-item key for the method on the `display` trait used to
/// render an interpolant to a `string`.
pub const LANG_ITEM_DISPLAY_FMT: &str = LangItem::DisplayFmt.key();

/// One resolved lang-item entry: the trait that owns the tag plus, for
/// method-level tags, the method's surface name.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LangItemBinding {
    /// Surface name of the trait or canonical impl owning the lang item.
    pub trait_name: String,
    /// Canonical identity of the declaring trait, when this is a trait item.
    /// Canonical inherent methods have no declaring trait.
    pub trait_id: Option<DefId>,
    /// `Some(method_name)` for method-level entries; `None` for trait-level
    /// entries.
    pub method_name: Option<String>,
    /// Canonical identity of the tagged method, when this is a method-level
    /// lang item. Kept separate from its linker/display spelling.
    pub method_id: Option<DefId>,
}

/// Lang-item lookup table populated during canonical registration and surfaced
/// through [`crate::TypeCheckOutput::lang_items`].
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct LangItemRegistry {
    entries: HashMap<String, LangItemBinding>,
}

impl LangItemRegistry {
    /// Construct an empty registry.
    #[must_use]
    pub fn new() -> Self {
        Self {
            entries: HashMap::new(),
        }
    }

    /// Number of registered entries.
    #[must_use]
    pub fn len(&self) -> usize {
        self.entries.len()
    }

    /// `true` when no entries are registered.
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    /// Look up an entry by its lang-item key.
    #[must_use]
    pub fn get(&self, key: &str) -> Option<&LangItemBinding> {
        self.entries.get(key)
    }

    /// Insert a binding for `key`. Returns the previous binding if one
    /// existed (callers may surface a duplicate-definition diagnostic).
    pub fn insert(
        &mut self,
        key: impl Into<String>,
        binding: LangItemBinding,
    ) -> Option<LangItemBinding> {
        self.entries.insert(key.into(), binding)
    }

    /// Convenience accessor: the trait name registered under [`LANG_ITEM_DISPLAY`].
    #[must_use]
    pub fn display_trait(&self) -> Option<&str> {
        self.entries
            .get(LANG_ITEM_DISPLAY)
            .map(|b| b.trait_name.as_str())
    }

    /// Convenience accessor: the method name registered under
    /// [`LANG_ITEM_DISPLAY_FMT`].
    #[must_use]
    pub fn display_method(&self) -> Option<&str> {
        self.entries
            .get(LANG_ITEM_DISPLAY_FMT)
            .and_then(|b| b.method_name.as_deref())
    }

    /// Exact declaration identities for the registered Display method.
    #[must_use]
    pub fn display_method_identity(&self) -> Option<(DefId, DefId)> {
        let binding = self.entries.get(LANG_ITEM_DISPLAY_FMT)?;
        Some((binding.trait_id?, binding.method_id?))
    }

    /// Iterate registered (key, binding) pairs in arbitrary order.
    pub fn iter(&self) -> impl Iterator<Item = (&String, &LangItemBinding)> {
        self.entries.iter()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_lang_item_key_round_trips() {
        for item in LangItem::iter() {
            assert_eq!(LangItem::from_key(item.key()), Some(item));
        }
    }
}
