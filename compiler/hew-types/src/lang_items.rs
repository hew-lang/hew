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

use rustc_hash::FxHashMap as HashMap;

use crate::DefId;

use strum::{EnumIter, IntoEnumIterator};

include!("lang_item_table.rs");

macro_rules! define_lang_item_enum {
    ($($variant:ident => $key:literal,)*) => {
        /// Closed compiler-recognized lang-item key vocabulary.
        ///
        /// The stdlib may move these attributes between declarations, but adding a new
        /// semantic hook requires a compiler change so misspelled keys fail closed.
        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, EnumIter)]
        pub enum LangItem {
            $($variant,)*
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
                    $(Self::$variant => $key,)*
                }
            }

            #[must_use]
            pub fn from_key(key: &str) -> Option<Self> {
                Self::iter().find(|item| item.key() == key)
            }
        }
    };
}

for_each_lang_item!(define_lang_item_enum);

impl LangItem {
    /// Whether the compiler can call an implementation of this trait where the
    /// source has no call, so that an authority check has to assume the call
    /// for every value of an implementing type.
    ///
    /// Exhaustive on purpose: a new lang item has to choose.
    #[must_use]
    pub const fn is_called_implicitly(self) -> bool {
        match self {
            Self::Add
            | Self::Sub
            | Self::Neg
            | Self::Mul
            | Self::Div
            | Self::Rem
            | Self::MulBy
            | Self::DivBy
            | Self::Display
            | Self::Error
            | Self::From => true,
            // The checker records each call of the first four with its exact
            // target. The rest are methods of these traits, types, and markers,
            // which `Predicate` rows cover.
            Self::Index
            | Self::Iterator
            | Self::IntoIterator
            | Self::Machine
            | Self::AddAdd
            | Self::SubSub
            | Self::NegNeg
            | Self::MulMul
            | Self::DivDiv
            | Self::RemRem
            | Self::MulByMulBy
            | Self::DivByDivBy
            | Self::IndexGet
            | Self::IndexAt
            | Self::DisplayFmt
            | Self::FromFrom
            | Self::IteratorNext
            | Self::Option
            | Self::OptionIsSome
            | Self::OptionIsNone
            | Self::OptionExpect
            | Self::Result
            | Self::ResultIsOk
            | Self::ResultIsErr
            | Self::ResultExpect
            | Self::VecIterState
            | Self::CollectionNew
            | Self::MarkerSend
            | Self::MarkerSync
            | Self::MarkerCopy
            | Self::MarkerClone
            | Self::MarkerEq
            | Self::MarkerPartialOrd
            | Self::MarkerOrd
            | Self::MarkerNum
            | Self::MarkerHash
            | Self::MarkerDebug
            | Self::MarkerDrop
            | Self::MarkerDecode
            | Self::MarkerEncode
            | Self::MarkerSerializable
            | Self::MarkerResource => false,
        }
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
            entries: HashMap::default(),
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

    /// Whether the compiler can call an implementation of `trait_id` where the
    /// source has no call. Every compiler predicate counts.
    #[must_use]
    pub fn is_called_implicitly(&self, trait_id: DefId) -> bool {
        crate::DefTable::as_predicate(trait_id).is_some()
            || LangItem::iter().any(|item| {
                item.is_called_implicitly()
                    && self.entries.get(item.key()).is_some_and(|binding| {
                        binding.method_name.is_none() && binding.trait_id == Some(trait_id)
                    })
            })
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
