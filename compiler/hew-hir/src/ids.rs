use std::fmt;

macro_rules! id_newtype {
    ($name:ident, $prefix:literal) => {
        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        pub struct $name(pub u32);

        impl fmt::Display for $name {
            fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                write!(f, concat!($prefix, "{}"), self.0)
            }
        }
    };
}

id_newtype!(BindingId, "b");
id_newtype!(SiteId, "s");
id_newtype!(ScopeId, "sc");
id_newtype!(HirNodeId, "h");
id_newtype!(ItemId, "i");

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ResolvedRef {
    Binding(BindingId),
    Item(ItemId),
    /// Reference to a module-level `const`. The `ItemId` matches the
    /// `HirConst::id` of the declaration; MIR/codegen resolve it back to the
    /// folded constant descriptor.
    Const(ItemId),
    /// Reference to a compiler-known runtime builtin with no AST `fn`
    /// item, carrying the checker-resolved typed identity. MIR consumes
    /// the family directly (`family.c_symbol()` at the runtime-call
    /// producer) instead of reverse-mapping the user-visible name
    /// through a string bridge.
    ///
    /// Carries [`RuntimeCallFamily`] rather than a full
    /// `RuntimeCallDescriptor` so `ResolvedRef` stays `Copy`: every
    /// catalogued family forbids a separate `elem` payload today
    /// (`RuntimeCallDescriptor::new` fail-closes on `Some(elem)`), so
    /// the family IS the full descriptor content. When the first
    /// element-type-generic family lands, this variant graduates to an
    /// interned descriptor id.
    ///
    /// [`RuntimeCallFamily`]: hew_types::runtime_call::RuntimeCallFamily
    Builtin(hew_types::runtime_call::RuntimeCallFamily),
    Unresolved,
}

#[derive(Debug, Default)]
pub struct IdGen {
    limit: Option<u32>,
    binding: u32,
    site: u32,
    scope: u32,
    node: u32,
    item: u32,
}

impl IdGen {
    pub(crate) fn program(shared: bool) -> Self {
        if shared {
            Self::starting_at(1 << 31, None)
        } else {
            Self::default()
        }
    }

    pub(crate) fn body(range: std::ops::Range<u32>) -> Self {
        let mut ids = Self::starting_at(range.start, Some(range.end));
        // The first item slot names the declaration itself.
        ids.item += 1;
        ids
    }

    fn starting_at(first: u32, limit: Option<u32>) -> Self {
        Self {
            binding: first,
            site: first,
            scope: first,
            node: first,
            item: first,
            limit,
        }
    }
    fn next(counter: &mut u32, limit: Option<u32>) -> u32 {
        let id = *counter;
        assert!(
            limit.is_none_or(|limit| id < limit),
            "library body exhausted its reserved HIR identities"
        );
        *counter = id.checked_add(1).expect("HIR identity range exhausted");
        id
    }
    #[must_use]
    pub fn binding(&mut self) -> BindingId {
        BindingId(Self::next(&mut self.binding, self.limit))
    }

    #[must_use]
    pub fn site(&mut self) -> SiteId {
        SiteId(Self::next(&mut self.site, self.limit))
    }

    #[must_use]
    pub fn scope(&mut self) -> ScopeId {
        ScopeId(Self::next(&mut self.scope, self.limit))
    }

    #[must_use]
    pub fn node(&mut self) -> HirNodeId {
        HirNodeId(Self::next(&mut self.node, self.limit))
    }

    #[must_use]
    pub fn item(&mut self) -> ItemId {
        ItemId(Self::next(&mut self.item, self.limit))
    }
}
