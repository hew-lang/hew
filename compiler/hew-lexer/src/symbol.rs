//! Interned identifier spellings and syntax contexts.
//!
//! A [`Symbol`] is a spelling interned once per process: equality and hashing
//! are integer operations and the spelling is recovered with [`Symbol::as_str`].
//! The interner is process-global and append-only, so a `Symbol` is valid for
//! the life of the process and can be formatted without a table in hand.
//!
//! Ordering is by spelling, never by interning order: interning order depends
//! on what the process parsed first (an LSP session interns partial
//! identifiers as the user types), so any sorted output keyed by `Symbol` must
//! not depend on it.

use rustc_hash::FxHashMap as HashMap;
use std::fmt;
use std::sync::{OnceLock, RwLock};

/// An interned identifier spelling.
#[derive(Copy, Clone, PartialEq, Eq, Hash)]
pub struct Symbol(u32);

/// Spellings the resolver and parser decide on, interned at fixed indices so
/// they are usable as constants and in patterns.
pub mod sym {
    use super::Symbol;

    pub const SELF_VALUE: Symbol = Symbol(0);
    pub const SELF_TYPE: Symbol = Symbol(1);
    pub const MAIN: Symbol = Symbol(2);
    pub const UNDERSCORE: Symbol = Symbol(3);
    pub const SOME: Symbol = Symbol(4);
    pub const NONE: Symbol = Symbol(5);
    pub const OK: Symbol = Symbol(6);
    pub const ERR: Symbol = Symbol(7);
    pub const EVENT: Symbol = Symbol(8);

    /// Spellings of the constants above, in index order.
    pub(super) const PREINTERNED: [&str; 9] = [
        "self", "Self", "main", "_", "Some", "None", "Ok", "Err", "Event",
    ];
}

/// Spellings by index, in blocks that never move, so reading one takes no
/// lock. Block `n` holds `FIRST_BLOCK << n` spellings.
struct Spellings {
    blocks: [OnceLock<Box<[OnceLock<&'static str>]>>; BLOCKS],
}

const FIRST_BLOCK: usize = 1024;
/// Enough blocks to hold every `u32` index.
const BLOCKS: usize = 23;

/// The block that holds `index`, and the index's place in it.
fn place(index: u32) -> (usize, usize) {
    let offset = index as usize + FIRST_BLOCK;
    let block = (offset / FIRST_BLOCK).ilog2() as usize;
    (block, offset - (FIRST_BLOCK << block))
}

impl Spellings {
    fn set(&self, index: u32, spelling: &'static str) {
        let (block, slot) = place(index);
        let block = self.blocks[block]
            .get_or_init(|| (0..FIRST_BLOCK << block).map(|_| OnceLock::new()).collect());
        block[slot]
            .set(spelling)
            .expect("a symbol index is assigned once");
    }

    fn get(&self, index: u32) -> &'static str {
        let (block, slot) = place(index);
        self.blocks[block]
            .get()
            .and_then(|block| block[slot].get())
            .expect("a symbol's spelling is recorded before the symbol exists")
    }
}

static SPELLINGS: Spellings = Spellings {
    blocks: [const { OnceLock::new() }; BLOCKS],
};

fn table() -> &'static RwLock<HashMap<&'static str, Symbol>> {
    static TABLE: OnceLock<RwLock<HashMap<&'static str, Symbol>>> = OnceLock::new();
    TABLE.get_or_init(|| {
        let mut table = HashMap::default();
        for spelling in sym::PREINTERNED {
            insert(&mut table, spelling);
        }
        RwLock::new(table)
    })
}

fn insert(table: &mut HashMap<&'static str, Symbol>, spelling: &'static str) -> Symbol {
    let index = u32::try_from(table.len()).expect("symbol table exceeds u32 range");
    SPELLINGS.set(index, spelling);
    let symbol = Symbol(index);
    table.insert(spelling, symbol);
    symbol
}

impl Symbol {
    /// Intern `spelling`, returning the one symbol for it.
    ///
    /// # Panics
    ///
    /// Panics if the interner lock is poisoned or the table outgrows `u32`.
    #[must_use]
    pub fn intern(spelling: &str) -> Symbol {
        if let Some(symbol) = table()
            .read()
            .expect("symbol interner poisoned")
            .get(spelling)
        {
            return *symbol;
        }
        let mut table = table().write().expect("symbol interner poisoned");
        if let Some(symbol) = table.get(spelling) {
            return *symbol;
        }
        let leaked: &'static str = Box::leak(spelling.to_owned().into_boxed_str());
        insert(&mut table, leaked)
    }

    /// The spelling this symbol was interned from.
    ///
    /// # Panics
    ///
    /// Never for a symbol from [`Symbol::intern`] or [`sym`].
    #[must_use]
    pub fn as_str(self) -> &'static str {
        if let Some(spelling) = sym::PREINTERNED.get(self.0 as usize) {
            return spelling;
        }
        SPELLINGS.get(self.0)
    }
}

impl PartialOrd for Symbol {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Symbol {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        if self == other {
            return std::cmp::Ordering::Equal;
        }
        self.as_str().cmp(other.as_str())
    }
}

impl fmt::Display for Symbol {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

impl fmt::Debug for Symbol {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(self.as_str(), f)
    }
}

impl serde::Serialize for Symbol {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(self.as_str())
    }
}

impl<'de> serde::Deserialize<'de> for Symbol {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let spelling = <std::borrow::Cow<'de, str>>::deserialize(deserializer)?;
        Ok(Symbol::intern(&spelling))
    }
}

/// The hygiene context of an identifier: which expansion wrote it.
///
/// Every identifier the parser reads from source carries [`SyntaxContext::ROOT`].
/// A macro expansion mints further contexts; resolution binds an identifier by
/// its `(Symbol, SyntaxContext)` pair.
#[derive(
    Copy, Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash, serde::Serialize, serde::Deserialize,
)]
#[serde(transparent)]
pub struct SyntaxContext(u32);

impl SyntaxContext {
    /// The context of source-written identifiers.
    pub const ROOT: SyntaxContext = SyntaxContext(0);

    /// The context at `row` of a compilation's context table. Only that
    /// table mints contexts; the row is meaningless outside it.
    #[must_use]
    pub const fn from_row(row: u32) -> Self {
        Self(row)
    }

    /// This context's row in its compilation's context table.
    #[must_use]
    pub const fn row(self) -> u32 {
        self.0
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn interning_is_idempotent_and_round_trips() {
        let a = Symbol::intern("interning_probe");
        assert_eq!(a, Symbol::intern("interning_probe"));
        assert_ne!(a, Symbol::intern("interning_probe_other"));
        assert_eq!(a.as_str(), "interning_probe");
    }

    #[test]
    fn preinterned_constants_match_their_spellings() {
        for (index, spelling) in sym::PREINTERNED.iter().enumerate() {
            assert_eq!(
                Symbol::intern(spelling),
                Symbol(u32::try_from(index).unwrap())
            );
        }
        let expected = [
            (sym::SELF_VALUE, "self"),
            (sym::SELF_TYPE, "Self"),
            (sym::UNDERSCORE, "_"),
            (sym::SOME, "Some"),
            (sym::NONE, "None"),
            (sym::OK, "Ok"),
            (sym::ERR, "Err"),
            (sym::MAIN, "main"),
            (sym::EVENT, "Event"),
        ];
        assert_eq!(expected.len(), sym::PREINTERNED.len());
        for (sym_const, spelling) in expected {
            assert_eq!(sym_const.as_str(), spelling);
        }
    }

    #[test]
    fn ordering_follows_spelling_not_interning_order() {
        let interned_first = Symbol::intern("zzz_ordering_probe");
        let interned_second = Symbol::intern("aaa_ordering_probe");
        assert!(interned_second < interned_first);
        assert!(sym::ERR < sym::OK);
    }

    #[test]
    fn serializes_as_its_spelling() {
        let symbol = Symbol::intern("serde_probe");
        let json = serde_json::to_string(&symbol).unwrap();
        assert_eq!(json, "\"serde_probe\"");
        assert_eq!(serde_json::from_str::<Symbol>(&json).unwrap(), symbol);
    }
}
