//! Ordinary keys must spread over a hash table. Each case fills a table as the
//! runtime does, growing it on the way, and counts the slots passed over.

use hew_cabi::hash_policy::{
    home_slot, insertion_plan, next_slot, InsertionPlan, FNV_OFFSET, FNV_PRIME, INITIAL_CAPACITY,
};

const ENTRIES: u64 = 50_000;

/// Hashes key number `i` of a case.
type KeyHash = fn(u64) -> u64;

struct Table {
    slots: Vec<Option<u64>>,
    len: usize,
    passed: u64,
}

impl Table {
    fn of(hashes: impl IntoIterator<Item = u64>) -> Self {
        let mut table = Self {
            slots: vec![None; INITIAL_CAPACITY],
            len: 0,
            passed: 0,
        };
        for hash in hashes {
            let plan = insertion_plan(table.slots.len(), table.len, 0);
            if let Some(InsertionPlan::Rehash(capacity)) = plan {
                let old = std::mem::replace(&mut table.slots, vec![None; capacity]);
                for hash in old.into_iter().flatten() {
                    table.place(hash);
                }
            }
            table.place(hash);
            table.len += 1;
        }
        table
    }

    fn place(&mut self, hash: u64) {
        let mut slot = home_slot(hash, self.slots.len());
        while self.slots[slot].is_some() {
            slot = next_slot(slot, self.slots.len());
            self.passed += 1;
        }
        self.slots[slot] = Some(hash);
    }

    fn assert_spread(&self, keys: &str) {
        let per_entry = self.passed / self.len as u64;
        assert!(per_entry < 8, "{keys}: {per_entry} slots passed per entry");
    }
}

fn mix(state: u64, component: u64) -> u64 {
    (state ^ component).wrapping_mul(FNV_PRIME)
}

fn hash_word(word: u64) -> u64 {
    mix(FNV_OFFSET, word)
}

fn hash_text(text: &str) -> u64 {
    text.bytes()
        .fold(FNV_OFFSET, |state, byte| mix(state, u64::from(byte)))
}

#[test]
fn ordinary_keys_and_copies_of_their_tables_spread() {
    let cases: [(&str, KeyHash); 8] = [
        ("whole numbers", hash_word),
        ("multiples of 65,536", |i| hash_word(i << 16)),
        ("numbers in the high half", |i| hash_word(i << 32)),
        ("whole seconds in nanoseconds", |i| {
            hash_word(i * 1_000_000_000)
        }),
        ("whole floats", |i| {
            #[expect(clippy::cast_precision_loss, reason = "small whole numbers")]
            hash_word((i as f64).to_bits())
        }),
        ("grid points", |i| mix(hash_word(i % 200), i / 200)),
        ("numbered names", |i| hash_text(&format!("user{i}"))),
        ("addresses", |i| {
            hash_text(&format!("10.0.{}.{}", i >> 8, i & 255))
        }),
    ];
    for (keys, hash) in cases {
        let table = Table::of((0..ENTRIES).map(hash));
        table.assert_spread(keys);
        // A loop over one map that fills another meets the keys in slot order.
        Table::of(table.slots.into_iter().flatten()).assert_spread(&format!("{keys}, copied"));
    }
}

/// The browser VM's tests expect the same slots, so that a program visits a
/// map in the same order there.
#[test]
fn slots_match_the_browser_vm() {
    let slots = [0, 1, FNV_OFFSET, u64::MAX].map(|hash| [16, 4096].map(|cap| home_slot(hash, cap)));
    assert_eq!(slots, [[2, 1598], [5, 1273], [9, 1941], [14, 3018]]);
}
