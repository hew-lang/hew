//! Ordinary keys must spread over a hash table. Each case fills a table as the
//! runtime does, growing it on the way, and counts the slots passed over.

use hew_cabi::hash_policy::{
    hash_bytes, home_slot, insertion_plan, mix, next_slot, InsertionPlan, HASH_STATE,
    INITIAL_CAPACITY,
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
        let mut slot = home_slot(HASH_STATE, hash, self.slots.len());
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

fn hash_word(word: u64) -> u64 {
    word
}

fn hash_text(text: &str) -> u64 {
    hash_bytes(HASH_STATE, text.as_bytes())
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
        ("grid points", |i| mix(mix(HASH_STATE, i % 200), i / 200)),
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

/// A program visits a map in the same order on every target.
#[test]
fn slots_are_fixed() {
    let slots = [0, 1, HASH_STATE, u64::MAX]
        .map(|hash| [16, 4096].map(|cap| home_slot(HASH_STATE, hash, cap)));
    assert_eq!(slots, [[0, 2793], [12, 2654], [0, 2645], [2, 3671]]);
}

/// Programs see a map's order, so the hash of a key may not change with how
/// its bytes are read.
#[test]
fn a_hash_mixes_the_length_and_then_each_padded_word() {
    let bytes: Vec<u8> = (0..64)
        .map(|at: u8| at.wrapping_mul(37).wrapping_add(129))
        .collect();
    for start in 0..8 {
        for len in 0..40 {
            let key = &bytes[start..start + len];
            let expected = key
                .chunks(8)
                .fold(mix(HASH_STATE, len as u64), |state, chunk| {
                    let mut word = [0; 8];
                    word[..chunk.len()].copy_from_slice(chunk);
                    mix(state, u64::from_le_bytes(word))
                });
            assert_eq!(hash_bytes(HASH_STATE, key), expected, "{key:?}");
        }
    }
}
