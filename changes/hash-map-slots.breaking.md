### Behaviour changes

#### Collections

**A `HashMap` or `HashSet` visits its entries in a new order.** The order of a
loop, `keys()`, `values()` and a printed map was never promised, and differs
from earlier releases. Where output or a test depends on it, sort first:
`sort.sort(m.keys())` with `import std.sort;`. The order is still the same on
every run, except for a map crowded by keys chosen to collide.

### Native, ABI and wire changes

- **`hew_string_hash_fnv1a(s)` is replaced by `hew_string_hash(state, s)`**,
  which starts from the given state and gives different numbers. Pass the same
  state wherever hashes are compared, and don't store them. Code that needs
  FNV-1a computes it over the string's bytes.
- **Rust crates on `hew_cabi::hash_policy`** use `HASH_STATE` with `mix` or
  `hash_bytes` in place of `FNV_OFFSET` and `FNV_PRIME`. `home_slot` takes the
  state first, and `insertion_capacity` is removed; use `insertion_plan`.
