### Behaviour changes

#### Standard library API

**Every NaN reads as one value.** `to_bits()` returns `0x7FF8000000000000` for
any NaN, `is_sign_negative()` is false, `math.copysign(x, nan)` is positive, and
CBOR and MessagePack write the same bytes. `math.total_cmp` puts NaN after every
other value. A NaN's sign and payload can no longer carry data: keep such a
value as the `u64` it was read as, and call `math.from_bits` only to compute
with it.
