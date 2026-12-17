//! Hew runtime: `random` module.
//!
//! CPython-compatible MT19937 Mersenne Twister PRNG with `#[no_mangle]
//! extern "C"` FFI functions. State is thread-local (one generator per thread).

use std::cell::RefCell;
use std::mem;

// Re-export HewVec so we can accept vec pointers.
pub use hew_cabi::vec::{ElemKind, HewVec};

unsafe fn validate_vec_shape(
    v: *mut HewVec,
    expected_size: usize,
    context: &str,
) -> Option<*mut HewVec> {
    if v.is_null() {
        return None;
    }
    // SAFETY: caller guarantees `v` is a live HewVec when non-null.
    let vec = unsafe { &*v };
    // SAFETY: a descriptor-backed vector owns its live layout storage.
    let plain = if let Some(layout) = unsafe { vec.layout.as_ref() } {
        layout.ownership_kind == crate::vec::HewTypeOwnershipKind::Plain
    } else {
        vec.elem_kind == ElemKind::Plain
    };
    if !plain {
        crate::set_last_error(format!("{context}: expected plain elements"));
        return None;
    }
    if vec.elem_size != expected_size {
        crate::set_last_error(format!(
            "{context}: expected elem_size {expected_size}, got {}",
            vec.elem_size
        ));
        return None;
    }
    Some(v)
}

// ── MT19937 constants ───────────────────────────────────────────────────────
const N: usize = 624;
const M: usize = 397;
const MATRIX_A: u32 = 0x9908_b0df;
const UPPER_MASK: u32 = 0x8000_0000;
const LOWER_MASK: u32 = 0x7fff_ffff;

// ── MT19937 state ───────────────────────────────────────────────────────────

struct MtState {
    mt: [u32; N],
    mti: usize,
    /// Cached second variate from Box-Muller (NaN = empty).
    gauss_spare: f64,
    gauss_has_spare: bool,
}

impl MtState {
    fn new() -> Self {
        let mut s = MtState {
            mt: [0u32; N],
            mti: N + 1,
            gauss_spare: 0.0,
            gauss_has_spare: false,
        };
        if crate::generator::enabled() {
            s.init_by_array(&[0]);
            return s;
        }
        // Auto-seed from OS / WASI entropy via the platform seam, falling back to
        // a fixed seed only on targets with no entropy source.
        if let Some(key) = crate::platform::entropy::seed_words::<4>() {
            s.init_by_array(&key);
        } else {
            s.init_genrand(19_650_218);
        }
        s
    }

    /// `CPython` `init_genrand`.
    #[expect(
        clippy::cast_possible_truncation,
        reason = "MT19937 array index is always < 624, fits in u32"
    )]
    fn init_genrand(&mut self, seed: u32) {
        self.mt[0] = seed;
        for i in 1..N {
            self.mt[i] = 1_812_433_253u32
                .wrapping_mul(self.mt[i - 1] ^ (self.mt[i - 1] >> 30))
                .wrapping_add(i as u32);
        }
        self.mti = N;
    }

    /// `CPython` `init_by_array`.
    #[expect(
        clippy::cast_possible_truncation,
        reason = "MT19937 array index is always < 624, fits in u32"
    )]
    fn init_by_array(&mut self, init_key: &[u32]) {
        self.init_genrand(19_650_218);
        let mut i: usize = 1;
        let mut j: usize = 0;
        let k = if N > init_key.len() {
            N
        } else {
            init_key.len()
        };
        for _ in 0..k {
            self.mt[i] = (self.mt[i]
                ^ ((self.mt[i - 1] ^ (self.mt[i - 1] >> 30)).wrapping_mul(1_664_525)))
            .wrapping_add(init_key[j])
            .wrapping_add(j as u32);
            i += 1;
            j += 1;
            if i >= N {
                self.mt[0] = self.mt[N - 1];
                i = 1;
            }
            if j >= init_key.len() {
                j = 0;
            }
        }
        for _ in 0..(N - 1) {
            self.mt[i] = (self.mt[i]
                ^ ((self.mt[i - 1] ^ (self.mt[i - 1] >> 30)).wrapping_mul(1_566_083_941)))
            .wrapping_sub(i as u32);
            i += 1;
            if i >= N {
                self.mt[0] = self.mt[N - 1];
                i = 1;
            }
        }
        self.mt[0] = 0x8000_0000;
    }

    /// Generate a random u32.
    fn genrand_uint32(&mut self) -> u32 {
        static MAG01: [u32; 2] = [0, MATRIX_A];

        if self.mti >= N {
            for kk in 0..(N - M) {
                let y = (self.mt[kk] & UPPER_MASK) | (self.mt[kk + 1] & LOWER_MASK);
                self.mt[kk] = self.mt[kk + M] ^ (y >> 1) ^ MAG01[(y & 1) as usize];
            }
            for kk in (N - M)..(N - 1) {
                let y = (self.mt[kk] & UPPER_MASK) | (self.mt[kk + 1] & LOWER_MASK);
                self.mt[kk] = self.mt[kk.wrapping_add(M).wrapping_sub(N)]
                    ^ (y >> 1)
                    ^ MAG01[(y & 1) as usize];
            }
            let y = (self.mt[N - 1] & UPPER_MASK) | (self.mt[0] & LOWER_MASK);
            self.mt[N - 1] = self.mt[M - 1] ^ (y >> 1) ^ MAG01[(y & 1) as usize];
            self.mti = 0;
        }

        let mut y = self.mt[self.mti];
        self.mti += 1;

        // Tempering
        y ^= y >> 11;
        y ^= (y << 7) & 0x9d2c_5680;
        y ^= (y << 15) & 0xefc6_0000;
        y ^= y >> 18;
        y
    }

    /// `CPython` `random()` — 53-bit precision float in [0.0, 1.0).
    fn random(&mut self) -> f64 {
        let a = self.genrand_uint32() >> 5; // 27 bits
        let b = self.genrand_uint32() >> 6; // 26 bits
        (f64::from(a) * 67_108_864.0 + f64::from(b)) / 9_007_199_254_740_992.0
    }

    /// Number of bits needed to represent `n`.
    fn bit_length(n: u64) -> u32 {
        if n == 0 {
            0
        } else {
            64 - n.leading_zeros()
        }
    }

    /// `CPython` `getrandbits(k)` — generate a k-bit random integer.
    fn getrandbits(&mut self, k: u32) -> u64 {
        if k == 0 {
            return 0;
        }
        let full_words = k / 32;
        let extra_bits = k % 32;
        let mut result: u64 = 0;
        for i in 0..full_words {
            result |= u64::from(self.genrand_uint32()) << (i * 32);
        }
        if extra_bits > 0 {
            result |= u64::from(self.genrand_uint32() >> (32 - extra_bits)) << (full_words * 32);
        }
        result
    }

    /// `CPython` `_randbelow(n)` using rejection sampling.
    fn randbelow(&mut self, n: u64) -> u64 {
        if n <= 1 {
            return 0;
        }
        let k = Self::bit_length(n);
        loop {
            let r = self.getrandbits(k);
            if r < n {
                return r;
            }
        }
    }

    /// CPython-compatible gauss using standard Box-Muller with caching.
    fn gauss(&mut self, mu: f64, sigma: f64) -> f64 {
        if self.gauss_has_spare {
            self.gauss_has_spare = false;
            return mu + sigma * self.gauss_spare;
        }

        let x2pi = self.random() * std::f64::consts::TAU;
        let g2rad = (-2.0 * (1.0 - self.random()).ln()).sqrt();
        let z = x2pi.cos() * g2rad;
        self.gauss_spare = x2pi.sin() * g2rad;
        self.gauss_has_spare = true;
        mu + sigma * z
    }
}

thread_local! {
    static MT_STATE: RefCell<MtState> = RefCell::new(MtState::new());
}

// ── FFI functions ───────────────────────────────────────────────────────────

/// Seed the PRNG using `init_by_array` with key `[seed & 0xFFFFFFFF]`.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI.
#[no_mangle]
#[expect(clippy::cast_sign_loss, reason = "seed is masked to low 32 bits")]
pub unsafe extern "C" fn hew_random_seed(seed: i64) {
    MT_STATE.with(|s| {
        let mut st = s.borrow_mut();
        let key = [(seed as u64 & 0xFFFF_FFFF) as u32];
        st.init_by_array(&key);
        st.gauss_has_spare = false;
    });
}

/// Random float in [0.0, 1.0) with 53-bit precision.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI.
#[no_mangle]
pub unsafe extern "C" fn hew_random_random() -> f64 {
    MT_STATE.with(|s| s.borrow_mut().random())
}

/// Gaussian random with given mean and sigma.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI.
#[no_mangle]
pub unsafe extern "C" fn hew_random_gauss(mu: f64, sigma: f64) -> f64 {
    MT_STATE.with(|s| s.borrow_mut().gauss(mu, sigma))
}

/// Random integer in [lo, hi).
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI.
#[no_mangle]
#[expect(
    clippy::cast_sign_loss,
    reason = "unsigned wrapping subtraction preserves the full signed interval width"
)]
#[expect(
    clippy::cast_possible_wrap,
    reason = "wrapping addition maps the unsigned offset into the checked signed interval"
)]
pub unsafe extern "C" fn hew_random_randint(lo: i64, hi: i64) -> i64 {
    if hi <= lo {
        return lo;
    }
    let range = (hi as u64).wrapping_sub(lo as u64);
    MT_STATE.with(|s| lo.wrapping_add(s.borrow_mut().randbelow(range) as i64))
}

/// Shuffle a `HewVec` of i64 in-place (Fisher-Yates).
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer containing i64 elements.
#[no_mangle]
#[expect(
    clippy::cast_ptr_alignment,
    reason = "HewVec data is always properly aligned for its element type"
)]
#[expect(
    clippy::cast_possible_truncation,
    reason = "shuffle index is bounded by vec length"
)]
pub unsafe extern "C" fn hew_random_shuffle_i64(slot: *mut *mut HewVec) {
    // SAFETY: the non-null slot lends a live handle.
    let v = unsafe { slot.as_ref().copied().unwrap_or(std::ptr::null_mut()) };
    // SAFETY: caller guarantees `v` is either null or a valid HewVec pointer.
    if unsafe { validate_vec_shape(v, mem::size_of::<i64>(), "hew_random_shuffle_i64") }.is_none() {
        return;
    }
    // SAFETY: `validate_vec_shape` established `v` is a valid `HewVec`.
    let len = unsafe { (*v).len };
    if len <= 1 {
        return;
    }
    // SAFETY: `v` is non-null with > 1 elements; uniqueness precedes data read.
    unsafe {
        crate::vec::hew_vec_make_unique(slot);
        let v = *slot;
        let data = (*v).data.cast::<i64>();
        MT_STATE.with(|s| {
            let mut st = s.borrow_mut();
            for i in (1..len).rev() {
                let j = st.randbelow((i + 1) as u64) as usize;
                let pi = data.add(i);
                let pj = data.add(j);
                core::ptr::swap(pi, pj);
            }
        });
    }
}

/// Weighted choice for native callers using the published vector ABI.
/// New Hew programs search the cumulative weights in the standard library.
/// Accepts a `HewVec` of f64 cumulative weights, the total weight, and n (unused,
/// reserved for multi-sample).
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer containing f64 cumulative weights.
#[no_mangle]
#[expect(
    clippy::cast_ptr_alignment,
    reason = "HewVec data is always properly aligned for its element type"
)]
#[expect(
    clippy::cast_possible_wrap,
    reason = "bisect index is bounded by vec length"
)]
pub unsafe extern "C" fn hew_random_choices_vec(v: *mut HewVec, total: f64, _n: i64) -> i64 {
    // SAFETY: caller guarantees `v` is either null or a valid HewVec pointer.
    if unsafe { validate_vec_shape(v, mem::size_of::<f64>(), "hew_random_choices_vec") }.is_none() {
        return 0;
    }
    // SAFETY: caller guarantees `v` is valid and contains f64 data.
    unsafe {
        let vec = &*v;
        let len = vec.len;
        if len == 0 {
            return 0;
        }
        let data = vec.data.cast::<f64>();
        let r = MT_STATE.with(|s| s.borrow_mut().random()) * total;
        // bisect_right
        let mut lo: usize = 0;
        // The draw may round up to the total; it still selects the last index.
        let mut hi: usize = len - 1;
        while lo < hi {
            let mid = usize::midpoint(lo, hi);
            if r >= *data.add(mid) {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        lo as i64
    }
}

#[cfg(test)]
#[expect(
    clippy::cast_possible_truncation,
    reason = "test data: values are small enough to fit in target types"
)]
mod tests {
    use super::*;

    #[test]
    fn test_cpython_seed42_random() {
        MT_STATE.with(|s| {
            let mut st = s.borrow_mut();
            let key = [42u32];
            st.init_by_array(&key);

            let r0 = st.random();
            let r1 = st.random();
            // CPython: random.seed(42); random.random() ≈ 0.6394267984578837
            assert!(
                (r0 - 0.639_426_798_457_883_7).abs() < 1e-15,
                "r0 = {r0}, expected 0.639_426_798_457_883_7"
            );
            // CPython: random.random() ≈ 0.025010755222666936
            assert!(
                (r1 - 0.025_010_755_222_666_936).abs() < 1e-15,
                "r1 = {r1}, expected 0.025_010_755_222_666_936"
            );
        });
    }

    #[test]
    fn test_cpython_seed42_shuffle_10() {
        // Python 3: random.seed(42); l = list(range(10)); random.shuffle(l)
        // Result: [7, 3, 2, 8, 5, 6, 9, 4, 0, 1]
        let expected = [7i64, 3, 2, 8, 5, 6, 9, 4, 0, 1];

        MT_STATE.with(|s| {
            let mut st = s.borrow_mut();
            let key = [42u32];
            st.init_by_array(&key);
            st.gauss_has_spare = false;

            let mut arr: Vec<i64> = (0..10).collect();
            let len = arr.len();
            for i in (1..len).rev() {
                let j = st.randbelow((i + 1) as u64) as usize;
                arr.swap(i, j);
            }
            assert_eq!(arr, expected, "shuffle mismatch: got {arr:?}");
        });
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn entropy_seeded_states_diverge() {
        let mut st1 = MtState::new();
        let mut st2 = MtState::new();

        // Generate 10 values from each — entropy-seeded states should differ
        // in at least one position. Probability of all 10 matching by chance
        // with different seeds is ~2^(-320).
        let vals1: Vec<f64> = (0..10).map(|_| st1.random()).collect();
        let vals2: Vec<f64> = (0..10).map(|_| st2.random()).collect();
        assert_ne!(vals1, vals2, "two independently seeded MTs should diverge");
    }

    #[test]
    fn shuffle_i64_rejects_wrong_elem_shape() {
        crate::hew_clear_error();
        // SAFETY: test creates and frees the vector around the invalid-shape call.
        unsafe {
            let mut v = crate::vec::hew_vec_new_str();
            hew_random_shuffle_i64(&raw mut v);
            let error = crate::hew_last_error();
            assert!(
                !error.is_null(),
                "invalid vector shape must report an error"
            );
            let err = std::ffi::CStr::from_ptr(error)
                .to_str()
                .unwrap()
                .to_string();
            assert!(
                err.contains("expected plain elements"),
                "unexpected error: {err}"
            );
            crate::hew_clear_error();
            assert_eq!(hew_random_choices_vec(v, 1.0, 1), 0);
            let error = crate::hew_last_error();
            assert!(!error.is_null(), "choices must reject owned elements");
            assert!(std::ffi::CStr::from_ptr(error)
                .to_str()
                .unwrap()
                .contains("expected plain elements"));
            crate::vec::hew_vec_free(v);
        }
    }

    #[test]
    fn choices_vec_keeps_a_rounded_draw_inside_the_population() {
        // SAFETY: the vector owns one f64, remains live through the call and is freed once.
        unsafe {
            let mut weights = crate::vec::hew_vec_new_f64();
            let total = f64::from_bits(1);
            crate::vec::hew_vec_push_f64(&raw mut weights, total);
            hew_random_seed(0);
            assert_eq!(hew_random_choices_vec(weights, total, 1), 0);
            crate::vec::hew_vec_free(weights);
        }
    }

    #[test]
    fn choices_vec_rejects_wrong_elem_size() {
        crate::hew_clear_error();
        // SAFETY: test creates and frees the vector around the invalid-shape call.
        unsafe {
            let v = crate::vec::hew_vec_new();
            let result = hew_random_choices_vec(v, 1.0, 1);
            assert_eq!(result, 0);
            let error = crate::hew_last_error();
            assert!(
                !error.is_null(),
                "invalid vector shape must report an error"
            );
            let err = std::ffi::CStr::from_ptr(error)
                .to_str()
                .unwrap()
                .to_string();
            assert!(
                err.contains("expected elem_size 8"),
                "unexpected error: {err}"
            );
            crate::vec::hew_vec_free(v);
        }
    }

    #[test]
    fn wave4b_random_shuffle_i64_unique_and_short_vecs() {
        // SAFETY: allocates valid i64 vectors, clones for CoW, shuffles, and frees both.
        unsafe {
            let mut empty = crate::vec::hew_vec_new_i64();
            hew_random_shuffle_i64(&raw mut empty);
            crate::vec::hew_vec_free(empty);

            let mut v = crate::vec::hew_vec_new_i64();
            for x in [10_i64, 20, 30, 40] {
                crate::vec::hew_vec_push_i64(&raw mut v, x);
            }
            let clone = crate::vec::hew_vec_clone(v);
            hew_random_shuffle_i64(&raw mut v);
            assert_eq!(crate::vec::hew_vec_len(clone), 4);
            for (idx, expected) in [10_i64, 20, 30, 40].into_iter().enumerate() {
                assert_eq!(
                    crate::vec::hew_vec_get_i64(clone, i64::try_from(idx).unwrap()),
                    expected
                );
            }
            crate::vec::hew_vec_free(clone);
            crate::vec::hew_vec_free(v);
        }
    }
}
