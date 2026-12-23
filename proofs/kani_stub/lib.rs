//! The Kani interface the proof harnesses use, without its semantics, so that
//! `check_hosts.py` type-checks harness code with plain rustc. `cargo kani`
//! supplies the real crate and is the only thing that proves anything.

pub use kani_macros::{proof, should_panic, stub, stub_set, unwind, use_stub_set, Arbitrary};

/// Types Kani has symbolic values of.
pub trait Arbitrary {
    fn any() -> Self;
}

macro_rules! arbitrary {
    ($($ty:ty),*) => {
        $(impl Arbitrary for $ty {
            fn any() -> Self {
                loop {}
            }
        })*
    };
}
arbitrary!(bool, char, u8, u16, u32, u64, u128, usize);
arbitrary!(i8, i16, i32, i64, i128, isize, f32, f64);

impl<T: Arbitrary> Arbitrary for Option<T> {
    fn any() -> Self {
        loop {}
    }
}

impl<T: Arbitrary, const N: usize> Arbitrary for [T; N] {
    fn any() -> Self {
        loop {}
    }
}

pub fn any<T: Arbitrary>() -> T {
    T::any()
}

pub fn assume(_: bool) {}

#[macro_export]
macro_rules! cover {
    () => {};
    ($condition:expr $(, $message:literal)?) => {
        let _: bool = $condition;
    };
}
