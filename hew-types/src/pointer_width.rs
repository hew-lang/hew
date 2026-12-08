//! Language-level pointer width governing `isize` and `usize`.

/// Language-level pointer width governing `isize` and `usize`.
///
/// This is distinct from both the host compiler's own memory layout
/// (`cfg!(target_pointer_width)`) and any target ABI/data layout chosen for
/// LLVM codegen. For example, the browser sandbox VM runs inside a 32-bit
/// WebAssembly host yet executes Hew `isize` and `usize` at 64 bits with no
/// target triple.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub enum PointerWidth {
    /// 32-bit `isize` and `usize` (e.g. `wasm32` codegen targets).
    Bits32,
    /// 64-bit `isize` and `usize` (64-bit native targets and the browser VM).
    #[default]
    Bits64,
}

impl PointerWidth {
    /// Width of `isize` and `usize` in bits.
    #[must_use]
    pub const fn bits(self) -> u8 {
        match self {
            Self::Bits32 => 32,
            Self::Bits64 => 64,
        }
    }

    /// Width of `isize` and `usize` in bytes.
    #[must_use]
    pub const fn bytes(self) -> u64 {
        match self {
            Self::Bits32 => 4,
            Self::Bits64 => 8,
        }
    }
}
