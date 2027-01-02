//! The contract between a wasm side module (`hew build --target wasm32-wasi
//! --link=dynamic`), the shared runtime module it imports from, and the host
//! that links the two at load time.

/// Custom section naming the runtime build a module belongs to. The runtime
/// module carries it, a side module records the one it was checked against,
/// and a loader refuses a pair that differs.
pub const RUNTIME_SECTION: &str = "hew.runtime";

/// Optional browser stack probes. A little-endian u32 gives the largest
/// local count in a body, so the host can probe more often for wide frames.
pub const STACK_SECTION: &str = "hew.stack";

/// Whether importing `name` lets a program wait for the network. The host runs
/// such a program with JavaScript promise integration, on a stack of its own.
#[must_use]
pub fn uses_net(name: &str) -> bool {
    name.starts_with("hew_http_server_new") || name == "hew_async_http_send"
}

/// The runtime module's file name beside the WASI archives.
pub const RUNTIME_MODULE: &str = "hew_runtime.wasm";

/// `env` imports of a side module that the loader supplies itself rather
/// than from the runtime module's exports.
pub const LOADER_PROVIDED: [&str; 5] = [
    "memory",
    "__indirect_function_table",
    "__memory_base",
    "__table_base",
    "__stack_pointer",
];

/// Runtime module exports the loader itself uses: an allocator for a side
/// module's static data, the constructors, and the shadow stack pointer.
pub const LOADER_EXPORTS: [&str; 4] = ["malloc", "free", "__wasm_call_ctors", "__stack_pointer"];

/// C symbols LLVM lowers generated code to on wasm32: 128-bit integer
/// arithmetic, compiler-rt helpers, the libm calls behind float intrinsics,
/// and the C library entry points codegen names directly. The runtime module
/// exports those it defines; a side module importing one it lacks is refused
/// at build time.
pub const C_EXPORTS: [&str; 64] = [
    "abort",
    "memcmp",
    "memcpy",
    "memmove",
    "memset",
    "__ashlti3",
    "__ashrti3",
    "__divmodti4",
    "__divti3",
    "__fixdfti",
    "__fixsfti",
    "__fixunsdfti",
    "__fixunssfti",
    "__floattidf",
    "__floattisf",
    "__floatuntidf",
    "__floatuntisf",
    "__lshrti3",
    "__modti3",
    "__multi3",
    "__muloti4",
    "__powidf2",
    "__powisf2",
    "__udivmodti4",
    "__udivti3",
    "__umodti3",
    "acos",
    "asin",
    "atan",
    "atan2",
    "cbrt",
    "cos",
    "cosh",
    "exp",
    "exp2",
    "expm1",
    "fma",
    "fmax",
    "fmin",
    "fmod",
    "hypot",
    "log",
    "log10",
    "log1p",
    "log2",
    "pow",
    "round",
    "sin",
    "sinh",
    "tan",
    "tanh",
    "acosf",
    "asinf",
    "atan2f",
    "atanf",
    "cosf",
    "expf",
    "fmaf",
    "fmodf",
    "logf",
    "powf",
    "roundf",
    "sinf",
    "tanf",
];

/// `module` with a custom section appended.
#[must_use]
pub fn with_custom_section(mut module: Vec<u8>, name: &str, payload: &[u8]) -> Vec<u8> {
    let mut body = Vec::with_capacity(name.len() + payload.len() + 5);
    write_leb128(&mut body, name.len());
    body.extend_from_slice(name.as_bytes());
    body.extend_from_slice(payload);
    module.push(0);
    write_leb128(&mut module, body.len());
    module.extend_from_slice(&body);
    module
}

fn write_leb128(out: &mut Vec<u8>, mut value: usize) {
    loop {
        let byte = u8::try_from(value & 0x7f).expect("seven bits fit in a byte");
        value >>= 7;
        if value == 0 {
            out.push(byte);
            return;
        }
        out.push(byte | 0x80);
    }
}
