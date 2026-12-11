# E_RAW_POINTER_OP

A raw pointer was dereferenced inside `unsafe`, which this compiler does not
support yet.

This is a compiler limitation: the operation is valid Hew, but the compiler
cannot translate it. It is reported as `compiler limitation:` and `hew check`
exits with code 3.

## Example

```hew,compile_fail
extern "C" {
    fn malloc(size: usize) -> *mut u8;
}

fn main() {
    let pointer = unsafe { malloc(8) };
    let first = unsafe { *pointer };
}
```

## How to fix

Pass the pointer to a foreign function that reads or writes the memory, and
work with the values it returns.
