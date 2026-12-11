# E_UNSAFE_REQUIRED

An operation that the compiler cannot check for safety was used outside an
`unsafe` block.

Reading through a raw pointer such as `*mut u8` can touch freed or invalid
memory. Hew allows it only inside `unsafe { ... }`, where the program takes
responsibility for the pointer being valid.

## Example

```hew,compile_fail
extern "C" {
    fn malloc(size: usize) -> *mut u8;
}

fn main() {
    let pointer = unsafe { malloc(8) };
    let first = *pointer;
}
```

## How to fix

Keep raw pointers inside `unsafe` blocks and foreign calls, and convert the
data to ordinary Hew values as soon as possible.
