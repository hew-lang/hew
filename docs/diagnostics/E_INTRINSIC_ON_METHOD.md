# E_INTRINSIC_ON_METHOD

`#[intrinsic(...)]` was placed on a method instead of a free function.

Intrinsics bind standard-library declarations to operations built into the
compiler, and are only available to the standard library. Within it, an
intrinsic must be a free function.

## How to fix

Remove the attribute from programs and packages. In the standard library,
declare the intrinsic as a free function and call it from the method.
