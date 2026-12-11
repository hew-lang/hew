# E_ASSOC_TYPE_PROJECTION

A value was converted to a `dyn Trait<Assoc = T>` type, but its
implementation's associated type could not be worked out.

Converting a value to a trait object checks that the implementation's
associated types match the ones the `dyn` type names. The message names the
associated type that could not be read from the implementation.

## How to fix

Make sure the type implements the trait with the associated type bound
explicitly, and that the `dyn` type names the same associated type.
