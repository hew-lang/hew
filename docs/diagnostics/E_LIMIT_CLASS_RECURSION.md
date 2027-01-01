# E_LIMIT_CLASS_RECURSION

A type contains itself at a larger type argument, so its ownership cannot be
decided.

To know whether a type can be copied and how to release it, the compiler looks
through its fields. When a generic type reaches itself with a growing argument,
such as `Root<T>` holding `Root<Vec<T>>`, that search never ends. The larger
argument can also come from an associated type, such as a `Root<T>` holding a
`T.Next` that is `Root<Vec<T>>`.

## How to fix

Hold the recursive part at the same type argument, or break the recursion with
a non-generic type.
