# E_UNDEFINED_TYPE

A type or trait name is not declared anywhere in scope.

Type names in annotations, `impl` blocks, trait bounds and record literals
must refer to a declared `type`, `enum`, `trait` or actor, a built-in type, or
one brought in with `import`. The name may be misspelled, or the module that
declares it may not be imported.

## Example

```hew,compile_fail
type Point { x: i64; y: i64; }

fn origin() -> Piont {
    Point { x: 0, y: 0 }
}

fn main() {
    println(origin().x);
}
```

## How to fix

Spell the name as declared, or import the module that declares it.

```hew
type Point { x: i64; y: i64; }

fn origin() -> Point {
    Point { x: 0, y: 0 }
}

fn main() {
    println(origin().x);
}
```
