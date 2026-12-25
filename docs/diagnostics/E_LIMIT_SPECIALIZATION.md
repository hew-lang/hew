# E_LIMIT_SPECIALIZATION

A generic function would need an unbounded number of versions.

Generic functions are compiled once per set of type arguments. A function that
calls itself with a larger type each time, such as `(x, x)`, would need a new
version for every call depth, so the compiler stops at a fixed limit. A function
that calls itself with its argument's associated type is refused too, even when
nothing calls it: `walk(node.next())` needs `N.Next`, then `N.Next.Next`, and so
on. Wrapping the value first, as in `walk(Wrap { inner: node.next() })`, grows
the same way. A long chain of different functions does not.

A call is refused when it leads to one of these:

- a type argument that nests more than 64 levels deep or has more than 1024
  parts;
- more than 1024 versions of generic functions, where a generic actor counts as
  one and each of its handlers and methods as another;
- a trait proof that needs more nested proofs than a type 64 levels deep does.

The error names the call that starts it and the functions on the way. The check
starts at each call whose types are all known, also in a function that nothing
calls. Inside a generic function that nothing calls, a call that passes on a type
parameter is not checked for size.

The whole program has limits of its own, each 1024: versions of generic actors,
of their handlers and methods, of closures, of generic function values, and of
the hand-written `clone`, `eq`, `hash`, `fmt` and `close` methods that stored
values need. A type nested too deep inside a function body is refused as well.
These errors name a declaration instead of a call.

## Example

```hew,compile_fail
fn depth<T>(x: T, n: i64) -> i64 {
    if n == 0 { return 0; }
    depth((x, x), n - 1)
}

fn main() {
    println(depth(1, 3));
}
```

## How to fix

Keep the type the same across recursive calls, for example by collecting values
in a `Vec`. To recurse through an associated type, write the recursion as a
method of the trait, which runs one body per type.

```hew
trait Node {
    type Next: Node;
    fn next(self) -> Self.Next;
    fn walk(self, n: i64) -> i64 {
        if n == 0 { 0 } else { 1 + self.next().walk(n - 1) }
    }
}

type Ring { n: i64; }
impl Node for Ring {
    type Next = Ring;
    fn next(self) -> Ring { Ring { n: self.n + 1 } }
}

fn main() {
    println(Ring { n: 0 }.walk(3));
}
```
