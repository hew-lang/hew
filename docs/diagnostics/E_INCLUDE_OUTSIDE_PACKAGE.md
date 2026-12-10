# E_INCLUDE_OUTSIDE_PACKAGE

A compile-time include points outside the package.

`include_str!`, `include_bytes!` and `embed!` may read only files inside the
package that contains the source file: the nearest directory with a `hew.toml`,
or the source file's own directory for a standalone file. Absolute paths and
paths that climb out with `..` are refused, so a build never depends on files
that are not shipped with the package.

## Example

```hew,compile_fail
const SECRET: string = include_str!("/etc/hostname");

fn main() {
    println(SECRET);
}
```

## How to fix

Copy the file into the package and include it by a relative path. To read a
file outside the package, read it at run time with `std.fs`.
