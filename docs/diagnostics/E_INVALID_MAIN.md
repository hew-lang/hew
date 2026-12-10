# E_INVALID_MAIN

`[package] main` does not name a file inside the package.

`main` is the path of the program's entry file, relative to `hew.toml`, with
`/` between directories. It cannot be absolute or leave the package.

## How to fix

Point `main` at a file inside the package.

```toml
[package]
name = "app"
version = "0.1.0"
main = "src/main.hew"
```
