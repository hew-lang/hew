# E_NO_MANIFEST

The command needs a package, and there is no `hew.toml` here.

`hew build`, `hew check` and other package commands look for `hew.toml` in the
current directory and then in each parent. None of them has one.

## How to fix

Run the command inside a package, name the directory with `hew -C DIR`, or
pass a `.hew` file to the commands that accept one. `hew init` creates a
package in the current directory.
