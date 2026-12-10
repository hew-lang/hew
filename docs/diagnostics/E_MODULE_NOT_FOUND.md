# E_MODULE_NOT_FOUND

An imported module was not found.

`import a.b` looks for `a/b.hew` next to the importing file, then in the
package's dependencies and the standard library. The message lists where it
looked.

## How to fix

Check the spelling and the file's location. For a package, add it with `hew
add`. For the standard library, check the module name in the standard library
reference.
