# E_PUBLISH_MISSING_INPUT

A file that the package needs to compile is excluded from the published
package.

Publishing checks that the package compiles from exactly the files it ships. A
file read during compilation, such as a module or an `include_str!` input, is
excluded by the package's file rules.

## How to fix

Include the file in the package, or stop using it.
