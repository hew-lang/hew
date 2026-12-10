# E_PUBLISH_MISSING_GENERATED

Generated source is excluded from the published package.

Packages ship the output of their `[[generate]]` steps, because registry
packages never run generators. The output directory is excluded by the
package's file rules.

## How to fix

Include the generator's output directory in the package.
