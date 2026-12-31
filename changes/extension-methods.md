### Changed

- Two packages can add methods with the same name to a type. A call
  that sees both methods reports one error naming the providers.
- The new `extension_shadows_trait_method` lint warns when an extension hides a
  trait method from the type’s own package. Calls in that package still use
  the original method. Use `// hew:allow(extension_shadows_trait_method)` to
  silence the warning locally.

### Changed (breaking)

- A module using an inherent method added by a third package must import
  the module providing that method. See [the migration notes](extension-methods.breaking.md).
- Rust hosts matching `LintId` or `MethodSelection` exhaustively need new
  arms. See [the migration notes](extension-methods.breaking.md).
- A program that replaces a prelude impl, such as `Display` for `bool`, no
  longer changes standard library code that names the type itself. Generic
  library code used with the type still picks the replacement.
  See [the migration notes](extension-methods.breaking.md).
