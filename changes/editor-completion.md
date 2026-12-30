### Fixed

- Editor completion offers the members of a value, type or module after a
  half-typed name, the variants of the expected enum after a leading dot, the
  types in scope where a type is written, and a module's public names inside
  `import module.{ }`.
- Completion lists local names first, then the file's own and imported names,
  then the library's, with keywords and snippets last. Imported modules are
  offered by name.
- The compiler costs in an editor's hover belong to the code under the cursor,
  and each is listed once.
