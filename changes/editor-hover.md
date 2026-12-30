### Fixed

- Editor hover describes the name under the cursor instead of the expression
  around it: variants and bindings in patterns, `.Ok` and `.Err`, constants,
  type parameters, traits, modules, and the names in an import. Signatures show
  their `self` receiver and generic parameters with their bounds, and a type
  lists its fields and variants in the order it declares them.
- Hover shows nothing for a name whose type the compiler could not determine,
  instead of `<unknown>` and an internal note.
- Go to definition and rename no longer land on a field's name written in a
  comment beside its declaration.
- Semantic colouring in editors tells modules, fields, enum variants, methods,
  parameters and type parameters apart from variables, functions and types, and
  colours the code inside an f-string.
- `hew doc` and `hew explain` show the `self` receiver of the methods the
  compiler provides, as they do for every other method.
