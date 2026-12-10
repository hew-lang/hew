# E_CONTEXT_VARIANT_AMBIGUOUS

A `.Variant` shorthand could belong to more than one imported type.

The shorthand `.Ready` is looked up in the type the context expects. When that
type could be one of several imported types with the same name, the compiler
cannot choose.

## How to fix

Name the variant with its type, qualified by its module if needed, such as
`jobs.Status.Ready`, or annotate the binding.
