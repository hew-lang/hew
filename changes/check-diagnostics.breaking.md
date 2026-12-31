### Behaviour changes

#### Compiler diagnostics

`hew_compile::check_file` and `check_program` check ownership and effects
after type checking. Clients that need the intermediate type facts can use
`check_file_with_state` or `typecheck_program`. A library still needs no
`main` to pass a check.

Use `E_LIMIT_VEC_ELEMENT` and `E_LIMIT_TARGET_COROUTINE` for vector and
target limits. A lambda actor capturing itself gives
`E_RECURSIVE_LAMBDA_ACTOR`. A direct call to its own handle gives
`E_LIMIT_LAMBDA_ACTOR_CALL`. An inherent impl on a reserved built-in type
gives `E_IMPL_RECEIVER`. Implement a local trait for the type instead.

A failed HIR contract now reports `HirInvariant` on the internal channel.
Treat a failed physical translation as a compiler error and use
`E_LIMIT_LAYOUT` for size limits. A limit exits with status 3 and an internal
error with status 4.

### Source changes

Rust clients should check `HirDiagnosticKind::channel()` and
`LowerOutput::into_result()`. Any HIR diagnostic prevents publication.
The old severity enum, unused HIR kinds and `ImportedItemKind` are gone.
Handle `VecElementLimit`, `LambdaActorCallLimit` and `RecursiveLambdaActor` when matching
`TypeErrorKind`. Use `PhysicalError::is_limit` to distinguish a representation
limit from an invariant failure. Remove matches on the unused
`CodegenError::Unsupported`, `UnsupportedAt` and `FailClosedAt` variants
and calls to the removed `CodegenError::span()`.
