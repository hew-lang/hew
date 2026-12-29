### Source changes

- **A trait method with a `where Self: ..` clause needs the bound on the `dyn`
  type.** With `fn shout(self) -> i64 where Self: Send;` in `Shout`, calling
  `shout` on a `dyn Shout` is `E_TRAIT_BOUND`, whichever value it holds. Name
  the bound in the type: `dyn (Shout + Send)`. A type that does not satisfy the
  clause can become a `dyn Shout` again, for the trait's other methods.
- **A call answers for the conditions of the impl it runs.** With
  `impl<T: Shown> Display for Wrap<T>`, a method call or a generic call that
  uses the impl for a `Wrap<Plain>` is `E_TRAIT_BOUND` at that call. Some of
  these passed `hew check` and failed later in the build. Implement the bound
  for the type argument.
- **`hew check` refuses a call that needs more than 1,024 versions of generic
  actors, or of generic actor methods** (`E_LIMIT_SPECIALIZATION`). Only
  `hew build` refused them. Give an intermediate actor a concrete type.

### Behaviour changes

- A wait in `#[nowait]` code, or in a callback that must not wait, has the code
  `E_NOWAIT_SUSPENDS`. It was reported as a general invalid operation.
  Update scripts that match the code.
- An output path that cannot be written is reported as
  ``error[E_CODEGEN_ENV]: cannot write `path`: ..``, naming the path.

### Native, ABI and wire changes

- **Rust crates** that match every variant handle
  `hew_types::error::TypeErrorKind::NowaitSuspends` and
  `hew_types::ClassError::ImplConditionUnmet`.
- **Rust crates** that read `SemVtable::slots` match a slot by its `slot`
  field, not by its position: a method that the trait object cannot call has no
  entry.
