### Fixed

- When a call on a generic parameter finds no method, the error suggests the
  bounds that would supply it. A misspelt bound gets that advice at the bound,
  and the calls it breaks are not reported again.
- A name used after its block, loop or match arm ends points back to where it
  was declared.
- A `machine` with an error no longer makes its constructors look wrong.
- When a closure's parameters do not match the function it is passed to, that
  error comes before the ones inside the closure.
- Reading a consumed value inside a closure no longer also advises moving it.
- A renamed trait method is one error that names both the old and the new
  method, instead of one missing and one extra.
- A variant written without its payload, such as `ActorError.Refused` or
  `Option.Some`, says what it needs and shows the form to write. These errors
  no longer show a name with `::` in it.
