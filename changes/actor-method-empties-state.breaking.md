### Behaviour changes

- A private actor method that can fail with a state field moved out no longer
  lets its caller carry on with the field empty. A `handle` block, a deferred
  action or an `#[on(crash)]` hook could read the empty value, and the next
  assignment closed it a second time. The compiler refuses these programs, as
  it already did when the move was written in the handler itself. Assign the
  field in the `handle` block, prepare the replacement before the move so that
  nothing can fail in between, or hold the field as an `Option` and use
  `take()`.
