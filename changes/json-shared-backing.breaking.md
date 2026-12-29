### Behaviour changes

- **An actor with a tight `#[max_heap]` can need a higher limit for JSON.** A
  `json.Value` now shares storage with the value it was read or copied from. An
  actor that receives one is charged for the array capacity the sender reserved,
  not for a compact copy, and pushing to an array that its sender still holds
  needs room for the array and the edited copy together. In one test, an actor
  that receives an array of 40 integers needs 788 bytes instead of 500, and
  1272 instead of 972 to push to it. Raise the limit if such an actor now traps.
