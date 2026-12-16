# CFG-shape accept fixtures

These `.hew` sources exercise the basic-block structure of
`if`/`else`. Each compiles cleanly
through `hew build`; the resulting binary returns a value
that names which arm was taken.

| Fixture                       | Returns                | Asserts                                                                                                 |
| ----------------------------- | ---------------------- | ------------------------------------------------------------------------------------------------------- |
| `if_returns_int_constant.hew` | `7` from the taken arm | smoke: bool literal + comparison condition + arm Move into result local + join Return                   |
| `nested_if_in_let_init.hew`   | `42`                   | sequential `let r = if ...; ...` Ifs each contribute a 3-block split; the cursor monotonically advances |

These files document the source form and double as targets for manual
`hew build` runs.
