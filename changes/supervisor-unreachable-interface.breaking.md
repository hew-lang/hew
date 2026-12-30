### Native, ABI and wire changes

- **Circuit breakers are gone from the runtime.** No Hew program could
  configure one. The statics `HEW_CIRCUIT_BREAKER_CLOSED`, `_OPEN` and
  `_HALF_OPEN` are removed from the C header, and Hew Observe's trace events no
  longer include `supervisor_circuit_open`, `supervisor_circuit_half_open` and
  `supervisor_circuit_close`, which nothing could emit. Drop them from any
  `switch` over event types.
- **Rust crates on `hew_runtime::supervisor`** lose the functions that built a
  supervisor by hand (`hew_supervisor_new`, `hew_supervisor_add_child_*`,
  `hew_supervisor_set_child_*`, `HewChildSpec`, the role asks and
  `hew_actor_set_state_clone`). Their C symbols were already removed in 0.15.0. Declare
  the supervisor in Hew.
