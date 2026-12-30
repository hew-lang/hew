### Behaviour changes

#### Numbers and text

- **An unallocatable `string.repeat` or pad traps the actor.**
  `string.repeat` and `pad_left`/`pad_right` with a length that cannot be
  allocated trap the actor with `HeapExceeded`. They used to abort the process.

#### Actors, timers and deadlines

- **A `#[max_heap]` actor is charged for results built outside its turn:**
  extern calls that return a string, bytes or a collection, `fs.read` and
  other offloaded or native I/O results, codec results, interceptor metadata,
  `split`, `lines`, regex captures and a failed `Node.peer`. A pending
  `mailbox(self, after:)` message counts as a pending send does until it is
  cancelled or delivered. A `std.deque.Deque` is charged 8 bytes per ring slot
  and a `std.encoding.protobuf.Message` 32 bytes per field plus each string's
  length, to the actor that grows it. A program near its limit can now trap
  with `HeapExceeded` where it used to run (or abort the process).

### Native, ABI and wire changes

- **Deque pushes and protobuf setters report a budget refusal.**
  `hew_deque_push_front`, `hew_deque_push_back`, `hew_proto_msg_set_string`
  and `hew_proto_msg_set_varint` are replaced by `_checked` forms that return
  `0`, or `HEAP_EXCEEDED` with the deque or message unchanged when a
  `#[max_heap]` actor cannot hold the growth. `hew_string_pad_checked` pads a
  string in one write.
- **Actor timers take a seal status slot.** `hew_actor_timer_new` and
  `hew_actor_timer_new_inline` have it as a new parameter.
- **Rust tools matching physical MIR** bind the new `failure` edge of
  `PhysicalTerminator::ExternCall`. `RuntimeSemanticContract` has
  `result_budget()` and `publishes_managed_result()` in place of
  `publishes_managed_leaf()`.
