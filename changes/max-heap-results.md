### Changed (breaking)

- `string.repeat` and `pad_left`/`pad_right` with a length that cannot be
  allocated trap the actor with `HeapExceeded` instead of aborting the process.
- A `#[max_heap]` actor counts extern string, bytes and collection results,
  offloaded and native I/O results, codec results, interceptor metadata,
  `split`, `lines`, regex captures and a pending `mailbox(self, after:)`
  message against its budget, so a program near its limit can trap where it
  used to run.
- A `#[max_heap]` actor pays for the ring a `std.deque.Deque` grows and the
  fields a `std.encoding.protobuf.Message` holds, in state or in a local. A
  push or set it cannot hold traps the actor with `HeapExceeded`; both grew
  without limit before.
- The C ABI's `hew_deque_push_front`, `hew_deque_push_back`,
  `hew_proto_msg_set_string` and `hew_proto_msg_set_varint` are now
  `_checked` forms that return `0`, or `HEAP_EXCEEDED` with the deque or
  message unchanged when a `#[max_heap]` actor cannot hold the growth.

### Fixed

- A `#[max_heap]` actor that cancels a `mailbox(self, after:)` timer gets its
  message back in its budget. The cancelled message stayed counted, so a later
  string of a different length could trap with `HeapExceeded`, and one of the
  same length went uncounted.
- `"ab".repeat(n)` and `pad_left`/`pad_right` with a huge length trap the
  actor with `HeapExceeded` instead of aborting the process, and repeat writes
  its result once at its final length. On WASI a count past the address space
  used to give an empty string.
- A `#[max_heap]` actor no longer aborts the whole process when it drops a
  value from `split`, `lines`, regex captures, `os.env`, `path.join`,
  `fs.read`, an extern call, a codec such as `json.decode`, a failed
  `Node.peer`, or `call.meta` in an interceptor, or when it encodes, formats
  or hashes a map or set it holds. Those values now count against its
  budget, and a refusal traps only that actor.
- A `#[max_heap]` actor can hold any `#[opaque]` handle, generic or not: a
  socket, file, regex pattern, URL, child process, signing key, stream pair,
  `Publication<A>` lease or a package's own FFI type, also inside a closure.
  Spawning one used to fail with a bare `HeapExceeded` in the spawning code.
  A read in such an actor, from TCP, TLS, QUIC, a pipe or a file stream,
  takes at most what the actor can hold, so a reader that keeps one chunk
  live at a time drains any stream on a small budget.
- `pad_left` and `pad_right` write their result once, so a `#[max_heap]`
  actor needs room only for the padded string, as with `repeat`. They needed
  room for the padding twice over.
- In the browser sandbox, a pending `mailbox(self, after:)` message counts
  against a `#[max_heap]` actor's budget from when it is armed, as it does
  natively, so an actor that keeps arming timers traps at the same point.
