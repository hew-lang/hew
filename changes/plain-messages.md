### Changed

- Actor messages carrying plain composite types (structs, tuples, enums, and arrays of plain fields) no longer emit a no-op managed-storage visitor or run a three-phase `ValueTransfer` when neither actor declares `#[max_heap]`, cutting ask instruction count on plain-struct workloads by ~6.8%.
- Untimed local one-way `mailbox(...)` submissions no longer allocate a `RequestState` or start a `HewNativeReply` on void handlers, and `tracing::for_send` no longer mints trace identifiers while tracing is disabled, cutting fire-and-forget send instructions by ~8.5%.
