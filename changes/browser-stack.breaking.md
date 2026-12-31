### Behaviour changes

**Browser stack exhaustion returns exit code 1.** If the engine exhausts
its stack before Hew's own check fires, `@hew-lang/wasm-host` now returns
`status: "exited"` and `exitCode: 1`. Check
`result.error === "StackOverflow (215)"` in place of matching a browser
message on a `"trapped"` result. The host writes the failure to stderr.
The engine has already unwound the guest, so deferred cleanup and supervisor
recovery cannot run.
