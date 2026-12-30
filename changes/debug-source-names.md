### Fixed

- `hew debug` finds the checkout's debugger scripts when a debug compiler
  lives in an external Cargo target directory. LLDB's `hew-break` and
  `hew-break-receive` resolve qualified source names in the program.
- Native panic traces distinguish function declarations from the failure
  site. `HEW_BACKTRACE=full` includes the addresses of named frames and the
  image base for `hew debug symbolize`.
- An unsupported `hew build -g --split-debug` on macOS or Windows leaves
  the previous executable intact.
