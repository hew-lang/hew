# std.log

Levelled text and structured JSON logging to stderr.

Import `std.log`, then call `log.info(message)` or
`log.info(message, [log.field("port", 8080)])`. `log.field` takes any value that
implements `Display`. The program's logger starts at `Info` with text output;
`log.set_level(.Debug)` and `log.set_format(.Json)` change it.

For separate settings, create a `log.Logger { level: .Debug, format: .Json }`
and call the same functions as its methods, such as `logger.info(message)`.
These functions return unit. This module does not provide automatic task or
actor tracing, telemetry propagation, or an error-discard API.

See [the module declarations](log.hew) for signatures and examples, and the
[standard library overview](../README.md) for other modules.
