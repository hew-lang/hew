### Behaviour changes

#### Standard library

**An error's text starts with its variant's name.** Every error enum in `std`
now prints as `Variant: detail`, which a third of them already did. A program
that compares or searches this text should `match` on the variant instead. A few
examples:

| Before                                            | After                                  |
| ------------------------------------------------- | -------------------------------------- |
| ``invalid number literal: `12x` ``                | ``Invalid: `12x` is not a number``     |
| `stream.pipe: invalid capacity -1 (must be >= 0)` | `InvalidCapacity: -1 (must be >= 0)`   |
| `HTTP connect failed: …`                          | `Connect: …`                           |
| `encrypt key must be 32 bytes`                    | `InvalidKey: the key must be 32 bytes` |
| `InvalidArgument(net.connect: …)`                 | `InvalidArgument: net.connect: …`      |
| `route not found`                                 | `NotFound: no route matches`           |

The details that `msgpack.MsgpackError`, `path.PathError`, `smtp.SmtpError`,
`process.ProcessError` and `template.TemplateError` carry no longer repeat the
module's name. `cli.ParseError` keeps its wording, because a program prints it
to the people who run it.
