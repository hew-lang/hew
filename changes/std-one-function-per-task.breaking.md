### Source changes

#### Standard library API

**One function per task, with the variant as an argument.** The functions on the
left are gone:

| Before                                                 | Now                                                        |
| ------------------------------------------------------ | ---------------------------------------------------------- |
| `hash.sha256(data)`                                    | `hash.digest(data)`                                        |
| `hash.sha384(data)`, `hash.sha512(data)`               | `hash.digest(data, .Sha384)`, `hash.digest(data, .Sha512)` |
| `hash.hmac_sha256(key, data)`                          | `hash.hmac(key, data)`                                     |
| `compress.gzip_compress(data)`                         | `compress.compress(data, .Gzip)`                           |
| `compress.gzip_decompress(data, limit)`                | `compress.decompress(data, .Gzip, limit)`                  |
| `compress.zlib_…`, `compress.deflate_…`                | the same functions with `.Zlib` or `.Deflate`              |
| `base64.encode_url(data)`                              | `base64.encode(data, .UrlSafe)`                            |
| `hex.encode_upper(data)`                               | `hex.encode(data, .Upper)`                                 |
| `password.hash_custom(text, cost)`                     | `password.hash(text, cost)`                                |
| `fmt.to_hex(n)`, `fmt.to_octal(n)`, `fmt.to_binary(n)` | `fmt.to_base(n, .Hex)`, `.Octal`, `.Binary`                |
| `mime.is_text(t)`, `mime.is_image(t)`, …               | `mime.kind(t) == .Text`, `.Image`, …                       |
| `csv.parse_no_headers(text)`                           | `csv.parse(text, headers: false)`                          |
| `csv.parse_file(path)`                                 | `csv.parse(fs.read(path)?)`; `CsvError.Io` is gone         |

**`jwt.decode` takes the policy, and the `validate` functions are gone.**
`decode_with_policy(token, secret, algorithm, issuer, audience)` and
`validate_with_policy` become:

```hew
let policy = jwt.Policy { issuer: "login", audience: "api" };
let claims = jwt.decode(token, secret, .Hs256, .Some(policy))?;
```

Where only the answer matters, use `jwt.decode(…).is_ok()`.

**`std.encoding.binary` takes the byte order as an argument.** The `_le` and
`_be` functions become `.Little` and `.Big`:

| Before                                                                         | Now                                                           |
| ------------------------------------------------------------------------------ | ------------------------------------------------------------- |
| `binary.put_u16_le(v)` and the other `put_` widths                             | `binary.put(v as u16, .Little)`                               |
| `binary.get_u16_le(buf)` and the other `get_` widths                           | `binary.read<u16>(buf, 0, .Little)`, which returns a `Result` |
| `binary.read_uint_be(data, at, width)`, `read_int_be`, `put_uint_be(v, width)` | the same name without `_be`, with `.Big` as the last argument |
| `binary.read_f32_le(data, at)`                                                 | `binary.read<f32>(data, at, .Little)`, an `f32`               |
| `binary.put_f32_le(v)`                                                         | `binary.put(v as f32, .Little)`                               |

`read` returns the type it is asked for, so a `u16` field is a `u16` and not an
`i64`. Where the type is known, as in `let port: u16 = binary.read(data, 0, .Big)?`,
it needs no `<u16>`.

**`std.log` has enums for levels and formats, one `field`, and methods on
`Logger`.**

| Before                                                  | Now                                                                |
| ------------------------------------------------------- | ------------------------------------------------------------------ |
| `log.DEBUG`, `log.JSON`, …                              | `log.Level.Debug`, `log.Format.Json`, …; usually `.Debug`, `.Json` |
| `log.setup()`                                           | nothing, or `log.set_level(.Info)`                                 |
| `log.info_with(msg, fields)`                            | `log.info(msg, fields)`                                            |
| `log.field_int(key, n)`, `field_float`, `field_bool`    | `log.field(key, n)`                                                |
| `log.new_logger(level, format)`                         | `log.Logger { level: .Debug, format: .Json }`                      |
| `log.logger_info(logger, msg, fields)`                  | `logger.info(msg, fields)`                                         |
| `log.logger_level(logger)`, `log.logger_format(logger)` | `logger.level`, `logger.format`                                    |

### Behaviour changes

#### Standard library API

**`markdown.to_html` is safe by default.** It removes raw HTML and unsafe links,
as `to_html_safe` did, and `to_html_safe` is gone. For Markdown that the
program's own authors wrote, keep the old output with
`markdown.to_html(text, .Trusted)`.

**`std.log` writes `Info` messages by default.** Before, a program that never
called `log.setup()` or `log.set_level` logged nothing. Call
`log.set_level(.Error)` to keep it quiet.

**A binary32 field may be infinite or NaN.** `binary.read<f32>` returns such a
value, where `read_f32_le` refused it with `NonFinite`; that error is gone. An
`f64` that is too large for `as f32` becomes infinite. Check `is_finite()` on the
value as an `f64` where the format forbids these.
