### Source changes

#### Standard library API

**HTTP.** A content type is a `mime.ContentType`: `.Text`, `.Html`, `.Json`,
`.Bytes` or `.Other("image/png")`.

| Before                                                  | Now                                                                   |
| ------------------------------------------------------- | --------------------------------------------------------------------- |
| `http.listen_with(addr, limits)`                        | `http.listen(addr, .Some(limits))`                                    |
| `request.body("")`, `request.body("utf-8")`             | `request.body()`                                                      |
| `request.respond(200, "image/svg+xml", body)`           | `request.respond(200, body, .Other("image/svg+xml"))`                 |
| `request.respond_text(200, body)`                       | `request.respond(200, body)`                                          |
| `request.respond_json(200, body)`                       | `request.respond(200, body, .Json)`                                   |
| `request.respond_stream(200, "text/plain")`             | `request.respond_stream(200)`                                         |
| `client.get_string(url)?`                               | `let response = client.get(url)?;`, then `response.body()?`           |
| `client.post_string(…)`, `client.request_string(…)`     | `client.post(…)`, `client.request(…)`, then `body()`                  |
| `client.post(url, "application/json", body)`            | `client.post(url, body, .Json)`                                       |
| `codec.build_get(host, path)`                           | `codec.build_request("GET", host, path)`                              |
| `codec.build_response(200, "text/css", s)`              | `codec.build_response(200, s, .Other("text/css"))`                    |
| `codec.response_text(200, s)`, `codec.response_json(…)` | `codec.build_response(200, s)`, `codec.build_response(200, s, .Json)` |

**SMTP.** One connection type and one `send`.

| Before                                         | Now                                                      |
| ---------------------------------------------- | -------------------------------------------------------- |
| `smtp.connect_tls(host, port, user, password)` | `smtp.connect(host, port, user, password, .ImplicitTls)` |
| `conn.send_html(from, to, subject, body)`      | `conn.send(from, to, subject, body, .Html)`              |
| `smtp.send(…)`, `smtp.send_html(…)`            | `smtp.connect(…)`, then `conn.send(…)`                   |

**WebSocket.** `conn.send` takes a `websocket.Message`.

| Before                                    | Now                                           |
| ----------------------------------------- | --------------------------------------------- |
| `ws.send_text(s)`, `ws.send_binary(data)` | `ws.send(.Text(s))`, `ws.send(.Binary(data))` |
| `ws.recv_timeout(3s)`                     | `ws.recv(timeout: 3s)`                        |

**TCP.** `net.connect_timeout(addr, 2s)` is `net.connect(addr, timeout: 2s)`.
A limit that has already passed returns `TimedOut`, not `InvalidArgument`.

**QUIC.**

| Before                                            | Now                                                   |
| ------------------------------------------------- | ----------------------------------------------------- |
| `quic.new_client()`                               | `quic.new_insecure_client()` for a self-signed server |
| `quic.new_client_with_ca(pem)`                    | `quic.new_client(.Pem(pem.to_bytes()))`               |
| `quic.new_server(addr)`                           | `quic.new_server(addr, .SelfSigned)`                  |
| `quic.new_server_with_tls(addr, cert, key)`       | `quic.new_server(addr, .Pem(cert, key))`              |
| `stream.send_string(s)`                           | `stream.send(s.to_bytes())`                           |
| `stream.recv_string()`                            | `utf8.decode(stream.recv()?)`                         |
| `stream.send_timeout(data, d)`, `recv_timeout(d)` | `stream.send(data, timeout: d)`, `recv(timeout: d)`   |

**Processes.**

| Before                                         | Now                               |
| ---------------------------------------------- | --------------------------------- |
| `process.start_with_options(command, options)` | `process.start(command, options)` |
| `command.output_with_options(limits, options)` | `command.output(limits, options)` |

**Files.** The data decides between text and bytes.

| Before                                                | Now                                             |
| ----------------------------------------------------- | ----------------------------------------------- |
| `fs.write_bytes(path, data)`                          | `fs.write(path, data)`                          |
| `fs.create_private(path, data)`                       | `fs.create_new(path, data)`                     |
| `fs.mkdir_mode(path, mode)`, `fs.mkdir_private(path)` | `fs.mkdir(path, .Some(mode))`, `.Some(0o700)`   |
| `fs.symlink_metadata(path)`                           | `fs.metadata(path, follow_links: false)`        |
| `path.exists(p)`, `path.is_file(p)`, `path.is_dir(p)` | `fs.exists(p)`, `fs.is_file(p)`, `fs.is_dir(p)` |

### Behaviour changes

- `quic.new_client()` verifies the server's certificate against the bundled
  public authorities. It used to accept any certificate, so a program that is
  not changed fails to connect to a self-signed server.
- A child that could not start reports `process: could not launch …`.

### Native, ABI and wire changes

| Before                                                     | Now                                                  |
| ---------------------------------------------------------- | ---------------------------------------------------- |
| `hew_process_start_with_options`                           | `hew_process_start`, with a last argument `group`    |
| `hew_quic_new_client_with_ca(pem)`                         | `hew_quic_new_client(trust, pem)`                    |
| `hew_quic_new_client()`                                    | `hew_quic_new_insecure_client()`                     |
| `hew_tcp_connect_timeout`, `hew_async_tcp_connect_timeout` | the request deadline of `hew_async_tcp_connect`      |
| `hew_async_smtp_connect_tls`, `hew_async_smtp_send_html`   | a `security` or `html` argument                      |
| `hew_path_exists`, `hew_path_is_dir`, `hew_path_is_file`   | `hew_file_exists`, `hew_fs_is_dir`, `hew_fs_is_file` |

`hew_file_append` takes bytes. The one-shot `hew_async_smtp_send_once` and
`hew_async_smtp_send_html_once` are gone.
