# std.net.quic

`std.net.quic` — QUIC transport for internode messaging.

Part of the [Hew](https://hew.sh) standard library. See the [std overview](../../README.md) for all modules.

## Overview

Provides multiplexed, bidirectional byte streams over QUIC/UDP connections.
QUIC connections carry multiple independent streams so that head-of-line
blocking never stalls unrelated traffic — ideal for actor supervisor chains
and distributed messaging between Hew nodes.

Backed by [Quinn](https://github.com/quinn-rs/quinn), a pure-Rust QUIC implementation.

The module exposes both blocking event handles (`on_event()`) and
non-destructive observation snapshots (`observe()`). Use queued events to wait
for lifecycle changes, and snapshots to inspect addresses, counters, telemetry,
and the last observed error without consuming anything.

## Usage

### Server

```hew,no_run
import std.net.quic;

fn main() {
    let ep = quic.new_server(":4433", .SelfSigned).expect("bind server");
    let conn = ep.accept().expect("accept connection");
    let stream = conn.accept_stream().expect("accept stream");
    let data = stream.recv().expect("receive request");
    stream.send(data).expect("send succeeds");
    stream.finish().expect("stream finishes");
    stream.close();
    conn.close();
    ep.close();
}
```

### Client

```hew,no_run
import std.net.quic;

fn main() {
    let ep = quic.new_insecure_client().expect("create client");
    let conn = ep.connect("127.0.0.1:4433", "localhost").expect("connect to server");
    let stream = conn.open_stream().expect("open stream");
    stream.send(b"hello quic").expect("send succeeds");
    let reply = stream.recv().expect("receive reply");
    println(f"Received {reply.len()} bytes");
    stream.finish().expect("stream finishes");
    stream.close();
    conn.close();
    ep.close();
}
```

## API

### Types

| Type                        | Description                                         |
| --------------------------- | --------------------------------------------------- |
| `QUICEndpoint`              | A bound UDP endpoint (client or server)             |
| `QUICConnection`            | An established connection to a remote peer          |
| `QUICStream`                | A bidirectional stream within a connection          |
| `QUICEndpointObservation`   | Snapshot of endpoint state                          |
| `QUICConnectionObservation` | Snapshot of connection state and telemetry          |
| `QUICStreamObservation`     | Snapshot of stream state                            |
| `QUICEvent`                 | An observed connection or stream state-change event |

`new_insecure_client()` and a server with `.SelfSigned` are for development. A
deployed client uses `new_client()`, which verifies the server's certificate.

### Module Functions

| Function                                         | Description                                                                            |
| ------------------------------------------------ | -------------------------------------------------------------------------------------- |
| `quic.new_client(trust, key_exchange)`           | Create a client that verifies servers; `trust` is a `tls.Trust`, `.Bundled` by default. `key_exchange: .PostQuantum` refuses servers without a post-quantum key exchange |
| `quic.new_insecure_client()`                     | Create a development client that accepts any certificate                               |
| `quic.new_server(addr, .Pem(cert_pem, key_pem))` | Bind a server endpoint with your certificate                                           |
| `quic.new_server(addr, .SelfSigned)`             | Bind a development server endpoint                                                     |

### QUICEndpoint Methods

| Method                          | Description                                  |
| ------------------------------- | -------------------------------------------- |
| `ep.connect(addr, server_name)` | Dial a remote server                         |
| `ep.accept()`                   | Accept next incoming connection              |
| `ep.close()`                    | Close the endpoint                           |
| `ep.on_event()`                 | Block until the next queued endpoint event   |
| `ep.observe()`                  | Read endpoint state without consuming events |

### QUICConnection Methods

| Method                 | Description                                    |
| ---------------------- | ---------------------------------------------- |
| `conn.open_stream()`   | Open a new bidirectional stream                |
| `conn.accept_stream()` | Accept next incoming stream from remote peer   |
| `conn.close()`         | Gracefully close connection                    |
| `conn.on_event()`      | Block until the next queued connection event   |
| `conn.observe()`       | Read connection state, counters, and telemetry |

### QUICStream Methods

| Method                    | Description                                   |
| ------------------------- | --------------------------------------------- |
| `stream.send(data)`       | Send bytes on the stream                      |
| `stream.recv()`           | Receive bytes (blocks until data available)   |
| `stream.finish()`         | Signal end-of-send without freeing the handle |
| `stream.stop(error_code)` | Abort the stream with an error code           |
| `stream.close()`          | Release the local stream handle               |
| `stream.observe()`        | Read stream counters and closure state        |

### QUICEvent Methods

| Method          | Description                                                   |
| --------------- | ------------------------------------------------------------- |
| `event.kind()`  | Return the event kind integer (see table below)               |
| `event.close()` | Release event resources early; otherwise scope exit closes it |

**Event kinds:** `0` connected · `1` disconnected · `2` stream opened ·
`3` stream closed · `-1` error.

### Observation fields

- `QUICEndpointObservation`: `local_addr`, `accepted_connections`, `last_error`
- `QUICConnectionObservation`: `local_addr`, `peer_addr`, `opened_streams`,
  `accepted_streams`, `rtt_ms`, `bytes_sent`, `bytes_received`, `closed`,
  `last_error`
- `QUICStreamObservation`: `bytes_sent`, `bytes_received`, `send_closed`,
  `recv_closed`, `last_error`
