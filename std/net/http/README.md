# std.net.http

HTTP client and server helpers. The package contains the inbound server at
`std.net.http.server` and outbound requests at `std.net.http.client`.

[`std.net.http.router`](router/README.md) provides pure Hew method/path routing
with typed route values and fallible named-parameter extraction. Pass either
server API's method and raw target to the same table.

## Serve requests

`server.incoming()` yields each request in turn. It takes over the server, and
it ends when the program is asked to stop. On Ctrl-C or SIGTERM this server
finishes the current request, leaves the loop and returns from `main`:

```hew,no_run
import std.net;
import std.net.http.server as http;

fn main() fails net.NetError {
    let server = http.listen(":8080")?;
    println("Listening on http://localhost:8080");
    for req in server.incoming() {
        req.respond(200, f"Hello from {req.path()}") handle error {
            println(f"could not reply: {error}");
        };
    }
}
```

Use `server.accept()` to take one request, or to keep the server value for
`stop_accepting()`. A shutdown request makes `accept` return
`NetError.Cancelled`.

## Send and receive bytes

A body is text or `bytes` in both directions. `body()` reads it as text and
returns an error when it is not UTF-8. `body_bytes()` reads any body.

```hew,no_run
import std.fs;
import std.net.http.client;

fn resize(path: string) fails client.HttpError {
    let image = fs.read_bytes(path).expect("read the image");
    let reply = client.post("http://localhost:8080/resize", image, .Other("image/png"))?;
    fs.write("small.png", reply.body_bytes()?).expect("save the image");
}

fn main() {
    resize("photo.png").expect("resize the image");
}
```

On the server, `request.body_bytes()` reads an upload, and
`request.respond(200, image, .Other("image/png"))` sends one. A response is
plain text unless you name its content type. Each of these holds the whole body
in memory and refuses one over 10 MiB.

## Send a body as a stream

Give a request a stream of `bytes` to send a body of any length. The client
reads it no faster than the server takes it:

```hew,no_run
import std.net.http.client;
import std.stream;

fn main() fails dyn Error {
    let backup = stream.open("backup.zip")?;
    let reply = client.post("https://example.com/backups", backup, .Other("application/zip"))?;
    println(reply.status());
}
```

The stream can also be a `stream.pipe`, a generator through
`stream.from_generator`, or another response's `body_stream()`. Here the
request's `timeout:` covers the whole upload. A stream that fails gives the
request up, which returns `HttpError.BodyFailed`. A server that answers with a
redirect or an error before it has the whole body isn't sent the rest. In a web
page, the browser holds the whole body before it sends it.

A server streams with `request.respond_stream(200, .Other("application/zip"))`.
It returns a sink that takes text or `bytes`, and
`stream.forward(stream.open("backup.zip")?, sink)?` sends a file.

## Read a response as it arrives

A request returns once the response's status and headers are here. `body()` and
`body_bytes()` then wait for the whole body, and the response keeps it for later
calls. `body_stream()` reads a body of any length in pieces, and the peer sends
no faster than the program reads:

```hew,no_run
import std.net.http.client;

fn size(url: string) -> i64 fails client.HttpError {
    let response = client.get(url, timeout: 10s)?;
    var size = 0;
    for chunk in response.body_stream()? {
        size += chunk.expect("read the body").len();
    }
    size
}

fn main() {
    println(size("https://example.com/backup.tar").expect("download"));
}
```

A `timeout:` on the request covers the wait for the headers only. Give `body()`
and `body_bytes()` one of their own. In a stream, a connection that breaks or a
read that runs out of time is the last item, an `Err(fs.IoError)`.

The stream owns the body, so later reads of that response's body return
`HttpError.BodyTaken`. Closing the response or the stream, which leaving its
scope does, gives up the rest of the body and its connection. Read or close
every response: until then a server may wait to send the rest.

## Bound a server and drain accepted requests

`http.listen(addr)` serves up to 1024 connections and leaves extra clients in
the TCP backlog. It allows 30 seconds for each request head and another 30
seconds for its body. It sets no absolute connection age.

Pass `http.Limits` to `http.listen` to apply a policy from the first connection. A limited
listener closes excess connections immediately. You can reuse the same
`Limits` value for more than one listener.

```hew,no_run
import std.net;
import std.net.http.server as http;

fn serve_once(addr: string) fails net.NetError {
    let limits = http.Limits {
        max_connections: 64,
        request_timeout: 3s,
        max_connection_age: .Some(15s),
    };
    let server = http.listen(addr, .Some(limits))?;
    let request = server.accept()?;
    server.stop_accepting();
    request.respond(200, "Finished")?;
}

fn main() {
    serve_once("127.0.0.1:8080").expect("serve one request");
}
```

Choose 1 to 1024 connections and positive durations. Each timeout rounds
up to the next whole millisecond. `max_connection_age` starts at TCP
acceptance and includes keep-alive requests, handler time and response
writes. Use `.None` to omit this deadline. Expiry can interrupt a response.

`stop_accepting()` releases the listening address and cancels pending and
future accepts. Already accepted requests can finish. After your drain
period, `cancel_connections()` also interrupts any remaining connections.
Both methods leave the server handle valid. Scope exit or `close()` releases
the handle and stops admission without forcing a cancellation.

## HTTP/1.1 codecs

The pure Hew `std.net.http.codec` module operates on `std.net` connections:

- Build a request with `build_request`, read chunks from
  `conn.recv()` into `response_reader()`, and call `parse()`. `Response`
  exposes `status()`, `body()`, `header()` and `content_type()`.
- Call `listener.accept()`, feed `conn.recv()` chunks into `request_reader()`
  until `push()` returns `true` or the peer closes, call `parse()`, and write a
  response built by `build_response`.
- `parse_request` and `parse_response` remain available for callers that
  already hold a buffered `string`.
- A body is exactly `Content-Length` bytes. `RequestReader.parse()` and
  `ResponseReader.parse()` retain trailing bytes for pipelined messages; on the
  string API, `remaining()` returns what followed the body.
- Both parsers accept at most 256 header lines and 64 KiB of head. A larger
  head is `TooLarge`.
- Both parsers and both builders refuse control characters, and spaces where
  they would split a line or a header name.

Calls wait directly. Accept and read can suspend the caller while I/O is
pending. Use `fork` when the client and server must make progress concurrently;
`await` joins the resulting task. Keep connection handles local to the handler
and release them through consuming `close()` or scope cleanup.

These codecs buffer HTTP/1.1 bodies and use a connection per request. They do
not provide HTTPS or connection pooling. The `std.net.http.client` module uses a
blocking native engine. Codec declarations and examples are not evidence that
all native networking paths have passed acceptance.

See the [standard library overview](../../README.md) for all modules.
