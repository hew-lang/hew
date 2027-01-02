### Source changes

#### Standard library API

**`request.respond_stream()` sends text or `bytes`.** It returned
`Sink<string>`, and now returns a sink of what the program sends. A program
that gives the sink no item and no type must name one:

```hew,ignore
let body: Sink<string> = request.respond_stream(204)?;
body.finish();
```

### Native, ABI and wire changes

- `hew_http_respond_stream` returns a `HewStreamPair` that holds only the sink,
  instead of the sink itself. Rebuild objects that an older compiler made.
