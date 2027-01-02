### Behaviour changes

#### Standard library API

**A binary response is no longer a failed request.** `client.get`,
`client.post` and `client.request` returned `HttpError.InvalidUtf8` when the
body was not UTF-8. They now return the response, and `response.body()` returns
that error. Handle it where you read the body, or read it with `body_bytes()`:

```hew,ignore
let response = client.get(url)?;
let image = response.body_bytes()?;
```

### Native, ABI and wire changes

- `hew_async_http_send` and `hew_async_http_respond` take the body as a `bytes`
  value (`const BytesTriple *`) instead of a managed string. Rebuild objects
  that an older compiler made. `HewHttpResponse.body` may hold bytes that are
  not UTF-8, so use `body_len` rather than `strlen`.
