### Source changes

**`tls.TlsOptions` has a new field, `key_exchange`.** Code that starts from
`tls.options()` needs no change. Code that writes out every field adds
`key_exchange: .Any`, which keeps the present behaviour. `client.get`, `client.post`, `client.request` and
`quic.new_client` have a new last parameter with a default. Calls need no change,
but code that stores one of these functions in a variable passes one more
argument when it calls it.

### Native, ABI and wire changes

**`hew_async_http_send` takes a `key_exchange` integer before `waker`.** Pass 0
for the present behaviour. Any other value refuses a server without a
post-quantum key exchange.
