### Fixed

- A `GET` or `HEAD` request no longer fails with `Protocol` when the server closes a kept connection just as the request goes out. The client sends it again on a new connection.
