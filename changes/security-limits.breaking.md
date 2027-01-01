### Behaviour changes

#### Standard library API

**`log.field` replaces spaces, `=`, quotes and control characters in a key with
`_`.** `log.field("user name", 1)` writes `user_name=1`, where it wrote
`user name=1`. Update searches and dashboards that look for the old key.
