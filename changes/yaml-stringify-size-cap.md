### Fixed

- `Value.stringify(.Yaml)` refuses YAML output larger than 1 MiB, matching the
  limit `value.parse` enforces so an alias-expanded document cannot serialize to
  a document the parser rejects.
