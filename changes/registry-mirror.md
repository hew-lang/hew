### Changed

- `hew pkg` no longer falls back to `mirror.hewpkg.com`, which is gone. When a
  registry does not answer, the error says so and tells you whether the package
  is in your cache, where `--offline` can use it. A mirror that you configure
  with `fallback-api` works as before.
