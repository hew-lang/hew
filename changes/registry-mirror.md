### Changed

- When a registry does not answer, the error of `hew pkg` says so and tells you
  whether the package is in your cache, where `--offline` can use it.
- When a registry does not answer, `hew pkg` also asks its mirror for prebuilt
  native libraries. The install used to fail.
