### Changed

- The compiler and the language server do about a fifth less work to check a program, because they hash names with a faster function. Reports no longer depend on a random seed, so the same source always gives the same report.
