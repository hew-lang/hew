### Changed

- Single-byte ASCII strings produced at run time (such as `char` formatting, single-character slices, `split("")`, trims, and single-digit integer formatting) now reuse shared immortal handles without allocating heap storage on both native and browser sandbox execution.
