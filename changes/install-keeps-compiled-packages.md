### Fixed

- `hew pkg install` leaves a registry package alone when the project already
  holds exactly those files. It used to replace the package's folder each time,
  so the next `hew run` or `hew build` compiled the package's Rust code again.
