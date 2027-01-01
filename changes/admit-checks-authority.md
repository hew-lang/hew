### Fixed

- `hew node admit --key` checks the authority and the region before it creates a
  node key, so a refused admission leaves no key file behind.
