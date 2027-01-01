### Fixed

- After an upgrade of Hew, the first build of a package with a prebuilt library
  needs the registry. Without a network it now names the package and says to
  build once online, where it showed only an address.
- `hew pkg publish` says why it refuses a file name such as `aux.hew`, and
  reports a signing key that it cannot read as a file problem instead of a
  missing login. On Windows it says what to do about a key that is a link.
- The installers and the Linux packages include `THIRD-PARTY-LICENSES`.
