### Changed

- `hew pkg install` stops at a package version made for an earlier Hew, with
  `E_PKG_COMPILER_RANGE`, where it used to install an even older version that
  states no upper limit. It still goes back to an older version when the newest
  one needs a newer Hew. An error inside an installed package names the Hew
  series the package was made for, when that is an earlier one.
