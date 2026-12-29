### Fixed

- Keys that somebody chose to collide no longer slow a `HashMap` or `HashSet`
  down with the square of their number. Inserting 40,000 such keys, 360 KB of
  text, took 13.6 seconds and now takes under a tenth of a second. A map that
  such keys crowd rearranges itself once by a secret of the process, so its
  order then differs between runs; every other map keeps the same order on
  every run. Keys to which your own `impl Hash` gives the same number still
  collide.
