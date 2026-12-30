### Behaviour changes

- **A `match` on a value that is read again copies less.** It copies once each
  part that the chosen arm binds. An authored `Clone` no longer runs for a
  payload that no pattern names, or twice for a part of a tuple or record, and
  `strong_count()` inside the arm no longer counts those extra copies. Code
  that counted on them should clone the part itself.
