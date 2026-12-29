### Behaviour changes

- **Patterns move their parts at the last use.** With
  `let entry = Entry { rc: Rc.new(1) };` and `entry` never read again,
  `let Entry { rc } = entry;` leaves `rc.strong_count()` at 1; it was 2. An
  authored `Clone` of a bound part no longer runs, and a value inside the `Rc`
  closes when the new name is done with it rather than when `entry`'s scope
  ends. The same holds for tuple, record and nested patterns in `match` and
  `if let`. To keep a second holder, copy the field: `let rc = entry.rc;`.
  Ordinary data behaves as before.
