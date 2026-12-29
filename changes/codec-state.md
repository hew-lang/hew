### Changed (breaking)

- `stream.Codec.decode` takes `var self`, so a codec can remember how far it has
  searched. `Lines` and `Slip` do: a 200 KB SLIP frame that arrives in 100-byte
  pieces decodes in 0.07 s instead of 1.6 s.
- `stream.Lines.new(max)` sets the longest line it accepts, 1 MiB by default.
  `Lines.new()` and `Slip.new(max)` replace the `Lines {}` and `Slip { max }`
  literals.
