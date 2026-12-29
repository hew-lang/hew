### Source changes

#### Standard library API

**A codec's `decode` takes `var self`.** Write `fn decode(var self, buf: bytes)`
in each `impl stream.Codec<T>`; the body can stay as it is. A program that
calls `decode` itself needs a `var` binding for the codec.

**`Lines` and `Slip` have constructors.** Replace `stream.Lines {}` with
`stream.Lines.new()` and `stream.Slip { max: n }` with `stream.Slip.new(n)`.
