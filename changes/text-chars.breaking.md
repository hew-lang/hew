### Source changes

#### Standard library API

**The fields of `StringIter` are private.** They hold positions that only the
iterator can keep valid. Advance the iterator with `next()` or `next_back()`
instead of setting `front` and `back`:

```hew
var chars = "Aé中".iter();
let _ = chars.next();
println(chars.next_back() ?? ' ');
```
