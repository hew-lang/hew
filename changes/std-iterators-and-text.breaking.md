### Source changes

#### Standard library API

**`std.iter` has methods instead of functions.** Move the first argument in
front: `iter.collect(iter.map(v.iter(), f))` becomes `v.iter().map(f).collect()`.
Remove `import std.iter;` unless the file names a type such as `iter.Map`.

The methods come from traits that every iterator implements. A trait of your
own that gives an iterator a method with one of these names, such as `count`,
now makes the call ambiguous. Rename yours, or name the trait in the call:
`Tally.count(it)`. A method in the type's own `impl` block still wins.

**`std.io.scanner` is read as an iterator.**

| Before                                                    | Now                                                    |
| --------------------------------------------------------- | ------------------------------------------------------ |
| `sc = scanner.scan(sc)` with `has_next(sc)` and `text(sc)` | `for line in sc`, or `sc.next()`, an `Option<string>`  |
| `scanner.next_line(sc)`                                   | `sc.next()`                                            |
| `scanner.with_split(scanner.from_string(s), .SplitWords)` | `scanner.from_string(s, .Words)`                       |
| `scanner.collect(sc)`                                     | `sc.collect()`                                         |
| `scanner.lines(s)`                                        | `s.lines()`, or `scanner.from_string(s).collect()`     |
| `scanner.words(s)`                                        | `scanner.from_string(s, .Words).collect()`             |
| `SplitMode.SplitLines`, `SplitMode.SplitWords`            | `Split.Lines`, `Split.Words`                           |

`s.lines()` also removes a `\r` at the very end of the text.

**One function where two did the same.**

| Before                                                     | Now                                                 |
| ---------------------------------------------------------- | --------------------------------------------------- |
| `re.capture_named(text, "year")`                           | `re.capture(text, "year")`                          |
| `re.find_all_submatch(text)`                               | `re.captures(text)`                                 |
| `re.captures(text)`, the first match only                  | `re.captures(text)`, whose row 0 is the first match |
| `ctx.set_str(k, v)`, `set_int`, `set_bool`                 | `ctx.set(k, v)`                                     |
| `template.render_template(t, ctx)`                         | `t.render(ctx)`                                     |
| `template.render(text, ctx)`                               | `template.parse(text)`, then `render(ctx)`          |
| `datetime.year(t)?` and the other parts                    | `(datetime.components(t)?).year`, …                 |
| `datetime.add_days(t, 2)`, `add_hours(t, 6)`               | `t + 48h`, `t + 6h`                                 |
| `datetime.diff_secs(a, b)`                                 | `a - b`, a `duration`                               |
| `xml.to_string(node)`, `get_attribute`, `get_text`         | the methods `node.to_string()`, …                   |
| `xml.is_wellformed(text)`                                  | `xml.parse(text).is_ok()`                           |

### Native, ABI and wire changes

`hew_regex_captures` replaces `hew_regex_find_all_submatch_flat`, and
`hew_regex_captures_flat` is gone.
