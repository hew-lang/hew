### Changed

- A string of one ASCII character made while a program runs, such as `f"{c}"`, `text[i..i + 1]` or a single digit, no longer allocates memory or counts towards `#[max_heap]`. Parsing a CSV file makes about 90% fewer allocations.
