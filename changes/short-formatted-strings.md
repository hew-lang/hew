### Changed

- Short strings made by `f"..."` or by appending take less memory: a list of a million such strings takes about 20% less, and a `#[max_heap]` actor is charged for less spare room.
