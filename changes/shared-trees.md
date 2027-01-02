### Changed

- Copying a value of an `indirect enum` that holds only plain data no longer copies the whole tree. The copies share their nodes, so a program that walks or edits syntax trees runs faster and uses less memory; an interpreter that evaluates an expression tree took less than half the time. `hew check --show-costs` reports such a copy as `retain`.
