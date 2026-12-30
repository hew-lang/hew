### Fixed

- Completion offers an enum's variants right after the dot in
  `shade == .`, before the first letter of a name is typed.
- A statement that ends in an operator, or in a `.` for a variant that has no
  name yet, is one error instead of up to four. The rest of the function keeps
  its types, so completion and hover go on working around it.
