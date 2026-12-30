### Changed

- The language server checks open documents side by side and answers completion,
  hover and go to definition as soon as the document they concern is checked,
  without waiting for the other files that read it. Opening a file, or saving
  one the editor already showed, no longer checks its readers again. In a
  six-file project, errors after an edit to a shared file appear in 0.4 s
  instead of 1.8 s, and opening all six files takes 1 s instead of 6 s.

### Fixed

- Requests that wait for a check no longer keep the language server from reading
  the next keystroke or a cancellation.
