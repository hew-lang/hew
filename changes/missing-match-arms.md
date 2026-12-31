### Fixed

- The error for a `match` that doesn't cover every value now lists every missing
  case at once, so its quick fix completes the match. It could leave out cases
  of a variant that some arms already matched, and suggest an arm that takes a
  nested tuple or record apart where the language doesn't allow that.
