### Changed

- A task or actor that waits briefly no longer gives its unused stack memory
  back to the system at every wait. A worker thread keeps it for the 32 turns
  that parked last, up to 16 KB each, and gives it back before it sleeps. Hew
  code that went deeper gives it back at once. What a native library used deeper
  in the stack, such as for a nested regular expression, is kept as well.
