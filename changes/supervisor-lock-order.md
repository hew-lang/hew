### Fixed

- A program that ends while a supervisor restarts a group can no longer hang
  when a child that the restart left behind, after failing to stop it, waits
  for one of the group's roles.
