### Changed

- A task or actor that waits briefly no longer gives its unused stack memory
  back to the system at every wait. Each worker thread keeps that memory for at
  most 16 waiting and 16 ready tasks, and gives it back before it sleeps.
