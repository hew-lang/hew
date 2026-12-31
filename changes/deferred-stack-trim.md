### Changed

- A task or actor that waits briefly no longer gives its unused stack memory
  back to the system at every wait, as long as its stack stayed shallow. A
  worker thread may hold up to 512 KB more for the turns that parked last (at
  most 16 waiting and 16 ready turns, each within 16 KB of the stack top), and
  gives it back before it sleeps; a turn whose stack grew deeper trims at once.
