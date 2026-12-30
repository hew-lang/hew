### Changed

- Finding the next timer no longer walks every slot of the timer wheel. A
  small HTTP service runs about 4% fewer instructions per request, and one
  that sleeps in each request about 9% fewer.
