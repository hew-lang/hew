### Changed

- On multicore machines, `hew build` now checks and optimizes independent
  functions in parallel in larger modules. Diagnostics stay in source order.
