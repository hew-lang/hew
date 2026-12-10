# E_GENERATE_HOST_OPERATION

A `[[generate]]` step uses I/O or host access that generators may not use.

Generators run during builds, so they are limited to reading their declared
inputs and writing their output directory. Network, process and environment
access are refused, clocks are fixed and randomness is seeded, so every build
produces the same output.

## How to fix

Declare the files the generator needs as inputs, and remove other host access.
