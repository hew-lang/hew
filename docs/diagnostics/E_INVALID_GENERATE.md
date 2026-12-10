# E_INVALID_GENERATE

A `[[generate]]` step in `hew.toml` is not valid.

Each `[[generate]]` table names a step, the Hew source that runs it, its inputs
and one output directory that it owns. Outputs cannot overlap, and steps cannot
depend on each other in a loop. The message names the problem.

## How to fix

Fix the step as the message describes.
