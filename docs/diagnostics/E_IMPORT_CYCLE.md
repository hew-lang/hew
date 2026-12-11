# E_IMPORT_CYCLE

Modules import each other in a loop.

Modules are loaded in import order, so module `a` importing `b` while `b`
imports `a`, directly or through other modules, has no order to load in. The
message lists the cycle.

## How to fix

Move the shared declarations into a third module that both import, or merge the
modules.
