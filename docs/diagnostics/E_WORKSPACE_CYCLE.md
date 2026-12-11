# E_WORKSPACE_CYCLE

Workspace members depend on each other in a loop.

Members are built in dependency order, which a loop makes impossible. The
message lists the cycle.

## How to fix

Move the shared code into a member that both depend on.
