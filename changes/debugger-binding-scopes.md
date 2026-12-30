### Fixed

- In programs built with `-g`, debuggers list loop and pattern variables only in their own scopes. When two `match` arms bind the same name, each arm shows its own value.
