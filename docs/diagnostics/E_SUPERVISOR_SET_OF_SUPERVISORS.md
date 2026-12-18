# E_SUPERVISOR_SET_OF_SUPERVISORS

A children set cannot contain supervisors.

Each member of a children set must be an actor.

## Example

```hew,compile_fail
actor Worker {
    let id: i64;
    receive fn read() -> i64 { id }
}

supervisor Team {
    child lead: Worker { id: 1 };
}

supervisor Farm {
    children teams: Team;
}

fn main() {}
```

## How to fix

Use a named child for each nested supervisor.

```hew
actor Worker {
    let id: i64;
    receive fn read() -> i64 { id }
}

supervisor Team {
    child lead: Worker { id: 1 };
}

supervisor Farm {
    child team: Team;
}

fn main() {}
```
