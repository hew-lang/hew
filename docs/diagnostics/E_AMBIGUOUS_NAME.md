# E_AMBIGUOUS_NAME

A bare name refers to declarations from more than one imported module.

When two imported modules both publish a type, function, constant or actor
under the same name, using that name on its own does not say which one is
meant. The message lists the modules that publish it.

## Example

Two packages, `bank` and `store`, each declare an actor named `Account`:

```hew,ignore
import bank;
import store;

fn main() {
    let account = spawn Account;
}
```

## How to fix

Qualify the name with its module.

```hew,ignore
import bank;
import store;

fn main() {
    let account = spawn bank.Account;
}
```
