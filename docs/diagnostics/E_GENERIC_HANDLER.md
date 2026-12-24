# E_GENERIC_HANDLER

A `receive fn` declares type parameters of its own.

A message is stored in the actor's mailbox and may cross to another machine, so
each handler has one fixed message type. A type parameter belongs to the actor,
where every `spawn` settles it.

## Example

```hew,compile_fail
actor Printer {
    receive fn show<T: Display + Send>(value: T) {
        println(value);
    }
}

fn main() {
    let printer = spawn Printer;
    let _ = printer.show("hello");
}
```

## How to fix

Put the parameter on the actor, or write the message's type.

```hew
actor Printer<T: Display + Send> {
    receive fn show(value: T) {
        println(value);
    }
}

fn main() {
    let printer = spawn Printer<string>;
    let _ = printer.show("hello");
}
```
