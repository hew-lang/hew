# E_DROP_IMPL

Hew cannot run a handwritten `impl Drop` during cleanup.

Hew releases a record's fields automatically. A method named `drop`
does not participate in that cleanup.

## Example

```hew,compile_fail
type Ticket { number: i64; }

impl Drop for Ticket {
    fn drop(self) {
        println(self.number);
    }
}

fn main() {}
```

## How to fix

Remove the implementation if releasing the fields is enough. For a
resource with its own cleanup step, mark the type with `#[resource]`
and give it a consuming `close` method.

```hew
#[resource]
type Ticket { number: i64; }

impl Ticket {
    fn close(consume self) {
        println(self.number);
    }
}

fn main() {
    let ticket = Ticket { number: 7 };
    ticket.close();
}
```
