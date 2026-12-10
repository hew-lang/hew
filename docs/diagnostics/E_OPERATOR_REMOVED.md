# E_OPERATOR_REMOVED

A message was sent with the removed `<-` operator.

Actor handlers are called like methods: `logger.log("hello")`. The call sends
the message and returns a result you can wait on or discard.

## Example

```hew,compile_fail
actor Logger { receive fn log(line: string) { println(line); } }

fn main() {
    let logger = spawn Logger;
    logger <- "hello";
}
```

## How to fix

Call the handler.

```hew
actor Logger { receive fn log(line: string) { println(line); } }

fn main() {
    let logger = spawn Logger;
    logger.log("hello").expect("log");
    stop(logger);
    stopped(logger);
}
```
