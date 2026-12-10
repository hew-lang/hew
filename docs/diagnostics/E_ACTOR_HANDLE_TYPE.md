# E_ACTOR_HANDLE_TYPE

A retired actor handle wrapper such as `Pid<Worker>` was used as a type.

An actor's name is the type of its handle: `spawn Worker` returns a `Worker`.
The wrappers `Pid`, `LocalPid` and `LambdaPid` were removed.

## Example

```hew,compile_fail
actor Worker { receive fn ping() {} }

fn keep(worker: Pid<Worker>) {}

fn main() {}
```

## How to fix

Name the actor directly.

```hew
actor Worker { receive fn ping() {} }

fn keep(worker: Worker) {
    worker.ping().expect("ping");
}

fn main() {
    let worker = spawn Worker;
    keep(worker);
    stop(worker);
    stopped(worker);
}
```
