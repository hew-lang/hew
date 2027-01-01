### Behaviour changes

#### Command line and packages

**A deterministic test ends when it reaches the host.** A test without
`#[real_time]` that uses the network, starts a process, reads standard input,
watches a descriptor or receives signals now also fails with
`E_DETERMINISTIC_HOST_OPERATION` while it runs. `hew run --deterministic` does
the same. Mark such a test `#[real_time]`, or run the program without
`--deterministic`.

```hew
#[test]
#[real_time]
fn the_server_answers() { /* ... */ }
```
