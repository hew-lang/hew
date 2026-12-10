# E_NOT_SERIALIZABLE

A value that is not plain data was used where data is required.

Encoding with `json`, `toml` or another codec, sending a value to another node,
and `#[wire]` types all need data: numbers, strings, booleans, records, enums,
`Option` and collections of these. Functions, actor handles and resources are
not data. The help line says which part of the value is not.

## Example

```hew,compile_fail
import std.encoding.json;

type Job {
    name: string;
    run: fn() -> i64;
}

fn main() {
    println(json.encode(Job { name: "a", run: || 1 }));
}
```

## How to fix

Encode only the data. Keep functions and handles out of the encoded type.

```hew
import std.encoding.json;

type Job {
    name: string;
}

fn run_job(job: Job) -> i64 { job.name.len() }

fn main() {
    let job = Job { name: "a" };
    println(json.encode(job));
}
```
