# E_MAX_HEAP_UNDESCRIBED

A `#[max_heap]` actor declares a field that can hold an opaque handle whose
runtime state keeps Hew values the actor's budget cannot see.

Most opaque handles, such as sockets, files, patterns and a package's own FFI
types, hold only foreign bookkeeping, which is outside the budget. A
`stream.StreamPair` holds the two halves of a stream before they are taken
apart, and values queued in them would go uncounted, so a bounded actor
cannot keep one. Nor can it keep a generic opaque type such as `Cell<T>` whose
argument is not an actor type, since the handle may keep values of that type.
An actor argument, as in `Publication<A>`, names only what the handle refers
to.

## Example

```hew,compile_fail
import std.stream;

extern "C" {
    fn hew_stream_channel(capacity: i64) -> stream.StreamPair;
}

#[max_heap(4096)]
actor Holder {
    let pair: stream.StreamPair;

    receive fn ping() -> i64 {
        1
    }
}

fn main() {
    let holder = spawn Holder { pair: unsafe { hew_stream_channel(4) } };
    println(holder.ping().expect("ping"));
}
```

## How to fix

Keep the halves instead: a `stream.Stream<T>` or `stream.Sink<T>` field is counted against
the budget. Or remove `#[max_heap]` from the actor.

```hew,no_run
import std.stream;

#[max_heap(4096)]
actor Holder {
    var input: stream.Stream<i64>;

    receive fn next() -> i64 {
        match input.next() {
            .Some(value) => value,
            .None => 0,
        }
    }
}

fn main() {
    let (sink, input) = stream.pipe(4).expect("pipe");
    sink.close();
    let holder = spawn Holder { input: input };
    println(holder.next().expect("next"));
}
```
