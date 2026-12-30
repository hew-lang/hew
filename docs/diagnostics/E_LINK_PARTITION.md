# E_LINK_PARTITION

A link needs a labelled partition policy written as a variant.

If a link specifies what to do when peers lose contact, the choice must be
visible at the call. A positional argument or a computed value cannot
specify this policy.

## Example

```hew,compile_fail
actor Bell { receive fn ring() {} }

actor Watcher {
    receive fn watch(bell: Bell) {
        let _ = link(bell, LinkPartition.Unlink);
    }
}

fn main() {}
```

## How to fix

Write `on_partition: LinkPartition.Unlink` to unlink the actors or
`on_partition: LinkPartition.Crash` to treat the partition as a failure.

```hew
actor Bell { receive fn ring() {} }

actor Watcher {
    receive fn watch(bell: Bell) {
        let _ = link(bell, on_partition: LinkPartition.Unlink);
    }
}

fn main() {}
```
