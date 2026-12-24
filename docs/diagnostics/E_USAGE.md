# E_USAGE

The command line is not one that `hew` accepts.

An option, argument or combination of them is wrong, or it names an input that
does not exist. The message says which. `hew` exits with status 2 before it
changes anything.

```sh
hew check no-such-file.hew
```

## How to fix

Run `hew <command> --help` for the options the command takes. With `--format
json`, the `help` field of the error carries the usage.
