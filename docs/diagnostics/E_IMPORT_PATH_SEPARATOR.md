# E_IMPORT_PATH_SEPARATOR

A quoted file import uses `\` between directories.

Quoted imports use `/` between directories on every platform, so a program
builds the same way on Windows, macOS and Linux.

## How to fix

Replace `\` with `/`.

```hew,ignore
import "lib/helpers.hew";
```
