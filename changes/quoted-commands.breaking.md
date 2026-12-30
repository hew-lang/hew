### Behaviour changes

#### Linking C programs

`hew env --link-args` now prints shell words. Plain `$(hew env --link-args)`
and splitting on whitespace lose the boundaries of paths with spaces.
In a POSIX shell, let the shell parse the output from your Hew installation.

```sh
libs=$(hew env --link-args) && eval "cc main.c lib.o $libs -o main"
```

In a GNU Make recipe, use
`cc main.c lib.o $(shell hew env --link-args) -o main`.
