# E_ENTRY_FILE_IMPORT

An import names a directory module's entry file instead of the directory.

A directory `greeting/` containing `greeting/greeting.hew` is one module made
of all its files. Its import name is the directory, `greeting`.

## How to fix

Import the directory: `import greeting;` rather than `import
greeting.greeting;`.
