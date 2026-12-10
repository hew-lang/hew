# E_PEER_IMPORT

An import names one file of a directory module.

The files in a directory module, such as `greeting/greeting_helpers.hew`, are
merged into one module named after the directory. Each file is not a module of
its own.

## How to fix

Import the directory: `import greeting;` rather than `import
greeting.greeting_helpers;`.
