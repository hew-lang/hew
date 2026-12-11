# E_FRONTEND

The compiler could not load or check the program, and gave no more specific
error.

Loading, parsing and checking normally report each problem with its own code.
This code appears when that stage failed with only a general message.

## How to fix

Read the message for the cause, which is often an unreadable file or directory.
If the message does not explain the failure, this is a bug in the compiler.
Please report it at <https://github.com/hew-lang/hew/issues> with the smallest
program that still shows the error, the full output, and the output of `hew
--version`.
