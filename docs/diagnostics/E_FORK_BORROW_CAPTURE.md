# E_FORK_BORROW_CAPTURE

A `fork` body uses a borrowed view that belongs to the function that started
it.

A forked task runs on its own and owns everything it uses. A borrowed view,
such as a `&T` parameter handed in from foreign code, is only valid while
the borrowing call is running, so the task cannot keep it.

## How to fix

Copy the data the task needs into an owned value before the `fork`, and let
the task use that.
