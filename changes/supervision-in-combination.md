### Fixed

- Several restarts of one supervisor at the same time no longer lose a child or
  miscount a crash. It took a restart delay or a slow `init`, together with
  another crash, a `stop` or a `terminate`:
  - Stopping a child that waited out its delay could leave a sibling down that
    had crashed too, although its kind brings it back.
  - A crash could count as unrecovered, so that the program exited 1, although
    its child came back. The other way round, a crash could count as recovered
    although a `stop` had ended its restart.
  - When a member of a `children` set failed in its `init` during a group
    restart, children that were already back could be restarted once more.
  - A call to a child, `restarted` and `stopped` could take a child for gone
    that was still to come back, or the other way round.
  - A child that crashed with the restart budget spent read as gone, and its
    supervisor gave up, although a sibling's restart delay was about to end in a
    group restart that takes both.
  - When a shutdown cancelled one restart of a group, another that was still to
    run left the children both take down, and counted their crashes as recovered.
- When a program cannot finish, or its shutdown deadline passes, `main` and the
  waiting handlers are cancelled before the children they wait for read as gone.
  Code after a `restarted` could run although the program was already ending.
- `shutdown()` and SIGTERM end a program whose supervisor and a supervisor
  below it both restart children. With one more crash waiting for its restart,
  the runtime failed and the program never exited.
- `stop(member)` of a `transient` member that waits out its restart delay
  always ends it at once. When a sibling's restart was about to take the member
  along and waited for a slow `init`, the member's own restart stayed armed. It
  was charged for a member that was gone, and the supervisor could give up.
