### Fixed

- A nested supervisor that gives up as soon as it starts, for example one
  with `intensity: 0` whose child crashes on its first turn, no longer ends
  the program. It could give up before its parent had recorded it and was then
  treated as the root of the tree: `spawn` of the parent failed with
  `UnknownFault (-5)`, or a restart was lost, and the program exited 1. The
  failure now reaches the parent, which rules on it by its own policy.
- `stop(sup.role)` settles at once when the role is a nested supervisor that
  waits out a restart delay, or when the stop arrives before the supervisor
  has ruled on the role's crash. The stop was held until the delay passed: the
  subtree was built again and only then stopped, and the program exited 0
  although the crash was never recovered.
- A crash that the program's own policy leaves down, in a `temporary` child or
  after a crash hook answers `GiveUp`, no longer makes the program exit 1 when
  it arrives while its supervisor is stopping during a member start.
- A `temporary` nested supervisor that gives up, or whose child's crash hook
  escalates, while its parent is stopping no longer makes the program exit 1.
  The stopping tree could not rule on the escalation, or the subtree had
  already been detached from it, and counted it as unrecovered; it now
  leaves the role down, as its ruling would have, on native targets and in
  the playground.
- A `temporary` nested supervisor that gives up now stops the children it
  still holds and ends when its parent leaves the role down. It used to stay
  until the parent ended, so `stopped(parent.role)` never returned and the
  program failed with "program cannot finish".
- When two children of a nested supervisor crash together and it gives up, the
  program's exit status no longer depends on when the stopped supervisor hears
  of the second crash. If that came after the parent had restarted the
  subtree, the second crash counted as unrecovered and the program exited 1
  with the subtree running again. The parent's ruling now answers every crash
  of the subtree it took over, on native targets and in the playground. That
  includes a child that crashes only while the subtree is still stopping,
  after the parent left a `temporary` role down or a group restart stopped a
  `temporary` nested role for good.
- In the playground, a crash in a nested supervisor that gave up, while it
  stops for its parent's restart or because its parent leaves a `temporary`
  role down, names its role from that supervisor down, as a compiled program
  does. The playground still named the parent, so its crash report differed.
- In the playground, a parent whose restart budget is spent reports that it
  gives up as soon as a nested supervisor escalates to it, as a compiled
  program does. The report was missing when the program stopped the parent
  before the nested supervisor had ended.
- In the playground, a `transient` nested supervisor that gives up is
  restarted by its parent, as it is in a compiled program. The playground
  treated the give-up as a requested stop: the subtree stayed down, calls to
  it answered `Dead`, and the program exited 1.
