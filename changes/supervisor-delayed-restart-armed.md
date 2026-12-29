### Fixed

- `stop(sup.role)` of a transient role whose restart delay had just passed no
  longer stops the whole supervisor. When the restart was still waiting for
  the supervisor, for example behind a sibling's restart, the supervisor took
  it anyway, found the role gone and gave up, stopping its healthy children.
- A group restart that replaces a role whose restart delay passes before the
  supervisor takes that restart, for example while the group waits on a
  sibling's stop hook, charges the restart budget once. The waiting restart
  charged it a second time, so a supervisor could give up with budget to
  spare.
- A crash of a role that a group restart has taken, while the group still
  stops its roles, joins the group without charging the restart budget again,
  whether or not the role has a restart delay. A supervisor at its intensity
  limit gave up on such a crash, so a program may now keep running where it
  stopped before. A crash hook's `GiveUp` or `Escalate` keeps its meaning,
  and a crash that widens the group or of a replacement it started is still
  charged.
