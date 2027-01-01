### Fixed

- `stop(member)` of a `transient` member that waits out its restart delay
  always ends it at once. When a sibling's restart was about to take the member
  along and waited for a slow `init`, the member's own restart stayed armed. It
  was charged for a member that was gone, and the supervisor could give up.
