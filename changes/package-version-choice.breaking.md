### Behaviour changes

**Circular package dependencies are always refused.** `hew pkg install` already
refused packages that depend on each other in a circle, but missed some circles
that go through an optional dependency. Those now fail too, with `circular
dependency detected` and the packages on the circle. Turn off the feature that
adds the optional dependency, or move what both packages share into a third one.
