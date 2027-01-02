### Fixed

- Releasing two copies of a `Sink` at the same moment on two threads now always
  frees what they share. Sometimes neither did, which leaked the sink and, for a
  sink made with an encoder, the values the encoder holds.
