### Fixed

- A node that stops while a peer is linking to one of its actors no longer
  waits out its five-second limit for accepted requests. An actor that ended
  during a node's stop also kept its worker waiting until the stop was over.
- An actor whose link with a peer's actor is still being set up when its own
  node stops no longer crashes as if the peer had been lost.
