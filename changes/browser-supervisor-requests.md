### Fixed

- In the browser, a stop or a terminate of a supervised role reaches the same
  incarnation as in a native program while a supervisor is being replaced. It
  could be lost, end the wrong incarnation, or leave `stopped` answering for an
  old one.
