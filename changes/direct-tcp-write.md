### Changed

- Sending to a TCP connection that is ready costs less, because the bytes go out without waiting for a turn. A chat server used 16 to 22% less CPU.
