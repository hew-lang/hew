### Changed

- Reading from and writing to a TCP connection no longer asks the operating system for the connection's timeout each time. A chat server with one worker used 11% less CPU time.
