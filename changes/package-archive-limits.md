### Security

- `hew pkg` refuses a package archive whose long names, extended headers or
  directory paths would use up memory. An archive of a few hundred bytes could
  take gigabytes, because the 64 MB limit only counted file contents.
