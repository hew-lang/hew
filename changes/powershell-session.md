### Fixed

- On Windows, `irm https://hew.sh/install.ps1 | iex` no longer closes the
  PowerShell window when Hew is up to date or the install fails, and no longer
  leaves strict mode and `$ErrorActionPreference = "Stop"` on in the session.
  Run as a file, the script still exits 1 when it fails.
