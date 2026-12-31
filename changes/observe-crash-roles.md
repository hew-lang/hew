### Fixed

- `hew observe` keeps a crash with its role after a supervisor above it is
  replaced, and shows a replacement that crashed in its `init` under the role it
  was made for. Both were listed as actors of their own below the tree.
