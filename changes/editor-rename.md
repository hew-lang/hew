### Fixed

- Rename checks the editor's existing analysis against the open versions and
  freshly resolved files. It shares checked dependencies when proving an edit
  and checks independent importers concurrently. Opening a folder inside a
  larger Hew checkout keeps the workspace index in the folder you opened.
