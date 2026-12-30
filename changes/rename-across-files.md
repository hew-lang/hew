### Fixed

- Renaming a type, field, method, trait, constant, actor handler or parameter
  in the editor changes every file of the project that uses it. Such a rename
  was refused as soon as another file used the name. A trait's method is
  renamed together with the methods that implement it.
- A rename can start from any use, from a name in an import, or from an
  argument label, and it reaches the test file beside a module. An error
  elsewhere in a file no longer blocks a rename whose uses are all known.
- In a file of a directory module, find references, rename, highlights and
  inlay hints recognize the declarations of that file.
