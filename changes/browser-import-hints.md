### Fixed

- The browser compiler suggests a standard library module for an import that
  names none, as `hew check` does. `import std.net.http;` now lists the modules
  in that folder.
