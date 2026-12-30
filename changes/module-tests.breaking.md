### Behaviour changes

#### Tests in directory modules

**Selecting a test file checks its whole module.** If two inline tests in
different files of one module have the same name, rename one and update any
saved selectors. Fix errors in peer files even when running a single test.
Separate `*_test.hew` files still see only the companion module's public items.
