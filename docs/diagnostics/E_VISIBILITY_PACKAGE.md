# E_VISIBILITY_PACKAGE

A declaration marked `package` was used from outside its package.

`package` visibility shares an item with every module in the same package
directory, but not with other packages. The note points at the declaration.

## How to fix

Mark the declaration `pub` if other packages are meant to use it, or reach it
through a public function of its package.
