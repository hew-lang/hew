### Behaviour changes

#### Hosting compiled programs in a browser

If you copy host files individually, add `stack.js` to the files served
beside `index.js`, `worker.js` and `wasi.js`. The `hew.compiler` package
provides it through `compiler.web_file("stack.js")`. Bundlers and pages
that serve the entire host directory include it automatically.
