### Behaviour changes

#### Command-line diagnostics

**Lint headers now include the lint name.** A script matching `warning:` or
`error:` must also accept headers such as `warning[needless_bool]:` and
`error[needless_bool]:`. For a stable machine-readable name use the diagnostic
code from `hew check --format json`. Use the name between the brackets with
`hew explain`, `-A` or `// hew:allow(needless_bool)`.
