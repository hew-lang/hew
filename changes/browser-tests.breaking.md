### Behaviour changes

**`hew test` runs tests natively.** Replace `hew test --engine native` with
`hew test`. For trusted projects, replace `hew test --engine vm` with
`hew test` as well. Keep the test selector, seed and schedule options.

Native tests run with your account's permissions. For isolated execution in a
page, use [the browser compiler's test API](../hew-browser-compiler/README.md#run-tests-in-a-page).
