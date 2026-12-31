### Source changes

#### Methods added outside the receiver’s package

A method added to a type by another package used to be available wherever
the program loaded its implementation. Import the providing module where
you use the method, including where an `impl` of a trait takes it from the
type. For example, if `tools.labels` adds
`label()` to `model.Card`, add `import tools.labels;` to the module that
calls `card.label()`. Modules in the package adding the method
can use it without this import. When you depend on a library
calling a method supplied by your application, pass a trait implementation
or a callback into the library instead.

Two packages can add the same method name to a type. If a call sees
both additions, import only the provider you want in that module. To
use both implementations in one program, put each call in a separate
module that imports its provider, then call those modules’ functions.

#### Rust compiler hosts

- Add `hew_types::LintId::ExtensionShadowsTraitMethod` to exhaustive matches
  on lint identifiers. Its default level is `Warn`.
- Handle `MethodSelection::AmbiguousExtensions` when matching method
  selections. It carries the declarations of the competing methods.

### Behaviour changes

#### Replaced prelude impls inside libraries

A program that replaces a prelude impl, such as `Display` for `bool`, used to
change the text that library functions build from that type. Library code that
names the type now keeps the library's impl, so its output can change without
an error. Generic library code used with the type still picks the replacement.

With `true` shown as `yes` by the program, `log.field_bool("ready", true)`
returned `ready=yes` and now returns `ready=true`. Format the value in the
program where you want its own text:

```hew
log.field("ready", f"{true}")
```
