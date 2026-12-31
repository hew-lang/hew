### Behaviour changes

#### Standard library API

**YAML refuses a block scalar that starts at its key's indent.** The YAML
specification requires the `|` or `>` to stand on the key's line or to be
indented past it. Indent it, or move it up:

```yaml
notes: |
  first line
```
