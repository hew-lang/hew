### Behaviour changes

#### Command line

**Only `hew check` takes `--no-typecheck`.** Every other command now exits
with status 2 and names `hew check`. Before, `hew build`, `hew run` and
`hew debug` stopped with `E_TYPECHECK_REQUIRED`. `hew fix`, `hew query cow`
and a workspace build of a library printed `OK` without checking types, so
type errors, fixes and ownership reports were missed. Remove the flag. For a
syntax and import check, run `hew check --no-typecheck`.
