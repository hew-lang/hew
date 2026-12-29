# Versioning

Hew is pre-1.0. The compiler version and language edition are separate:
`hew --version` identifies the compiler, while `edition = "2026"` in
`hew.toml` selects the language edition.

Development builds use the next planned release version followed by
`-dev.X+<commit>`. `X` is the number of commits since the nearest reachable Hew
release tag, such as `v0.7.0`; unrelated toolchain or backup tags do not reset it.
For example, development after v0.7.0 identifies itself as `0.7.1-dev.X`.
The workspace stores only the base version (`0.7.1`); the build derives the
development count and commit. A clean build at the matching release tag reports
the plain release version. Accurate counts require the release tags and their
history to be available in the checkout.

Until 1.0, the 0.x releases develop edition 2026 through feature and
maintenance releases. A patch release can add language or standard-library
features and can include intentional surface changes with exact migration
guidance. A package using an addition declares its minimum compiler version,
for example `hew = ">=0.6.3"`. Edition 2026 is still under development; a shared edition
does not make every newer feature available in an older compiler.

Compiler ranges without prerelease bounds compare the feature version:
`0.10.0-rc1` satisfies `hew = ">=0.9.3"` but fails `hew = "<0.10.0"`.
An explicit prerelease bound compares the full version, so
`hew = ">=0.10.0-rc2"` rejects rc1. Package dependency versions retain ordinary
SemVer prerelease selection.

The [language specification](specs/HEW-SPEC-2026.md#editions-and-release-alignment)
owns the version and edition contract. The
[standard library](specs/HEW-STD-SPEC.md) is versioned by the Hew release that
ships it, and the [cluster mesh](specs/HEW-DIST-SPEC.md) by its protocol
version. Contributor release guidance lives in
the [versioning policy](internal/versioning.md) and
[release runbook](release-runbook.md).

When upgrading a released installation, read the notes for each
[release](https://github.com/hew-lang/hew/releases) between your version and
the new one, and the [breaking changes](../BREAKING.md) they list. Changes on
`main` after the latest release are [unreleased](releases/UNRELEASED.md).
