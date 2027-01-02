# Hew roadmap

Each release below is described by what you can do with Hew once it is out. A
release ships when its outcomes hold, so this page gives no dates. Work that
has shipped is in the [release notes](releases/), and the rules the compiler
doesn't enforce yet are in
[Appendix A of the language specification](specs/HEW-SPEC-2026.md#appendix-a-implementation-status).

## 0.16.0

These are in the release candidates. The
[draft release notes](releases/v0.16.0.md) show each one.

- **Build Hew in a web page.** A page can compile, run and test a Hew project
  with no server.
- **Know who published a package.** Packages carry signatures made to hold
  against quantum computers as well, and `hew` checks them.
- **Wait less.** An unchanged program starts at once, tests start sooner, and
  programs whose actors exchange many small messages use less processor time.
- **Find one way to do each task.** The standard library has one function per
  task, and a type meets a trait only through an `impl`.
- **Send and receive any HTTP body.** The HTTP client and server handle bytes
  and streams as well as text.

Later releases are added here once they are decided.

## Not planned

| Idea                                                                           | What Hew does instead                                                           |
| ------------------------------------------------------------------------------ | ------------------------------------------------------------------------------- |
| Cancellation tokens                                                            | Cancellation follows the `scope`, and a caller's deadline travels with its call |
| A just-in-time compiler                                                        | `hew build` and `hew run` compile ahead of time                                 |
| Replacing code inside a running program, as a language feature                 | `hew live` does it as a tool, and services upgrade by rolling to a new version  |
| Clusters past about 64 nodes, service discovery and virtual actors in the core | Packages build them on the core's publish, lookup and membership                |

## Keeping this page true

- When a release ships, its section goes, because the release notes describe
  it from then on.
- A change that drops an outcome from a release moves it to a later one in the
  same pull request, and the commit message gives the reason.
- An idea that is turned down moves to "Not planned", with what to use instead.
- Preparing a release starts by reading its section. Each outcome is met, moved
  or turned down before the first candidate.
