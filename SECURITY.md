# Security Policy

## Reporting a Vulnerability

If you discover a security vulnerability in Hew, please report it responsibly.

**Do not open a public issue.** Instead, email **security@hew.sh** with:

- A description of the vulnerability
- Steps to reproduce, if possible
- The affected version(s)

We will acknowledge receipt within 48 hours and aim to provide an initial assessment within one week.

## Scope

This policy covers:

- The Hew compiler (`hew`, `hew-codegen-rs`)
- The Hew runtime (`libhew_runtime`)
- The package manager (the `hew` package subcommands, crate `hew-pkg`)
- The standard library (`std/`)
- The package registry infrastructure

[docs/network-security.md](docs/network-security.md) describes what node
connections and the network listeners protect, and what they trust.

## Supported Versions

| Version | Supported |
| ------- | --------- |
| 0.1.x   | Yes       |

## Disclosure

We follow coordinated disclosure. We will work with reporters to agree on a disclosure timeline, typically 90 days from the initial report.
