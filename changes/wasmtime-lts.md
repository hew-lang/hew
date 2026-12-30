### Security

- `hew-live-node` moves to the Wasmtime 48.0.12 long-term-support release,
  from 49.0.6, which no longer receives fixes. This clears 18 Wasmtime
  advisories, among them `RUSTSEC-2026-0634` and `RUSTSEC-2026-0637`: in both,
  Cranelift could miscompile a crafted component so that it ran arbitrary
  native code in the node that hosted it. An authenticated deployment or job
  peer could send such a component to `hew-live-node serve`.
- The release dependency check and `THIRD-PARTY-LICENSES` now cover every
  optional feature. Before, they missed the Wasmtime crates that ship in
  `hew-live-node`, so its advisories went unreported and its licence notices
  were missing from the release archive.
