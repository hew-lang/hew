# Node configuration

Import `std.net` and call `NodeConfig.load()` to read `[cluster]` in
`hew.toml` and apply `HEW_NODE_*` overrides. The example uses environment-only
configuration so it runs without an existing `hew.toml`:

```hew
import std.net;
import std.os;

fn main() {
    os.set_env("HEW_LISTEN", "tcp://127.0.0.1:9000").expect("set node bind");
    os.set_env("HEW_NODE_KEY", "node.key").expect("set node key");
    let _config = NodeConfig.load().expect("load node configuration");
}
```

Pass the loaded configuration to `Node.start` to start networking. That call
loads or creates the identity file named by `cluster.key` or `HEW_NODE_KEY`.

Set `HEW_NODE_CONFIG` to select another file. Supply `key`. The `cluster`
path defaults to empty. The `listen` and `seeds` lists default to empty.
Use `HEW_LISTEN`, `HEW_NODE_KEY`, `HEW_NODE_CLUSTER` and `HEW_NODE_SEEDS`
to override them. Lists use TOML arrays, including `[]` to clear a list.
`HEW_LISTEN` also accepts a single URI. File paths are relative to the
configuration directory. Environment paths are relative to the working directory.

Errors are returned as typed `ConfigError` variants (`Io`, `Parse`,
`UnknownField`, `InvalidValue` and `MissingRequired`), each with a
human-readable `Display` implementation. Configuration loading never creates
an identity or starts networking. Use `hew node identity --key node.key` to
load or create the same signing identity used by `Node.start` and print its public
credential. The same identity works on Unix sockets, TCP and QUIC mesh.

Set `listen = ["unix:///run/hew/worker.sock", "tcp://127.0.0.1:9000"]` to
serve two endpoints, or `listen = []` to dial only. A seed or `Node.connect`
can use a concrete endpoint such as `quic://worker.example:9000` or a
`hew://` name resolved by `HEW_ROUTES`.
See [node build and runtime controls](../../../docs/network-security.md#choose-which-processes-can-communicate).

Before connecting nodes, enrol their public credentials under one authority:

```sh
hew node authority --key authority.key
hew node identity --key node.key
hew node admit --authority authority.key --credential PUBLIC_CREDENTIAL --output node.enrollment
```

Set `cluster = "node.enrollment"` in `[cluster]` or set `HEW_NODE_CLUSTER`.
Keep the key, enrolment and session journal private to the account that
runs the node. On Unix, copy an issued enrolment as that account with
`install -m 600 issued.enrollment node.enrollment`. A copy with group or
other permissions prevents startup.

The installed enrolment supplies the trusted cluster authority and binds the
local signing key. Every peer proves possession of its enrolled key.
An empty cluster path permits isolated local use, with peer admission refused.
Keep `authority.key` with the operator; nodes need only their own identity and
enrolment files. Actor service grants remain separate from cluster membership.

Managed nodes can select [SPIFFE admission](../../../docs/spiffe.md) with
`cluster = "spiffe:/etc/hew/policy.json"`. Use a persistent key path for a
stable node, or `key = ":ephemeral:"` for a fresh identity on every start.
