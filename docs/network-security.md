# Network security

This page describes what Hew's networking protects, what it trusts, and how
to set up a cluster securely. The normative rules are in the
[distributed runtime specification](specs/HEW-DIST-SPEC.md).

## A secure two-node cluster

Every node connection is authenticated and encrypted. The built-in mode admits
peers enrolled under the same cluster authority. There is no
plaintext mode and no setting that turns authentication off.

```sh
hew node authority --key authority.key
hew node admit --authority authority.key --key server.key --output server.enrollment
hew node admit --authority authority.key --key client.key --output client.enrollment
```

Each node starts with its own key and enrolment:

```hew,no_run
fn main() {
    var config = NodeConfig.at("tcp://0.0.0.0:9000");
    config.key = "server.key";
    config.cluster = "server.enrollment";
    Node.start(config).expect("node starts");
    // ...
    Node.shutdown();
}
```

Copy `server.key` and `server.enrollment` to the server only, and keep
`authority.key` offline with the operator. If a node's key must never leave
its machine, run `hew node identity --key server.key` there and enrol the
printed credential with `hew node admit --credential HEX`.
[`examples/distributed`](../examples/distributed) has a complete client and
server.

For region-based visibility, have the operator include `--region eu` when
issuing the client's enrolment. The authority signs the region with the
credential. A filter such as `.Filter(|peer| peer.region == "eu")` excludes
clients without that signed region.

An empty cluster path permits isolated operation and refuses all peers.

For managed deployments, [SPIFFE workload admission](spiffe.md) obtains
rotating credentials and trust bundles from the local agent. Replicas can
share a workload name and use `key = ":ephemeral:"` for distinct node
identities without persistent key files. Keep a persistent signing key and
its journal for nodes that need stable identities across restarts. A
certificate renewal does not rotate the node signer.

## Choose which processes can communicate

A program without a reachable node start needs no cluster configuration.
Use `hew build` or `hew run` to select the available node transports.

| Build option                  | Effect                                                                                      |
| ----------------------------- | ------------------------------------------------------------------------------------------- |
| `--transports auto` (default) | Infer carriers from listener, seed and dial URIs. A dynamic selection permits all carriers. |
| `--transports none`           | Reject a reachable node start at compile time.                                              |
| `--transports unix,tcp`       | Include just the listed carriers. Any subset of `unix,tcp,quic` is valid.                   |
| `--transports all`            | Allow the node to use every carrier.                                                        |

Static executables link the selected drivers through their entry point.
A program with no node startup links no node drivers. The shared runtime
contains every driver. A dynamically linked executable registers only its
selection. Neither option restricts application sockets or independent
standard library clients.

Set `HEW_TRANSPORTS` to `none`, `all` or a comma-separated list to narrow
the build selection at startup. Invalid values deny startup. Every listener
and seed must be allowed before Hew opens keys or contacts a workload agent.
The node keeps this selection for subsequent dials and reconnects.

For example, build with `hew build --transports unix,tcp worker.hew` and
load this configuration with `NodeConfig.load()`.

```toml
[cluster]
listen = ["unix:///run/hew/worker.sock", "tcp://127.0.0.1:9000"]
key = "worker.key"
cluster = "worker.enrollment"
seeds = ["hew://production/orders"]
```

Supply a route on the deployment host before launching the worker.

```sh
export HEW_ROUTES='hew://production/orders=tcp://orders.example:9000'
```

Use one `hew://domain/service=endpoint` per line. Use DNS-style labels in
the domain and slash-separated service path. Set the target to a concrete
URI. Missing, ambiguous or recursive routes fail. Hew resolves a name at
seed setup or explicit dial and reconnects to that concrete endpoint.
The name carries no authority. Hew checks cluster membership, node identity
and actor grants independently of the route.

Use numeric IP addresses for listeners, including bracketed IPv6. Port zero
requests an ephemeral port. Dials accept DNS names and require a nonzero
port. Use `quic://[::1]:9000` for QUIC. Use a short absolute socket path
in a private directory, such as `unix:///C:/Hew/worker.sock` on Windows.
Hew refuses an occupied path and removes its socket on orderly shutdown.
After a crash, verify that the owner exited before removing a stale socket.

All listeners share one identity and admission policy. A bind failure rolls
back the entire set. Use `listen = []` for a node that only dials peers.
A Unix socket, loopback address or gateway never grants additional trust.

## What is protected

| Asset                 | Protection                                                                                                                                                                                                                |
| --------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Node identity         | A node signer that uses ML-DSA-65 and Ed25519 together. The `NodeId` is derived from the public key, so a peer cannot claim another node's identity.                                                                      |
| Cluster membership    | The runtime verifies a signed native enrolment or an authorized X.509-SVID, then verifies the node signer on the current TLS session.                                                                                     |
| Traffic between nodes | Unix sockets, TCP and QUIC mesh use mutual TLS 1.3 with X25519MLKEM768. Direct and relayed node connections require hybrid key establishment and bind the handshake record (identity, session, enrolment) to the channel. |
| Actor state           | A remote call needs a compatible grant from `Node.lookup<A>(name)` or `peer.export(actor)`. Only the public wire operations are available. A `Location` alone grants no access.                                           |
| Restarts and replays  | Persistent restarts advance a durable session number. A connection from an earlier session, and a location that names one, is refused (`StaleRef`). Requests are never replayed across connections.                       |

## Who is trusted

- **The network is untrusted.** Anyone can reach a node's listener. Before
  admission they can only complete a handshake that fails without valid membership and node
  proof, and they cannot hold resources that enrolled peers need:
  - A TCP or Unix socket connection has 2 seconds to authenticate.
  - At most 16 connections authenticate at once, and at most 4 from one IPv4
    address or IPv6 /64. Local sockets share one source allowance.
  - A quic-mesh handshake has 5 seconds, and at most 64 run at once.
  - A handshake record is at most 16 KiB, and an application frame is at most 16 MiB.
- **Limit publication visibility.** Use `.Local` for this process, `.Cluster`
  for every admitted member, or `.Filter(predicate)` to check the caller at
  lookup. A denied lookup returns `LookupError.NotFound` even if its contract
  is incompatible or the caller has used its entire grant quota. Close
  the publication to revoke its grants. Repointing leaves earlier grants live.
- **Bound lookup work.** The publisher runs predicates on workers with a
  budget of 50 ms of CPU time by default. Set `HEW_NODE_FILTER_BUDGET_MS`
  before startup to adjust it. A lookup still undecided 30 seconds beyond the
  budget is denied. At most 256 lookups wait for a worker, and more are
  denied. Check `cluster.snapshot().filter_events` for traps (`"trap"`),
  overruns (`"budget"`), a full queue (`"queue_full"`) and a thread that could
  not start (`"no_worker"`). The last two are recorded once for each
  publication, until the queue has emptied or a worker runs again.
  `HEW_NODE_GRANT_LIMIT` caps each recipient across connections (default 64,
  maximum 255 of the node's 256 grants). A recipient that shuts down frees its
  grants at once, and one that stops answering frees them when the cluster
  forgets it, 30 seconds after declaring it dead by default.
- **Enrolled peers are partly trusted.** Members take part in membership
  (SWIM), name gossip and authorized actor calls. Every frame they send is
  decoded with bounded, checked readers that reject unknown, duplicate,
  missing or trailing fields. A member cannot call an actor without a grant,
  spawn actors or run its own code on another node. Relays forward traffic
  without vouching for either endpoint. The endpoints authenticate each other
  end to end through the relay.
- **The local machine is trusted.** Hew creates keys, enrolments and session
  journals with owner-only access. It refuses files with wider permissions.
  Protect the parent directories and the local workload agent as well.

## What is not protected

- **A compromised member.** In native mode a stolen key and enrolment act as that node until
  you issue new enrolments under a new authority. There is no revocation list.
- **Denial of service by a member.** An enrolled peer can send traffic up to
  the frame limits and take part in membership. Limits bound each frame, not
  how much work a member can ask for in total.
- **Traffic analysis.** Encryption hides content, not timing, sizes or which
  nodes talk to each other.
- **Discovery.** Seeds and `Node.connect` take addresses. DNS answers are
  trusted to find a peer, but not to authenticate it.

## Post-quantum protection

**Traffic between nodes.** Connections combine X25519 and ML-KEM-768 to protect
traffic captured today against future decryption.

**Node identity and enrolment.** Every signature a node or a cluster authority
makes has an ML-DSA-65 part and an Ed25519 part, combined as RFC 10073
specifies. Peers check both, so a forger has to break both algorithms. There is
no setting to use one alone. The keys and enrolments of releases before 0.15.0
are refused, and [BREAKING.md](../BREAKING.md) has the steps to replace them.
Outside SPIFFE, the certificate a node makes for each run uses ML-DSA-65.

**Your own signatures.** `std.crypto.sign` uses the same combination unless a
program asks for Ed25519 alone, for systems that expect it. The verifier names
the algorithm it accepts. Take that from your configuration, never from the
message. [NIST's timelines](https://csrc.nist.gov/projects/crypto-transitions/timelines)
allow no new signatures with Ed25519 alone after 2027. They still allow checking
older ones, and using Ed25519 together with ML-DSA-65.

**Certificates from other authorities.** SPIFFE identities and the certificates
that HTTPS and other TLS servers present use the algorithms their issuers
chose, which today are classical. With SPIFFE admission, membership is
therefore as strong as the workload certificate, while the node's own proof
still uses both algorithms.

**Packages.** `hew pkg publish` signs with the same combination, and a registry
signs a proof for each version it accepts, also with both algorithms. Hew
refuses a package without a valid proof when it knows the registry's keys, no
matter which server or mirror sent it. [Registry proofs](package-manifest.md#registry-proofs)
has the details. A proof shows that the registry accepted a version. It does not
show that a mirror listed every newer one.

**Implementations.** ML-DSA-65 comes from AWS-LC on native targets. On
`wasm32-wasi`, where only `std.crypto.sign` uses it, it comes from the
RustCrypto `ml-dsa` crate, which has not had an independent audit.

Native raw TLS, HTTPS, secure WebSocket, QUIC and encrypted SMTP prefer
X25519MLKEM768 and can use classical key establishment with older peers. This
HTTPS default also applies to the package client, profiler client and OTLP/HTTP
exporter. Package index sync uses system Git's transport settings. Plain HTTP
and WebSocket listeners can use a TLS terminator that negotiates the hybrid
group.

A program can refuse servers that have no post-quantum key exchange, one
connection at a time:

| Client            | Setting                                                               |
| ----------------- | --------------------------------------------------------------------- |
| Raw TLS           | `options.key_exchange = .PostQuantum`                                 |
| Secure WebSocket  | `options.tls.key_exchange = .PostQuantum`; the URL must be `wss://`   |
| HTTP              | `client.get(url, key_exchange: .PostQuantum)`, and the same argument on `post` and `request`; the URL and every redirect must be `https://` |
| QUIC              | `quic.new_client(key_exchange: .PostQuantum)`                         |

Such a connection uses TLS 1.3 and X25519MLKEM768, SecP256r1MLKEM768 or
SecP384r1MLKEM1024. SMTP has no such setting: it prefers X25519MLKEM768 and
accepts less. In a WebAssembly program the host makes HTTP connections, so there
a request with this setting is refused. The setting is about the key exchange,
which protects recorded traffic from being read later. The server's certificate
can still be signed with RSA or ECDSA.

## Other listeners

- **`std.net.http` server.** Each client has the request timeout (30 seconds
  by default) to send a request head, and the same again for its body. A
  server serves at most 1024 clients at once and limits bodies to 10 MiB by
  default. It serves plain HTTP: put it behind a TLS terminator to serve the
  public internet.
- **`std.net.tls`, `std.net.quic` and the HTTP client** verify server
  certificates against the Web PKI roots and the hostname. Use
  `quic.new_client(.Pem(ca_pem))` for private CAs or self-signed
  development servers.
- **The `hew eval` prompt** is a local development tool. Its worker runs prepared
  native code in the same trust domain as the user, and only the worker it
  started can connect to its control port.
- **The profiler dashboard** (`HEW_PPROF`) has no authentication. `:6060`
  binds it to loopback, and it warns when bound to all interfaces.

## Reporting

Report vulnerabilities as described in [SECURITY.md](../SECURITY.md).
