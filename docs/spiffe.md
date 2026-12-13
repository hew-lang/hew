# SPIFFE workload admission

A deployment running a local [SPIFFE Workload API](https://spiffe.io/docs/latest/spiffe-specs/spiffe_workload_api/)
agent can use its existing X.509 workload identities for node admission. SPIRE
is one implementation. The built-in signed enrolment mode works independently
of a workload agent.

## Configure the node

Set `NodeConfig.cluster` to `spiffe:/etc/hew/processor.json`. The part following
`spiffe:` is an absolute path to a JSON policy. The file has three required
fields and a 64 KiB size limit. For example, this processor accepts workers
and supervisors in its production trust domain.

```json
{
  "endpoint": "unix:///run/spire/sockets/agent.sock",
  "local_id": "spiffe://prod.example/processor",
  "peers": ["spiffe://prod.example/worker", "spiffe://prod.example/supervisor"]
}
```

Give the processor access to its local Unix socket and configure the agent
to attest the process and issue the specified workload ID. Protect the
policy file, socket and their parent directories against replacement.
The endpoint supplies both private keys and trust anchors. Hew uses a
local Unix domain socket on Unix and Windows. On Windows, use an agent
that listens on an AF_UNIX stream socket and specify an absolute drive
path such as `unix:///C:/Hew/agent.sock`. Protect its directory with a
Windows access control list. TCP endpoints, UNC paths and Windows named
pipes are refused.

Each peer must also list the processor's exact workload ID in its own policy.
IDs require a workload path, canonical lower-case trust domain and exact
case-sensitive path. All peers must belong to the local trust domain.
The trust bundle comes from the selected local SVID. Federated bundles
cannot extend peer permissions. The policy is read at startup.

## Identity and rotation

A SPIFFE ID represents the workload. Multiple replicas can share that ID.
Each replica needs its own node signing identity and incarnation. A workload
certificate by itself grants no actor access. A peer must receive an
explicit actor export before using it. Keep a separate key and journal per
persistent replica. Set `NodeConfig.key` to `":ephemeral:"` to generate a new
signing identity for a short-lived replica each time it starts.

The runtime waits up to five seconds for an initial `FetchX509SVID` response.
The agent must supply exactly one matching identity, its PKCS#8 private
key, and the trust bundle. The runtime validates the [X.509-SVID](https://spiffe.io/docs/latest/spiffe-specs/x509-svid/) chain and key
before installing them. Updates replace the key, chain, trust anchors and
revocation information together. When the agent sends CRLs, the entire
verified chain below the trust anchor must have current revocation coverage.

Each new connection performs a full mutual TLS 1.3 handshake with
`X25519MLKEM768`. Certificate renewal takes effect on the next handshake.
An established connection can continue through a renewal with unchanged
trust until the original local or peer chain expires. A change to the
trust bundle or revocation lists requires fresh admission. Expiry, stream
loss, invalid credentials and withdrawal of the local workload ID stop new
admissions and invalidate existing connections. Hew checks trust on reads,
writes and idle connections. Restoring the credentials cannot revive a closed
session. Hew reconnects to the agent with bounded backoff and resumes
admission after a valid update.
