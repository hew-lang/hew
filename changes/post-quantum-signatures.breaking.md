### Source changes

#### Standard library API

**`std.crypto.sign` signs with ML-DSA-65 and Ed25519 together unless you name
an algorithm.** The combination is designed to resist forgery by a quantum
computer. To keep existing Ed25519 keys and signatures, pass `.Ed25519`; the
bytes are the same as before.

```hew,ignore
// Before
let key = sign.from_seed(seed).expect("seed");
let public: bytes = key.public_key();
let valid = sign.verify(message, signature, public);

// After
let key = sign.from_secret(seed, .Ed25519).expect("seed");
let public: bytes = key.public_key().to_bytes();
let sender = sign.public_key(public, .Ed25519).expect("public key");
let valid = sender.verify(message, signature);
```

| Before                                    | After                                                 |
| ----------------------------------------- | ----------------------------------------------------- |
| `sign.from_seed(sign.generate_seed())`    | `sign.generate(.Ed25519)`                             |
| `sign.from_seed(seed)`                    | `sign.from_secret(seed, .Ed25519)`                    |
| `sign.from_expanded(expanded)`            | `sign.from_secret(expanded, .Ed25519)`                |
| `key.expanded()`                          | `key.secret()`, the 32-byte seed when the key has one |
| `key.public_key()`                        | `key.public_key().to_bytes()`                         |
| `sign.verify(message, signature, public)` | `sign.public_key(public, .Ed25519)`, then `verify`    |

`sign.from_pkcs8` still loads Ed25519 documents, and `key.algorithm()` returns
what a document held. Always name `.Ed25519` when you load a 64-byte expanded
key: the combined secret has 64 bytes as well, so the wrong default would give
you a different key. `KeyError` has a new variant, `WrongAlgorithm`.

When Hew programs are at both ends, use the default. It needs new keys, a public
key is 1984 bytes and a signature 3373 bytes, against 32 and 64 for Ed25519, and
signing one message twice gives two different signatures.

### Native, ABI and wire changes

**Every cluster node needs a new key and a new enrolment.** Nodes now sign with
ML-DSA-65 and Ed25519 together, over node protocol version 16. Nodes on
earlier versions cannot join, and Hew refuses their key files, authority keys
and enrolments. Each `NodeId` changes, so update any filter or service grant
that names one.

Upgrade the whole cluster together:

1. Stop every node.
2. Move the old files away: the authority key, and each node's key, its
   `.hew-state` journal and its enrolment.
3. Create a new authority: `hew node authority --key authority.key`.
4. Issue each node a key and an enrolment:
   `hew node admit --authority authority.key --key node.key --output node.enrollment`.
   For a node that keeps its key on its own machine, run
   `hew node identity --key node.key` there and pass the credential it prints
   with `--credential` in place of `--key`. Add `--region` where you used it.
5. Install the files, rebuild every program with this release and start the
   nodes.

With SPIFFE admission there is no authority or enrolment: move each node's key
and `.hew-state` journal away, and the node creates a new key when it starts.

`Node.identity_key()`, `hew node identity` and `hew_node_api_identity_key`
return 3968 hexadecimal digits instead of 64. Widen any fixed-size field that
stores one, or store the 32-digit `NodeId`.

The `hew_ed25519_*` functions are gone from the C ABI. Use the `hew_sign_*`
functions, which take the algorithm: 0 for the combination, 1 for Ed25519.
