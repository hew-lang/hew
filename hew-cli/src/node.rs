//! Operator access to the same persistent credentials used by node admission.

use crate::args::{NodeCommand, NodeIdentityTransport, NodeSubcommand};

pub(crate) fn cmd_node(args: &NodeCommand) {
    match &args.command {
        NodeSubcommand::Identity(args) => identity(args),
        NodeSubcommand::Authority(args) => {
            finish(
                "authority",
                hew_runtime::cluster_admission::authority_identity(&args.key),
            );
        }
        NodeSubcommand::Admit(args) => {
            let result = admit(args);
            if let Err(error) = result {
                eprintln!("node admit: {error}");
                std::process::exit(1);
            }
        }
    }
}

fn finish(command: &str, result: std::io::Result<String>) {
    match result {
        Ok(value) => println!("{value}"),
        Err(error) => {
            eprintln!("node {command}: {error}");
            std::process::exit(1);
        }
    }
}

fn admit(args: &crate::args::NodeAdmissionArgs) -> std::io::Result<()> {
    let credential = match (&args.credential, &args.key) {
        (Some(hex), _) => parse_credential(hex, args.transport)?,
        (None, Some(key)) => load_credential(key, args.transport)?,
        (None, None) => unreachable!("clap requires --credential or --key"),
    };
    let bytes = hew_runtime::cluster_admission::issue(&args.authority, &credential)?;
    hew_runtime::cluster_admission::write_bundle(&args.output, &bytes)
}

fn parse_credential(
    hex: &str,
    transport: NodeIdentityTransport,
) -> std::io::Result<hew_runtime::peer_binding::PeerCredential> {
    use hew_runtime::peer_binding::PeerCredential;
    let invalid = || {
        std::io::Error::new(
            std::io::ErrorKind::InvalidInput,
            "invalid transport credential",
        )
    };
    if !hex.len().is_multiple_of(2)
        || hex.is_empty()
        || !hex.bytes().all(|byte| byte.is_ascii_hexdigit())
    {
        return Err(invalid());
    }
    let bytes = hex
        .as_bytes()
        .chunks_exact(2)
        .map(|pair| {
            let text = std::str::from_utf8(pair).map_err(|_| invalid())?;
            u8::from_str_radix(text, 16).map_err(|_| invalid())
        })
        .collect::<Result<Vec<_>, _>>()?;
    Ok(match transport {
        NodeIdentityTransport::Tcp => {
            PeerCredential::NoiseKey(bytes.try_into().map_err(|_| invalid())?)
        }
        NodeIdentityTransport::QuicMesh => PeerCredential::Spki(bytes),
    })
}

/// Load or create the identity in `key` and return its public credential.
fn load_credential(
    key: &std::path::Path,
    transport: NodeIdentityTransport,
) -> std::io::Result<hew_runtime::peer_binding::PeerCredential> {
    use hew_runtime::peer_binding::PeerCredential;
    let failed = |error: String| std::io::Error::other(error);
    match transport {
        NodeIdentityTransport::Tcp => hew_runtime::encryption::noise_identity_load_or_create(key)
            .map(|identity| PeerCredential::NoiseKey(identity.public()))
            .map_err(failed),
        NodeIdentityTransport::QuicMesh => {
            hew_runtime::quic_mesh::mesh_identity_load_or_create(key)
                .map(|identity| PeerCredential::Spki(identity.spki().to_vec()))
                .map_err(|error| failed(error.to_string()))
        }
    }
}

fn identity(args: &crate::args::NodeIdentityArgs) {
    use hew_runtime::peer_binding::PeerCredential;
    match load_credential(&args.key, args.transport) {
        Ok(credential) => {
            let bytes: &[u8] = match &credential {
                PeerCredential::NoiseKey(key) => key,
                PeerCredential::Spki(spki) => spki,
            };
            let public = hew_runtime::peer_binding::hex_lower(bytes);
            if args.json {
                let record = serde_json::json!({
                    "credential": public,
                    "node_id": credential.node_id().to_string(),
                });
                println!("{record}");
            } else {
                println!("{public}");
            }
        }
        Err(error) => {
            eprintln!("node identity: {error}");
            std::process::exit(1);
        }
    }
}
