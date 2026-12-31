//! Operator access to the same persistent credentials used by node admission.

use hew_runtime::node_signer::{NodeSigner, PublicKey, PUBLIC_KEY_LEN};

use crate::args::{NodeCommand, NodeSubcommand};

pub(crate) fn cmd_node(args: &NodeCommand) {
    match &args.command {
        NodeSubcommand::Identity(args) => finish("identity", identity(args)),
        NodeSubcommand::Authority(args) => {
            finish(
                "authority",
                hew_runtime::cluster_admission::authority_identity(&args.key),
            );
        }
        NodeSubcommand::Admit(args) => {
            let result = admit(args);
            if let Err(error) = result {
                crate::failure::exit(crate::failure::Kind::Command, error);
            }
        }
    }
}

fn finish(command: &str, result: std::io::Result<String>) {
    match result {
        Ok(value) => println!("{value}"),
        Err(error) => {
            crate::failure::exit(
                crate::failure::Kind::Command,
                format!("node {command}: {error}"),
            );
        }
    }
}

fn identity(args: &crate::args::NodeIdentityArgs) -> std::io::Result<String> {
    let signer = NodeSigner::load_or_create(&args.key)?;
    let credential = hew_runtime::peer_binding::hex_lower(signer.public().as_bytes());
    if args.format.is_json() {
        Ok(serde_json::json!({
            "credential": credential,
            "node_id": signer.node_id().to_string(),
        })
        .to_string())
    } else {
        Ok(credential)
    }
}

fn admit(args: &crate::args::NodeAdmissionArgs) -> std::io::Result<()> {
    let credential = match (&args.credential, &args.key) {
        (Some(hex), _) => parse_credential(hex)?,
        (None, Some(key)) => {
            hew_runtime::cluster_admission::check_authority(
                &args.authority,
                args.region.as_deref(),
            )?;
            NodeSigner::load_or_create(key)?.public()
        }
        (None, None) => unreachable!("clap requires --credential or --key"),
    };
    let bytes = hew_runtime::cluster_admission::issue_with_region(
        &args.authority,
        &credential,
        args.region.as_deref(),
    )?;
    hew_runtime::cluster_admission::write_bundle(&args.output, &bytes)
}

fn parse_credential(hex: &str) -> std::io::Result<PublicKey> {
    let invalid = |reason: String| std::io::Error::new(std::io::ErrorKind::InvalidInput, reason);
    let expected = || {
        invalid(format!(
            "expected the {} hexadecimal digits that `hew node identity` prints",
            2 * PUBLIC_KEY_LEN
        ))
    };
    if hex.len() == 64 {
        return Err(invalid(
            "this credential holds only Ed25519 and Hew now signs with ML-DSA-65 as well: \
             run `hew node identity` from this release on the node"
                .into(),
        ));
    }
    if !hex.len().is_multiple_of(2) {
        return Err(expected());
    }
    let public = hex
        .as_bytes()
        .chunks_exact(2)
        .map(|pair| {
            let digit = |byte: u8| char::from(byte).to_digit(16);
            u8::try_from(digit(pair[0])? * 16 + digit(pair[1])?).ok()
        })
        .collect::<Option<Vec<u8>>>()
        .ok_or_else(expected)?;
    PublicKey::try_from(public.as_slice()).map_err(|error| invalid(error.to_string()))
}
