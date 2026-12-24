//! Operator access to the same persistent credentials used by node admission.

use hew_runtime::node_signer::NodeSigner;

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
    let credential = hew_runtime::peer_binding::hex_lower(&signer.public());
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
        (None, Some(key)) => NodeSigner::load_or_create(key)?.public(),
        (None, None) => unreachable!("clap requires --credential or --key"),
    };
    let bytes = hew_runtime::cluster_admission::issue_with_region(
        &args.authority,
        &credential,
        args.region.as_deref(),
    )?;
    hew_runtime::cluster_admission::write_bundle(&args.output, &bytes)
}

fn parse_credential(hex: &str) -> std::io::Result<[u8; 32]> {
    let invalid = || {
        std::io::Error::new(
            std::io::ErrorKind::InvalidInput,
            "expected a node signing key of 64 hexadecimal digits",
        )
    };
    let mut public = [0; 32];
    if hex.len() != public.len() * 2 || !hex.bytes().all(|byte| byte.is_ascii_hexdigit()) {
        return Err(invalid());
    }
    for (byte, pair) in public.iter_mut().zip(hex.as_bytes().chunks_exact(2)) {
        let text = std::str::from_utf8(pair).map_err(|_| invalid())?;
        *byte = u8::from_str_radix(text, 16).map_err(|_| invalid())?;
    }
    Ok(public)
}
