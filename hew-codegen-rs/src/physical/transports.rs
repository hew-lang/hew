//! Only the selected carrier initializers become native executable link roots.

use super::*;
use hew_cabi::node::{ALL, QUIC, TCP, UNIX};
use hew_mir::physical::debug_names::C_ENTRY_DEBUG_NAME;
use inkwell::values::{BasicValue, CallSiteValue};

fn infer(verified: &VerifiedPhysicalModule) -> u8 {
    let Some(endpoints) = verified.node_endpoint_prefixes() else {
        return ALL;
    };
    let mut mask = 0;
    for endpoint in endpoints {
        // A logical name resolves at deployment. Invalid addresses must
        // reach the runtime parser and report the same configuration error.
        mask |= endpoint
            .split_once("://")
            .and_then(|(scheme, _)| hew_cabi::node::carrier(scheme))
            .unwrap_or(ALL);
    }
    if mask == 0 {
        ALL
    } else {
        mask
    }
}

/// Decide after global DCE. A helper that never runs must neither import
/// carrier implementations nor cause a single-process build to fail.
pub(super) fn register<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
    verified: &VerifiedPhysicalModule,
    explicit: Option<u8>,
) -> CodegenResult<()> {
    let Some(entry) = module.get_function(C_ENTRY_DEBUG_NAME) else {
        // Object-only libraries rely on their embedding process.
        return Ok(());
    };
    if !["hew_node_api_start_config", "hew_node_start"]
        .iter()
        .any(|symbol| {
            module.get_function(symbol).is_some_and(|f| {
                f.as_global_value()
                    .as_pointer_value()
                    .get_first_use()
                    .is_some()
            })
        })
    {
        return Ok(());
    }
    let mask = explicit.unwrap_or_else(|| infer(verified));
    if mask == 0 {
        return Err(CodegenError::Link(
            "Node.start requires node support. Remove --transports=none or select a carrier."
                .into(),
        ));
    }
    // The image version check must precede any other call into the runtime.
    let image = module.get_function("hew_image_register");
    let next = entry
        .get_first_basic_block()
        .and_then(|block| {
            block.get_instructions().find(|instruction| {
                CallSiteValue::try_from(*instruction)
                    .is_ok_and(|call| image.is_some() && call.get_called_fn_value() == image)
            })
        })
        .and_then(|call| call.get_next_instruction())
        .ok_or_else(|| CodegenError::FailClosed("native entry lost image registration".into()))?;
    let builder = ctx.create_builder();
    builder.position_before(&next);
    for (carrier, symbol) in [
        (UNIX, "hew_node_enable_unix"),
        (TCP, "hew_node_enable_tcp"),
        (QUIC, "hew_node_enable_quic"),
    ] {
        if mask & carrier != 0 {
            let enable = runtime_abi::declare(ctx, module, symbol)?;
            builder
                .build_call(enable, &[], "")
                .llvm_ctx("register node carrier")?;
        }
    }
    verify_bounded(module)
}
