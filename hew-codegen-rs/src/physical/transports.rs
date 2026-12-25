//! Only the selected carrier initializers become native executable link roots.

use super::*;
use hew_cabi::node::{ALL, QUIC, TCP, UNIX};
use hew_mir::physical::debug_names::C_ENTRY_DEBUG_NAME;
use inkwell::values::{BasicValue, CallSiteValue, InstructionValue};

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

/// Enables the selected carriers when the program is emitted in units.
const CARRIER_HOOK: &str = "__hew_node_carriers";

/// Whether `module` can start a node.
pub(super) fn starts_node(module: &Module<'_>) -> bool {
    ["hew_node_api_start_config", "hew_node_start"]
        .iter()
        .any(|symbol| {
            module.get_function(symbol).is_some_and(|f| {
                f.as_global_value()
                    .as_pointer_value()
                    .get_first_use()
                    .is_some()
            })
        })
}

/// Position a builder where the C entry has checked the image version, which
/// must precede any other call into the runtime.
fn after_image_registration<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
    entry: FunctionValue<'ctx>,
) -> CodegenResult<Builder<'ctx>> {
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
    Ok(builder)
}

fn enable_carriers<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
    builder: &Builder<'ctx>,
    verified: &VerifiedPhysicalModule,
    explicit: Option<u8>,
) -> CodegenResult<()> {
    let mask = explicit.unwrap_or_else(|| infer(verified));
    if mask == 0 {
        return Err(CodegenError::Link(
            "Node.start requires node support. Remove --transports=none or select a carrier."
                .into(),
        ));
    }
    enable(ctx, module, builder, mask)
}

fn enable<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
    builder: &Builder<'ctx>,
    mask: u8,
) -> CodegenResult<()> {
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
    Ok(())
}

/// Enable every carrier in a program whose first node may come with a patch.
/// It runs against the shared runtime, which holds them all.
pub(super) fn register_all<'ctx>(ctx: &'ctx Context, module: &Module<'ctx>) -> CodegenResult<()> {
    let Some(entry) = module.get_function(C_ENTRY_DEBUG_NAME) else {
        return Ok(());
    };
    let builder = after_image_registration(ctx, module, entry)?;
    enable(ctx, module, &builder, ALL)?;
    verify_bounded(module)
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
    if !starts_node(module) {
        return Ok(());
    }
    let builder = after_image_registration(ctx, module, entry)?;
    enable_carriers(ctx, module, &builder, verified, explicit)?;
    verify_bounded(module)
}

/// Call the carrier hook from the C entry of a program about to be divided.
/// Returns that call. Whether it needs carriers is only known once every unit is optimized, and
/// [`define_hook`] answers that.
pub(super) fn call_hook<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
) -> CodegenResult<Option<InstructionValue<'ctx>>> {
    let Some(entry) = module.get_function(C_ENTRY_DEBUG_NAME) else {
        return Ok(None);
    };
    if !starts_node(module) {
        return Ok(None);
    }
    let builder = after_image_registration(ctx, module, entry)?;
    let call = builder
        .build_call(declare_hook(ctx, module), &[], "")
        .llvm_ctx("call node carrier hook")?;
    Ok(Some(call.try_as_basic_value().unwrap_instruction()))
}

/// Define the hook [`call_hook`] calls, empty unless some unit starts a node.
pub(super) fn define_hook<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
    verified: &VerifiedPhysicalModule,
    explicit: Option<u8>,
    starts_node: bool,
) -> CodegenResult<()> {
    let hook = declare_hook(ctx, module);
    let builder = ctx.create_builder();
    builder.position_at_end(ctx.append_basic_block(hook, "entry"));
    if starts_node {
        enable_carriers(ctx, module, &builder, verified, explicit)?;
    }
    builder
        .build_return(None)
        .llvm_ctx("return from node carrier hook")?;
    Ok(())
}

fn declare_hook<'ctx>(ctx: &'ctx Context, module: &Module<'ctx>) -> FunctionValue<'ctx> {
    let hook = module.add_function(
        CARRIER_HOOK,
        ctx.void_type().fn_type(&[], false),
        Some(Linkage::External),
    );
    hook.as_global_value()
        .set_visibility(inkwell::GlobalVisibility::Hidden);
    hook
}
