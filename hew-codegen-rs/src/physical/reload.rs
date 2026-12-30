//! Slots through which a running program's code is replaced (`hew live`).
//!
//! A replaceable body keeps its private ABI but moves behind a stub that loads
//! the body's address from a slot on each call. Everything that referred to
//! the body refers to the stub, so an actor's dispatch identity outlives the
//! code it runs. A patch image is the whole program compiled again. Its bodies
//! take over the slots of earlier images that its [`ReloadPlan`] names.

use super::*;
use hew_cabi::reload::SYMBOL_RELOAD_IMAGE;
use hew_mir::physical::{CallableInstance, PhysicalCallable, SemActor};
use hew_types::{DeclarationKind, DefId};
use inkwell::types::StructType;
use inkwell::values::{BasicValue, LLVMTailCallKind};
use inkwell::AtomicOrdering;

/// What a slot replaces.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ReloadKind {
    /// A function, method, handler body or lifecycle hook.
    Function,
    /// The message dispatch of one concrete actor type.
    Actor {
        /// The actor's state type and a digest of what it is built from. The
        /// names of the actor's own fields are not part of it.
        state: String,
        handlers: Vec<ReloadHandler>,
    },
}

/// One receive handler as a sender compiled earlier addresses it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReloadHandler {
    pub name: String,
    pub message_id: u32,
    /// The message and reply types, each with a digest of what it is built
    /// from.
    pub signature: String,
}

/// One slot of an image, in slot order.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReloadSlot {
    /// Identifies the same declaration and type arguments across images.
    pub key: String,
    /// The declaration's path, such as `shop.Cart`, and the name it is
    /// written with.
    pub declaration: String,
    pub name: String,
    /// The private ABI a replacement must match: how values are passed, and
    /// each type by name with a digest of everything it is built from.
    pub signature: String,
    pub kind: ReloadKind,
}

/// The slot of an earlier image that a slot of this image takes over.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ReloadRedirect {
    pub generation: u32,
    pub slot: u32,
    pub replacement: u32,
}

/// Emit a program whose code can be replaced, or a patch for one.
#[derive(Debug, Clone, Default)]
pub struct ReloadPlan {
    /// Zero emits the program itself. A patch has no process entry.
    pub generation: u32,
    pub redirects: Vec<ReloadRedirect>,
}

enum Target<'a> {
    Callable(&'a PhysicalCallable),
    Dispatch(&'a SemActor),
}

/// The slots an image of `verified` has.
///
/// # Errors
/// Returns an error when a body has no callable.
pub fn reload_slots(verified: &VerifiedPhysicalModule) -> CodegenResult<Vec<ReloadSlot>> {
    slots(verified.module())
}

pub(super) fn slots(module: &PhysicalModule) -> CodegenResult<Vec<ReloadSlot>> {
    Ok(targets(module)?.into_iter().map(|(_, slot)| slot).collect())
}

/// The functions that hash and compare one type of key, by path.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct KeyFunctions {
    /// The `hash` and `eq` methods of the key and its parts.
    pub methods: BTreeSet<String>,
    /// Those and every function they can call.
    pub reached: BTreeSet<String>,
}

/// The functions that decide where the maps and sets of `verified` keep their
/// keys, by type of key.
///
/// # Errors
/// Returns an error when a call names no body.
pub fn key_functions(
    verified: &VerifiedPhysicalModule,
) -> CodegenResult<BTreeMap<String, KeyFunctions>> {
    let module = verified.module();
    let paths = |bodies: &BTreeSet<CallableId>| {
        bodies
            .iter()
            .map(|id| module.callables[id.0 as usize].declaration)
            .filter(|declaration| is_program_declaration(module, *declaration))
            .map(|declaration| module.defs.path(declaration).to_owned())
            .collect()
    };
    let keys = module
        .key_bodies()
        .map_err(|error| CodegenError::FailClosed(error.to_string()))?;
    Ok(keys
        .into_iter()
        .map(|(ty, bodies)| {
            let functions = KeyFunctions {
                methods: paths(&bodies.selected),
                reached: paths(&bodies.reached),
            };
            (ty.to_string(), functions)
        })
        .collect())
}

/// The wire schema of each metadata key `verified` reads, by key. A process
/// holds one schema per key, in whatever image it is.
#[must_use]
pub fn metadata_schemas(verified: &VerifiedPhysicalModule) -> BTreeMap<u64, u64> {
    let terminators = verified
        .module()
        .functions
        .iter()
        .flat_map(|function| &function.blocks)
        .map(|block| &block.terminator);
    terminators
        .filter_map(|terminator| match terminator {
            PhysicalTerminator::WireCodec { codec, .. } => match codec.direction {
                hew_types::CodecDirection::MetaGet(key) => Some((key.identity, key.schema)),
                _ => None,
            },
            _ => None,
        })
        .collect()
}

/// The instance of an actor, which its supervisors' interceptors specialize.
fn actor_instance(actor: &SemActor) -> String {
    format!("{}{}", actor.handle_ty, arguments(&actor.interceptor_chain))
}

/// A lambda actor's path is its position in the source, which an edit moves.
/// It keeps the code it was started with, as a closure does.
fn is_lambda(module: &PhysicalModule, declaration: DefId) -> bool {
    module.defs.path(declaration).contains("#lambda")
}

fn is_program_declaration(module: &PhysicalModule, declaration: DefId) -> bool {
    // A trait's default body belongs to no module once it has a receiver.
    if module.defs.kind(declaration) == DeclarationKind::DefaultImplMethod {
        return true;
    }
    module
        .defs
        .module(declaration)
        .is_some_and(|owner| !module.defs.is_standard_library(owner))
}

/// `ty` by name, with a digest of the storage and the declarations it is built
/// from, and of how its values are copied and released. Storage alone does not
/// show that two fields were swapped, or that a name now means another
/// module's type. A stored value keeps the copy and the release it was made
/// with, so code that expects others cannot take it over.
fn data(module: &PhysicalModule, ty: &ResolvedTy) -> String {
    use std::hash::{DefaultHasher, Hash, Hasher};
    let mut hasher = DefaultHasher::new();
    format!("{:?}", module.layout(ty).ok()).hash(&mut hasher);
    let mut seen = BTreeSet::new();
    let mut pending = vec![ty];
    while let Some(ty) = pending.pop() {
        if !seen.insert(ty) {
            continue;
        }
        ty.to_string().hash(&mut hasher);
        pending.extend(components(ty));
        if let Some(managed) = module.managed_types.get(ty) {
            let recipe = &managed.recipe;
            recipe.clone.is_some().hash(&mut hasher);
            if let Some(CloneAction::User(clone)) = recipe.clone {
                let clone = &module.callables[clone.0 as usize];
                module.defs.path(clone.declaration).hash(&mut hasher);
            }
            // A type's own `close` can go while a field's `close` leaves the
            // effects below as they were.
            if let Some(DestroyAction::Resource(id)) = recipe.destroy {
                let release = &module.resources[id.0 as usize].release;
                release
                    .close_callable()
                    .map(|close| {
                        let close = &module.callables[close.0 as usize];
                        module.defs.path(close.declaration)
                    })
                    .hash(&mut hasher);
            }
            let effects = &module.releases;
            recipe
                .destroy
                .map(|action| {
                    (
                        effects.runs_user_code(action),
                        effects.raises_fault(action),
                        effects.suspends(action),
                    )
                })
                .hash(&mut hasher);
        }
        for field in module.debug.records.get(ty).into_iter().flatten() {
            field.name.hash(&mut hasher);
            pending.push(&field.ty);
        }
        for variant in module.debug.enums.get(ty).into_iter().flatten() {
            variant.name.hash(&mut hasher);
            for field in &variant.fields {
                field.name.hash(&mut hasher);
                pending.push(&field.ty);
            }
        }
        // Every table of one trait object has the same methods.
        if let Some(table) = module.vtables.iter().find(|table| table.dyn_ty == *ty) {
            for slot in &table.slots {
                module.defs.path(slot.method).hash(&mut hasher);
                format!("{:?}", (slot.receiver, slot.slot, slot.is_resumable)).hash(&mut hasher);
                pending.extend(slot.signature.params.iter().map(|parameter| &parameter.ty));
                pending.push(&slot.signature.return_ty);
            }
        }
        // A supervisor's handle reaches its children by position.
        for supervisor in &module.supervisors {
            if supervisor.handle_ty == *ty {
                for child in &supervisor.children {
                    (&child.name, child.is_set).hash(&mut hasher);
                }
            }
        }
    }
    format!("{ty} {:016x}", hasher.finish())
}

/// The types written inside `ty`.
fn components(ty: &ResolvedTy) -> Vec<&ResolvedTy> {
    match ty {
        ResolvedTy::GenericCallable { callable, .. } => vec![callable],
        ResolvedTy::Tuple(types) | ResolvedTy::Named { args: types, .. } => types.iter().collect(),
        ResolvedTy::Array(element, _)
        | ResolvedTy::Slice(element)
        | ResolvedTy::Task(element)
        | ResolvedTy::Pointer {
            pointee: element, ..
        }
        | ResolvedTy::Borrow { pointee: element } => vec![element],
        ResolvedTy::Generator {
            yields, returns, ..
        } => vec![yields, returns],
        ResolvedTy::Function { params, ret, .. } | ResolvedTy::Closure { params, ret, .. } => {
            let params = params.iter().map(|parameter| &parameter.ty);
            params.chain([&**ret]).collect()
        }
        ResolvedTy::TraitObject { traits } => traits
            .iter()
            .flat_map(|bound| {
                let bindings = bound.assoc_bindings.iter().map(|(_, ty)| ty);
                bound.args.iter().chain(bindings)
            })
            .collect(),
        _ => Vec::new(),
    }
}

fn arguments(types: &[ResolvedTy]) -> String {
    types.iter().map(|ty| format!("[{ty}]")).collect()
}

fn targets(module: &PhysicalModule) -> CodegenResult<Vec<(Target<'_>, ReloadSlot)>> {
    let mut members = BTreeMap::new();
    for actor in &module.actors {
        let owned = actor
            .handlers
            .iter()
            .map(|handler| handler.callable)
            .chain(actor.init)
            .chain(actor.start)
            .chain(actor.stop.iter().copied())
            .chain(actor.crash)
            .chain(actor.exit)
            .chain(actor.down)
            .chain(actor.methods.iter().copied());
        for member in owned {
            members.insert(member, actor);
        }
    }
    let mut targets = Vec::new();
    for function in &module.functions {
        let callable = callable(module, function.callable)?;
        if module.entry_callable == Some(callable.id)
            || !is_program_declaration(module, callable.declaration)
            || is_lambda(module, callable.declaration)
        {
            continue;
        }
        let path = module.defs.path(callable.declaration);
        let key = match &callable.instance {
            CallableInstance::Monomorphic => path.to_owned(),
            CallableInstance::Generic(instance) => {
                format!("{path}{}", arguments(&instance.type_args))
            }
            CallableInstance::ActorMember { type_args } => {
                let Some(actor) = members.get(&callable.id) else {
                    continue;
                };
                format!(
                    "{path} of {}{}",
                    actor_instance(actor),
                    arguments(type_args)
                )
            }
            // The other bodies belong to one caller, which is replaced whole.
            _ => continue,
        };
        let mut signature = String::new();
        for parameter in &callable.params {
            signature += &format!("{} {:?}, ", data(module, &parameter.ty), parameter.carrier);
        }
        signature += &if callable.has_return_slot() {
            format!("-> {}", data(module, &callable.return_ty))
        } else {
            format!("-> {}", callable.return_ty)
        };
        if callable.is_resumable {
            signature += " suspends";
        }
        if callable.receiver_handback {
            signature += " returns its receiver";
        }
        targets.push((
            Target::Callable(callable),
            ReloadSlot {
                key,
                declaration: path.to_owned(),
                name: module.defs.name(callable.declaration).to_string(),
                signature,
                kind: ReloadKind::Function,
            },
        ));
    }
    for actor in &module.actors {
        if !is_program_declaration(module, actor.declaration)
            || is_lambda(module, actor.declaration)
        {
            continue;
        }
        let handlers = actor
            .handlers
            .iter()
            .map(|handler| {
                let mut signature = String::new();
                for parameter in &handler.params {
                    signature += &data(module, parameter);
                    signature += ", ";
                }
                signature += &format!("-> {}", data(module, &handler.return_ty));
                if let Some(element) = &handler.stream {
                    signature += &format!(" streams {}", data(module, element));
                }
                if let Some(period) = handler.every_ns {
                    signature += &format!(" every {period}");
                }
                Ok(ReloadHandler {
                    name: handler.name.clone(),
                    message_id: handler.message_id,
                    signature,
                })
            })
            .collect::<CodegenResult<_>>()?;
        targets.push((
            Target::Dispatch(actor),
            ReloadSlot {
                key: format!("actor {}", actor_instance(actor)),
                declaration: module.defs.path(actor.declaration).to_owned(),
                name: module.defs.name(actor.declaration).to_string(),
                signature: String::new(),
                kind: ReloadKind::Actor {
                    state: data(module, &actor.state_ty),
                    handlers,
                },
            },
        ));
    }
    // A key two bodies share identifies neither of them.
    let mut uses = BTreeMap::new();
    for (_, slot) in &targets {
        *uses.entry(slot.key.clone()).or_insert(0) += 1;
    }
    targets.retain(|(_, slot)| uses[&slot.key] == 1);
    Ok(targets)
}

/// Move each replaceable body behind its slot and publish the image record.
pub(super) fn emit<'ctx>(
    emitter: &ModuleEmitter<'ctx, '_>,
    plan: &ReloadPlan,
) -> CodegenResult<()> {
    let ctx = emitter.ctx;
    let pointer = ctx.ptr_type(AddressSpace::default());
    let int = ctx.i32_type();
    let mut slots = Vec::new();
    let mut entries = Vec::new();
    let mut bodies = Vec::new();
    for (index, (target, _)) in targets(emitter.module)?.iter().enumerate() {
        let body = match target {
            Target::Callable(callable) if callable.is_resumable => {
                emitter.ramps.get(&callable.id).copied()
            }
            Target::Callable(callable) => emitter.functions.get(&callable.id).copied(),
            Target::Dispatch(actor) => emitter
                .llvm
                .get_function(&actor::symbol(actor.id, "dispatch")),
        }
        .filter(|body| body.count_basic_blocks() > 0)
        .ok_or_else(|| CodegenError::FailClosed("a replaceable body was not emitted".into()))?;
        let slot = emitter
            .llvm
            .add_global(pointer, None, &format!("hew.reload.slot.{index}"));
        slot.set_linkage(Linkage::Internal);
        let entry = stub(emitter, body, slot.as_pointer_value())?;
        let address = body.as_global_value().as_pointer_value();
        slot.set_initializer(&address);
        slots.push(slot.as_pointer_value());
        entries.push(entry.as_global_value().as_pointer_value());
        bodies.push(address);
    }

    let table = |name: &str, values: &[PointerValue<'ctx>]| {
        let count = u32::try_from(values.len())
            .map_err(|_| CodegenError::FailClosed("too many replaceable bodies".into()))?;
        let global = emitter
            .llvm
            .add_global(pointer.array_type(count), None, name);
        global.set_linkage(Linkage::Internal);
        global.set_constant(true);
        global.set_initializer(&pointer.const_array(values));
        Ok::<_, CodegenError>((global.as_pointer_value(), count))
    };
    let (slot_table, slot_count) = table("hew.reload.slots", &slots)?;
    let (entry_table, _) = table("hew.reload.entries", &entries)?;

    let redirect_type = ctx.struct_type(&[int.into(), int.into(), pointer.into()], false);
    let redirects = plan
        .redirects
        .iter()
        .map(|redirect| {
            let body = bodies.get(redirect.replacement as usize).ok_or_else(|| {
                CodegenError::FailClosed("a replacement names a slot this image lacks".into())
            })?;
            Ok(redirect_type.const_named_struct(&[
                int.const_int(u64::from(redirect.generation), false).into(),
                int.const_int(u64::from(redirect.slot), false).into(),
                (*body).into(),
            ]))
        })
        .collect::<CodegenResult<Vec<_>>>()?;
    let redirect_count = u32::try_from(redirects.len())
        .map_err(|_| CodegenError::FailClosed("too many replaced bodies".into()))?;
    let redirect_table = emitter.llvm.add_global(
        redirect_type.array_type(redirect_count),
        None,
        "hew.reload.redirects",
    );
    redirect_table.set_linkage(Linkage::Internal);
    redirect_table.set_constant(true);
    redirect_table.set_initializer(&redirect_type.const_array(&redirects));

    let initialize = if plan.generation == 0 {
        pointer.const_null()
    } else {
        let function = emitter.llvm.add_function(
            "hew.reload.initialize",
            ctx.void_type().fn_type(&[], false),
            Some(Linkage::Internal),
        );
        let builder = ctx.create_builder();
        builder.position_at_end(ctx.append_basic_block(function, "entry"));
        emitter.emit_actor_observe_registration(&builder, str::to_owned)?;
        builder
            .build_return(None)
            .llvm_ctx("finish patch registration")?;
        function.as_global_value().as_pointer_value()
    };

    let image_type = image_type(ctx);
    let image = emitter
        .llvm
        .get_global(SYMBOL_RELOAD_IMAGE)
        .unwrap_or_else(|| {
            emitter
                .llvm
                .add_global(image_type, None, SYMBOL_RELOAD_IMAGE)
        });
    image.set_constant(true);
    image.set_initializer(&image_type.const_named_struct(&[
        int.const_int(u64::from(plan.generation), false).into(),
        int.const_int(u64::from(slot_count), false).into(),
        int.const_int(u64::from(redirect_count), false).into(),
        slot_table.into(),
        entry_table.into(),
        redirect_table.as_pointer_value().into(),
        initialize.into(),
    ]));
    Ok(())
}

/// Give `body` a stub that jumps to whatever `slot` holds, and point every use
/// of the body at the stub. The jump leaves no frame of its own.
fn stub<'ctx>(
    emitter: &ModuleEmitter<'ctx, '_>,
    body: FunctionValue<'ctx>,
    slot: PointerValue<'ctx>,
) -> CodegenResult<FunctionValue<'ctx>> {
    let name = body.get_name().to_string_lossy().into_owned();
    let ty = body.get_type();
    let entry = emitter
        .llvm
        .add_function(&format!("{name}$entry"), ty, Some(Linkage::Internal));
    body.replace_all_uses_with(entry);
    let builder = emitter.ctx.create_builder();
    builder.position_at_end(emitter.ctx.append_basic_block(entry, "entry"));
    let pointer = emitter.ctx.ptr_type(AddressSpace::default());
    let current = builder
        .build_load(pointer, slot, "current")
        .llvm_ctx("load the current body")?;
    let load = current
        .as_instruction_value()
        .ok_or_else(|| CodegenError::FailClosed("slot load is not an instruction".into()))?;
    load.set_atomic_ordering(AtomicOrdering::Acquire)
        .map_err(|error| CodegenError::FailClosed(error.to_string()))?;
    load.set_alignment(emitter.target_data.get_abi_alignment(&pointer))
        .map_err(|error| CodegenError::FailClosed(error.to_string()))?;
    let arguments = entry
        .get_param_iter()
        .map(Into::into)
        .collect::<Vec<BasicMetadataValueEnum<'ctx>>>();
    let call = builder
        .build_indirect_call(ty, current.into_pointer_value(), &arguments, "result")
        .llvm_ctx("enter the current body")?;
    call.set_tail_call_kind(LLVMTailCallKind::LLVMTailCallKindMustTail);
    let result = call
        .try_as_basic_value()
        .basic()
        .ok_or_else(|| CodegenError::FailClosed("a replaceable body returns nothing".into()))?;
    builder
        .build_return(Some(&result))
        .llvm_ctx("return from the current body")?;
    Ok(entry)
}

/// Offer the program's slots to the runtime from its C entry.
pub(super) fn start<'ctx>(
    emitter: &ModuleEmitter<'ctx, '_>,
    builder: &Builder<'ctx>,
) -> CodegenResult<()> {
    let ctx = emitter.ctx;
    let pointer = ctx.ptr_type(AddressSpace::default());
    let start = get_or_declare_external(
        &emitter.llvm,
        "hew_reload_start",
        ctx.void_type().fn_type(&[pointer.into()], false),
    )?;
    let image = emitter
        .llvm
        .add_global(image_type(ctx), None, SYMBOL_RELOAD_IMAGE);
    builder
        .build_call(start, &[image.as_pointer_value().into()], "")
        .llvm_ctx("offer the program's slots")?;
    Ok(())
}

/// Mirrors [`hew_cabi::reload::HewReloadImage`].
fn image_type(ctx: &Context) -> StructType<'_> {
    let int = ctx.i32_type();
    let pointer = ctx.ptr_type(AddressSpace::default());
    ctx.struct_type(
        &[
            int.into(),
            int.into(),
            int.into(),
            pointer.into(),
            pointer.into(),
            pointer.into(),
            pointer.into(),
        ],
        false,
    )
}
