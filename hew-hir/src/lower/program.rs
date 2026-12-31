//! Whole-program lowering entry point.

use super::*;
use hew_parser::ast::Ident;

#[must_use]
#[allow(
    clippy::too_many_lines,
    reason = "three structured passes (fn pre-pass, record/type-decl pre-pass, \
              source-order emit) read more clearly here than across helpers"
)]
pub fn lower_program(
    program: &Program,
    type_check_output: &TypeCheckOutput,
    _ctx: &ResolutionCtx,
    target_arch: TargetArch,
) -> LowerOutput {
    let program = type_check_output
        .normalized_program
        .as_ref()
        .map_or(program, |normalized| &normalized.program);
    let mut ctx = LowerCtx::new(type_check_output, target_arch);
    let entry_exit_plan = type_check_output.entry_exit_plan.clone();
    // Borrow the checker's declaration uses once for all private-helper walks.
    // Source order lets each item query only its own file and span.
    let mut declaration_uses: Vec<_> = type_check_output
        .resolutions
        .iter()
        .filter_map(|(site, resolution)| match resolution {
            Resolution::Def(declaration) | Resolution::Member(declaration) => {
                Some((site, declaration))
            }
            _ => None,
        })
        .collect();
    declaration_uses.sort_unstable_by_key(|(site, _)| (site.module_idx, site.start));
    // Every index a module owns — one per source file, so a directory module's
    // peers all carry their assembled module's name.
    let span_indices = type_check_output.file_span_indices.as_ref();
    // The checker selected this module's full canonical source as the builtin
    // declaration authority. HIR emits that source through its prelude and
    // callable projections below; the ordinary imported-module walks must not
    // realize the same declaration identities a second time.
    let selected_builtin_graph_module = program.module_graph.as_ref().and_then(|graph| {
        graph.topo_order.iter().find(|module_id| {
            module_id.dotted() == "std.builtins"
                && type_check_output.canonical_std_modules.contains(*module_id)
        })
    });
    if let Some(root) = ctx.defs.root_module() {
        ctx.declaration_module_by_file_index.insert(0, root);
    }
    if let Some(graph) = &program.module_graph {
        for module_id in &graph.topo_order {
            if *module_id == graph.root {
                continue;
            }
            let Some(module) = graph.modules.get(module_id) else {
                continue;
            };
            if module.source_paths.is_empty() {
                if let (Some(index), Some(identity_module)) = (
                    span_indices.module_base(module_id),
                    ctx.defs.module_for_path(&module_id.dotted()),
                ) {
                    ctx.declaration_module_by_file_index
                        .insert(index, identity_module);
                }
                continue;
            }
            for source in &module.source_paths {
                if let (Some(index), Some(identity_module)) = (
                    span_indices.path_index(source),
                    ctx.defs.module_for_source(source),
                ) {
                    ctx.declaration_module_by_file_index
                        .insert(index, identity_module);
                }
            }
            // Span indices are per (module, file), so a file that is both a
            // directory module's peer and a module of its own owns two.
            // `path_index` keeps only the first, so map every index the item
            // walk can produce.
            for item_idx in 0..module.items.len() {
                let Some(index) = span_indices.item_index(module_id, item_idx) else {
                    continue;
                };
                let identity_module = program
                    .module_graph
                    .as_ref()
                    .and_then(|graph| graph.item_source(module_id, item_idx))
                    .or_else(|| module.source_paths.first())
                    .and_then(|source| ctx.defs.module_for_source(source));
                if let Some(identity_module) = identity_module {
                    ctx.declaration_module_by_file_index
                        .entry(index)
                        .or_insert(identity_module);
                }
            }
        }
    }
    let builtin_items = type_check_output.selected_builtin_items.as_deref();
    let embedded_builtin_index = span_indices
        .module_base(&hew_parser::module::ModulePath::new(["std", "builtins"]))
        .unwrap_or(u32::MAX);
    let builtin_item_index = |ordinal| {
        selected_builtin_graph_module
            .and_then(|module| span_indices.item_index(module, ordinal))
            .unwrap_or(embedded_builtin_index)
    };
    if let Some(module) = ctx.defs.module_for_path("std.builtins") {
        ctx.declaration_module_by_file_index
            .insert(embedded_builtin_index, module);
    }

    ctx.root_visible_source_type_short_names
        .extend(program.items.iter().filter_map(|(item, _)| match item {
            Item::TypeDecl(decl) => Some(decl.name.to_string()),
            Item::Record(decl) => Some(decl.name.to_string()),
            Item::Actor(decl) => Some(decl.name.to_string()),
            Item::Supervisor(decl) => Some(decl.name.to_string()),
            _ => None,
        }));
    if let Some(builtins) = builtin_items {
        for (item, _) in builtins {
            if let Item::TypeDecl(decl) = item {
                let canonical = format!("std.builtins.{}", decl.name);
                ctx.source_type_identities.insert(canonical.clone());
                ctx.canonical_std_source_type_identities.insert(canonical);
            }
        }
    }
    if let Some(module_graph) = &program.module_graph {
        for module_id in &module_graph.topo_order {
            if *module_id == module_graph.root || selected_builtin_graph_module == Some(module_id) {
                continue;
            }
            let module_full_path = module_id.dotted();
            let Some(module) = module_graph.modules.get(module_id) else {
                continue;
            };
            let identities = module
                .items
                .iter()
                .filter_map(|(item, _)| {
                    match item {
                        Item::TypeDecl(decl) => {
                            Some(vec![format!("{module_full_path}.{}", decl.name)])
                        }
                        Item::Record(decl) => {
                            Some(vec![format!("{module_full_path}.{}", decl.name)])
                        }
                        // A machine publishes its state type and its generated
                        // event companion; `.step(event)` needs both.
                        Item::Machine(decl) => Some(vec![
                            format!("{module_full_path}.{}", decl.name),
                            format!("{module_full_path}.{}.Event", decl.name),
                        ]),
                        _ => None,
                    }
                })
                .flatten()
                .collect::<Vec<_>>();
            ctx.source_type_identities
                .extend(identities.iter().cloned());
            // A `std` path segment is not provenance: a user package may use
            // that spelling.  Only a module the checker proved canonical
            // against the compilation's std roots grants compiler builtin
            // identity to declarations in this module.
            if type_check_output.canonical_std_modules.contains(module_id) {
                ctx.canonical_std_source_type_identities.extend(identities);
            }
        }
    }

    // First pass: collect function signatures so forward and mutual references
    // resolve. Its diagnostics are discarded; the second pass re-lowers the
    // same types and reports them.
    for (item_idx, (item, span)) in program.items.iter().enumerate() {
        ctx.current_item_ordinal = item_idx;
        match item {
            Item::Function(func) => {
                let item = ctx.register_declared_fn_entry(func.name.name.as_str(), func, span);
                if func.name == Ident::new("main") {
                    let declaration =
                        ctx.source_declaration(span, hew_types::DeclarationKind::Function, 0);
                    if let (Some(plan), Some(declaration)) = (entry_exit_plan.as_ref(), declaration)
                    {
                        if plan.entry != declaration {
                            ctx.fn_symbol_overrides.insert(
                                item,
                                authored_main_callable_symbol(&ctx.defs, declaration),
                            );
                        }
                    }
                }
            }
            Item::ExternBlock(block) => {
                for (ordinal, extern_fn) in block.functions.iter().enumerate() {
                    ctx.register_declared_extern_fn_entry(extern_fn, span, ordinal);
                }
            }
            Item::Impl(impl_decl) => {
                // Impl methods are registered as `<SelfType>::<method>`.
                if impl_decl.target_type.0.is_impl_target() {
                    let target_type_args = match &impl_decl.target_type.0 {
                        TypeExpr::Named { type_args, .. } => type_args.as_deref(),
                        _ => None,
                    };
                    let Some(name) = ctx.impl_target_symbol_owner(&impl_decl.target_type) else {
                        continue;
                    };
                    let impl_type_params = impl_type_parameters(&mut ctx, impl_decl);
                    // Must match the specialized-impl mangling in
                    // `lower_impl_block`.
                    let symbol_name: std::borrow::Cow<str> = if impl_type_params.is_empty() {
                        let concrete_args: Vec<hew_types::ResolvedTy> = target_type_args
                            .unwrap_or(&[])
                            .iter()
                            .map(|a| ctx.lower_type(a))
                            .collect();
                        if concrete_args.is_empty() {
                            std::borrow::Cow::Borrowed(name.as_str())
                        } else {
                            std::borrow::Cow::Owned(crate::monomorph::mangle(&name, &concrete_args))
                        }
                    } else {
                        std::borrow::Cow::Borrowed(name.as_str())
                    };
                    for method in &impl_decl.methods {
                        ctx.register_impl_method_fn_entry(&symbol_name, method, &impl_type_params);
                    }
                    // Non-overridden trait default methods need entries too.
                    if let Some(tb) = &impl_decl.trait_bound {
                        let overridden: HashSet<&str> = impl_decl
                            .methods
                            .iter()
                            .map(|m| m.name.name.as_str())
                            .collect();
                        if let Some(default_owner) = ctx.trait_declaration(&tb.path) {
                            if let Some(defaults) = ctx.trait_defaults.get(&default_owner).cloned()
                            {
                                for default_method in &defaults {
                                    if !overridden
                                        .contains(default_method.method.name.name.as_str())
                                    {
                                        ctx.register_trait_default_fn_entry(
                                            &symbol_name,
                                            default_method,
                                            &impl_type_params,
                                        );
                                    }
                                }
                            }
                        }
                    }
                }
            }
            Item::Const(const_decl) => {
                ctx.register_const_entry(const_decl, span, true);
            }
            // No fn signatures to register for the variants below in this
            // pass. If a new Item variant is added, the compiler will force a
            // conscious decision here.
            Item::Macro(_)
            | Item::MacroCall(_)
            | Item::Import(_)
            | Item::TypeDecl(_)
            | Item::TypeAlias(_)
            | Item::Trait(_)
            | Item::Machine(_)
            | Item::Record(_)
            | Item::Actor(_)
            | Item::Supervisor(_) => {}
        }
    }
    // Register imported modules' `pub fn`s under their qualified,
    // symbol-safe key (`greeting$hello`) for module-qualified calls.
    let preferred_modules = preferred_package_module_ids(program);
    let mut private_functions = HashMap::default();
    if let Some(ref mg) = program.module_graph {
        for mod_id in &mg.topo_order {
            if *mod_id == mg.root || selected_builtin_graph_module == Some(mod_id) {
                continue;
            }
            let module_full_path = mod_id.dotted();
            if let Some(module) = mg.modules.get(mod_id) {
                // Preserve the declaring module while consuming its checked
                // member types and attaching source diagnostics.
                let saved_module_name = ctx.current_module_name.replace(module_full_path.clone());
                let saved_module_idx = ctx.current_module_idx;
                let private_closure = private_functions.entry(mod_id).or_insert_with(|| {
                    collect_imported_private_fn_closure(
                        &ctx,
                        module,
                        span_indices,
                        &type_check_output.test_entry_plans,
                        &declaration_uses,
                    )
                });
                for (item_idx, (item, item_span)) in module.items.iter().enumerate() {
                    ctx.current_item_ordinal = item_idx;
                    ctx.current_module_idx = span_indices
                        .item_index(mod_id, item_idx)
                        .unwrap_or_default();
                    match item {
                        Item::Function(func)
                            if func.visibility.is_pub() || private_closure.contains(&item_idx) =>
                        {
                            if item_is_duplicated_in_distinct_leaf_module(
                                program,
                                &preferred_modules,
                                mod_id,
                                item,
                                item_span,
                            ) {
                                continue;
                            }
                            let qualified = crate::mangle_dotted_name(&format!(
                                "{module_full_path}.{}",
                                func.name
                            ));
                            ctx.register_declared_fn_entry(&qualified, func, item_span);
                        }
                        // Private struct records are registered too: imported
                        // functions return them (FFI results), and field
                        // access needs their layout.
                        Item::TypeDecl(decl)
                            if decl.visibility.is_pub()
                                || (decl.kind == TypeDeclKind::Struct
                                    && decl.type_params.is_none()) =>
                        {
                            let kind = match decl.origin {
                                hew_parser::ast::DeclarationOrigin::MachineState => {
                                    hew_types::DeclarationKind::Machine
                                }
                                hew_parser::ast::DeclarationOrigin::MachineEventType { .. } => {
                                    hew_types::DeclarationKind::MachineEventType
                                }
                                _ => hew_types::DeclarationKind::Type,
                            };
                            let Some(declaration) = ctx.source_declaration(item_span, kind, 0)
                            else {
                                continue;
                            };
                            let id = ctx
                                .library_item_id(declaration)
                                .unwrap_or_else(|| ctx.ids.item());
                            let Some(definition) =
                                ctx.checked_member_definition(declaration, item_span)
                            else {
                                continue;
                            };
                            let fields = ctx.checked_record_fields(&definition, item_span);
                            let type_params = definition.type_params;
                            ctx.record_registry.insert(
                                format!("{module_full_path}.{}", decl.name),
                                RecordEntry {
                                    id,
                                    type_params: type_params.clone(),
                                    fields: fields.clone(),
                                },
                            );
                            // The bare spelling is only a compatibility
                            // lookup; never let a same-named sibling
                            // overwrite it.
                            ctx.record_registry
                                .entry(decl.name.to_string())
                                .or_insert_with(|| RecordEntry {
                                    id,
                                    type_params,
                                    fields,
                                });
                        }
                        Item::Record(decl) => {
                            let Some(declaration) = ctx.source_declaration(
                                item_span,
                                hew_types::DeclarationKind::Record,
                                0,
                            ) else {
                                continue;
                            };
                            let id = ctx
                                .library_item_id(declaration)
                                .unwrap_or_else(|| ctx.ids.item());
                            let Some(definition) =
                                ctx.checked_member_definition(declaration, item_span)
                            else {
                                continue;
                            };
                            let fields = ctx.checked_record_fields(&definition, item_span);
                            let type_params = definition.type_params;
                            ctx.record_registry.insert(
                                format!("{module_full_path}.{}", decl.name),
                                RecordEntry {
                                    id,
                                    type_params: type_params.clone(),
                                    fields: fields.clone(),
                                },
                            );
                            ctx.record_registry
                                .entry(decl.name.to_string())
                                .or_insert_with(|| RecordEntry {
                                    id,
                                    type_params,
                                    fields,
                                });
                            ctx.type_classes
                                .entry(decl.name.to_string())
                                .or_insert((ResourceMarker::None, None));
                        }
                        Item::ExternBlock(block) => {
                            for (ordinal, extern_fn) in block.functions.iter().enumerate() {
                                ctx.register_declared_extern_fn_entry(
                                    extern_fn, item_span, ordinal,
                                );
                            }
                        }
                        // Unqualified `<SelfType>::<method>`, as the checker's
                        // `fn_sigs` keys them. No `pub` filter: impl methods
                        // have no visibility of their own, and the checker
                        // registers all of them.
                        Item::Impl(impl_decl) => {
                            if let Some(name) = ctx.impl_target_symbol_owner(&impl_decl.target_type)
                            {
                                let impl_type_params = impl_type_parameters(&mut ctx, impl_decl);
                                let symbol_self_name =
                                    imported_impl_symbol_self_name(&module_full_path, &name);
                                for method in &impl_decl.methods {
                                    ctx.register_impl_method_fn_entry(
                                        &symbol_self_name,
                                        method,
                                        &impl_type_params,
                                    );
                                }
                                if let Some(tb) = &impl_decl.trait_bound {
                                    let overridden: HashSet<&str> = impl_decl
                                        .methods
                                        .iter()
                                        .map(|m| m.name.name.as_str())
                                        .collect();
                                    if let Some(default_owner) = ctx.trait_declaration(&tb.path) {
                                        if let Some(defaults) =
                                            ctx.trait_defaults.get(&default_owner).cloned()
                                        {
                                            for default_method in &defaults {
                                                if !overridden.contains(
                                                    default_method.method.name.name.as_str(),
                                                ) {
                                                    let fn_decl = trait_method_to_fn_decl(
                                                        &default_method.method,
                                                    );
                                                    ctx.register_impl_method_fn_entry(
                                                        &symbol_self_name,
                                                        &fn_decl,
                                                        &impl_type_params,
                                                    );
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                        // Private consts are registered too: the module's own
                        // bodies name them.
                        Item::Const(const_decl) => {
                            ctx.register_const_entry(const_decl, item_span, false);
                        }
                        // Non-pub Function/TypeDecl/Record fall here (not exported to importers).
                        Item::Macro(_)
                        | Item::MacroCall(_)
                        | Item::Import(_)
                        | Item::Function(_)
                        | Item::TypeDecl(_)
                        | Item::TypeAlias(_)
                        | Item::Trait(_)
                        | Item::Machine(_)
                        | Item::Actor(_)
                        | Item::Supervisor(_) => {}
                    }
                }
                ctx.current_module_idx = saved_module_idx;
                ctx.current_module_name = saved_module_name;
            }
        }
    }

    // Collect record shapes up front so struct literals resolve regardless of
    // declaration order.
    for (item_idx, (item, item_span)) in program.items.iter().enumerate() {
        ctx.current_item_ordinal = item_idx;
        match item {
            Item::TypeDecl(decl) => {
                let id = ctx.ids.item();
                let kind = match decl.origin {
                    hew_parser::ast::DeclarationOrigin::MachineState => {
                        hew_types::DeclarationKind::Machine
                    }
                    hew_parser::ast::DeclarationOrigin::MachineEventType { .. } => {
                        hew_types::DeclarationKind::MachineEventType
                    }
                    _ => hew_types::DeclarationKind::Type,
                };
                let Some(declaration) = ctx.source_declaration(item_span, kind, 0) else {
                    continue;
                };
                let Some(definition) = ctx.checked_member_definition(declaration, item_span) else {
                    continue;
                };
                let fields = ctx.checked_record_fields(&definition, item_span);
                let type_params = definition.type_params;
                ctx.record_registry.insert(
                    decl.name.to_string(),
                    RecordEntry {
                        id,
                        type_params,
                        fields,
                    },
                );
                ctx.type_classes
                    .insert(decl.name.to_string(), (ResourceMarker::None, None));
            }
            Item::Record(decl) => {
                let id = ctx.ids.item();
                let Some(declaration) =
                    ctx.source_declaration(item_span, hew_types::DeclarationKind::Record, 0)
                else {
                    continue;
                };
                let Some(definition) = ctx.checked_member_definition(declaration, item_span) else {
                    continue;
                };
                let fields = ctx.checked_record_fields(&definition, item_span);
                let type_params = definition.type_params;
                ctx.record_registry.insert(
                    decl.name.to_string(),
                    RecordEntry {
                        id,
                        type_params,
                        fields,
                    },
                );
            }
            // No record shape to register for the variants below. If a new
            // Item variant with field layout is added, the compiler will force
            // a conscious decision here.
            Item::Macro(_)
            | Item::MacroCall(_)
            | Item::Import(_)
            | Item::Const(_)
            | Item::TypeAlias(_)
            | Item::Trait(_)
            | Item::Impl(_)
            | Item::Function(_)
            | Item::ExternBlock(_)
            | Item::Machine(_)
            | Item::Actor(_)
            | Item::Supervisor(_) => {}
        }
    }
    ctx.current_module_idx = 0;
    ctx.current_module_name = None;

    // Register tagged-union constructors (machine states, machine events,
    // enum variants) up front. The qualified form is always registered; a
    // bare name only when it is unambiguous across all three.
    {
        // Count bare names; a count above one is ambiguous. Builtin variant
        // names (`Some`, `Ok`, …) are added afterwards only where no user
        // variant has the name, so a user declaration shadows the builtin.
        let mut bare_counts: HashMap<String, usize> = HashMap::default();
        let mut surface_ctor_counts: HashMap<String, usize> = HashMap::default();
        // Accumulate user-declared variant names from root `program.items` so
        // the builtin registration pass can honour local-shadows-global.
        let mut user_declared_variant_names: rustc_hash::FxHashSet<String> =
            rustc_hash::FxHashSet::default();
        for (item, _) in &program.items {
            match item {
                Item::Machine(md) => {
                    for state in &md.states {
                        *bare_counts.entry(state.name.to_string()).or_insert(0) += 1;
                        *surface_ctor_counts
                            .entry(tagged_union_surface_ctor_key(
                                md.name.name.as_str(),
                                state.name.name.as_str(),
                            ))
                            .or_insert(0) += 1;
                        // Machine states shadow same-named builtins (local-shadows-global).
                        user_declared_variant_names.insert(state.name.to_string());
                    }
                    for event in &md.events {
                        *bare_counts.entry(event.name.to_string()).or_insert(0) += 1;
                        *surface_ctor_counts
                            .entry(tagged_union_surface_ctor_key(
                                &machine_event_surface_type(md.name.name.as_str()),
                                event.name.name.as_str(),
                            ))
                            .or_insert(0) += 1;
                        // Machine events shadow same-named builtins (local-shadows-global).
                        user_declared_variant_names.insert(event.name.to_string());
                    }
                }
                Item::TypeDecl(td) if td.kind == TypeDeclKind::Enum => {
                    // Every variant shape counts toward ambiguity.
                    for body_item in &td.body {
                        if let TypeBodyItem::Variant(v) = body_item {
                            *bare_counts.entry(v.name.to_string()).or_insert(0) += 1;
                            *surface_ctor_counts
                                .entry(tagged_union_surface_ctor_key(
                                    td.name.name.as_str(),
                                    v.name.name.as_str(),
                                ))
                                .or_insert(0) += 1;
                            // Track root-program user variants for the
                            // local-shadows-global builtin registration guard.
                            user_declared_variant_names.insert(v.name.to_string());
                        }
                    }
                }
                // No variant bare-names to count for these items. If a new
                // Item variant with enumerable named variants is added, the
                // compiler will force a conscious decision here.
                Item::Macro(_)
                | Item::MacroCall(_)
                | Item::Import(_)
                | Item::Const(_)
                | Item::TypeDecl(_)
                | Item::TypeAlias(_)
                | Item::Trait(_)
                | Item::Impl(_)
                | Item::Function(_)
                | Item::ExternBlock(_)
                | Item::Actor(_)
                | Item::Supervisor(_)
                | Item::Record(_) => {}
            }
        }
        // Imported modules' variants take part in the same ambiguity count.
        if let Some(ref mg) = program.module_graph {
            for mod_id in &mg.topo_order {
                if *mod_id == mg.root || selected_builtin_graph_module == Some(mod_id) {
                    continue;
                }
                if let Some(module) = mg.modules.get(mod_id) {
                    for (item, _) in module.items.iter() {
                        match item {
                            Item::Machine(md) => {
                                for state in &md.states {
                                    *bare_counts.entry(state.name.to_string()).or_insert(0) += 1;
                                    *surface_ctor_counts
                                        .entry(tagged_union_surface_ctor_key(
                                            md.name.name.as_str(),
                                            state.name.name.as_str(),
                                        ))
                                        .or_insert(0) += 1;
                                    // Machine states (pub or private) shadow same-named
                                    // builtins across the flat global registry, matching
                                    // the checker's global register_machine_decl walk.
                                    user_declared_variant_names.insert(state.name.to_string());
                                }
                                for event in &md.events {
                                    *bare_counts.entry(event.name.to_string()).or_insert(0) += 1;
                                    *surface_ctor_counts
                                        .entry(tagged_union_surface_ctor_key(
                                            &machine_event_surface_type(md.name.name.as_str()),
                                            event.name.name.as_str(),
                                        ))
                                        .or_insert(0) += 1;
                                    // Machine events shadow same-named builtins.
                                    user_declared_variant_names.insert(event.name.to_string());
                                }
                            }
                            Item::TypeDecl(td) if td.kind == TypeDeclKind::Enum => {
                                // Private variants shadow builtins too, as in
                                // the checker's `pre_register_type_decl`.
                                for body_item in &td.body {
                                    if let TypeBodyItem::Variant(v) = body_item {
                                        *bare_counts.entry(v.name.to_string()).or_insert(0) += 1;
                                        *surface_ctor_counts
                                            .entry(tagged_union_surface_ctor_key(
                                                td.name.name.as_str(),
                                                v.name.name.as_str(),
                                            ))
                                            .or_insert(0) += 1;
                                        user_declared_variant_names.insert(v.name.to_string());
                                    }
                                }
                            }
                            // No variant bare-names to count for these items.
                            // Compiler enforces exhaustivity if a new Item variant
                            // is added. Item::Machine is handled by the arm above.
                            Item::Macro(_)
                            | Item::MacroCall(_)
                            | Item::Import(_)
                            | Item::Const(_)
                            | Item::TypeDecl(_)
                            | Item::TypeAlias(_)
                            | Item::Trait(_)
                            | Item::Impl(_)
                            | Item::Function(_)
                            | Item::ExternBlock(_)
                            | Item::Actor(_)
                            | Item::Supervisor(_)
                            | Item::Record(_) => {}
                        }
                    }
                }
            }
        }
        // Builtin variant names count only where no user variant has the name.
        for name in builtin_enum_variant_names() {
            bare_counts.entry(name.to_string()).or_insert(1);
        }
        for (item, _) in &program.items {
            match item {
                Item::Machine(md) => {
                    let event_type_name = format!("{}.Event", md.name);
                    for (idx, state) in md.states.iter().enumerate() {
                        let qualified = format!("{}::{}", md.name, state.name);
                        ctx.machine_ctor_registry
                            .insert(qualified, (md.name.to_string(), idx));
                        if bare_counts
                            .get(state.name.name.as_str())
                            .copied()
                            .unwrap_or(0)
                            == 1
                        {
                            ctx.machine_ctor_registry
                                .insert(state.name.to_string(), (md.name.to_string(), idx));
                        }
                    }
                    for (idx, event) in md.events.iter().enumerate() {
                        let qualified = format!("{}::{}", event_type_name, event.name);
                        ctx.machine_ctor_registry
                            .insert(qualified, (event_type_name.clone(), idx));
                        if bare_counts
                            .get(event.name.name.as_str())
                            .copied()
                            .unwrap_or(0)
                            == 1
                        {
                            ctx.machine_ctor_registry
                                .insert(event.name.to_string(), (event_type_name.clone(), idx));
                        }
                    }
                }
                Item::TypeDecl(td) if td.kind == TypeDeclKind::Enum => {
                    // The variant index is the declaration-order ordinal across
                    // all shapes, which is the layout's tag order.
                    let mut variant_idx: usize = 0;
                    for body_item in &td.body {
                        if let TypeBodyItem::Variant(v) = body_item {
                            let qualified = format!("{}::{}", td.name, v.name);
                            ctx.machine_ctor_registry
                                .insert(qualified, (td.name.to_string(), variant_idx));
                            if bare_counts.get(v.name.name.as_str()).copied().unwrap_or(0) == 1 {
                                ctx.machine_ctor_registry
                                    .insert(v.name.to_string(), (td.name.to_string(), variant_idx));
                            }
                            variant_idx += 1;
                        }
                    }
                }
                // No ctor entries to register for these items. If a new Item
                // variant with enumerable ctors is added, the compiler will
                // force a conscious decision here.
                Item::Macro(_)
                | Item::MacroCall(_)
                | Item::Import(_)
                | Item::Const(_)
                | Item::TypeDecl(_)
                | Item::TypeAlias(_)
                | Item::Trait(_)
                | Item::Impl(_)
                | Item::Function(_)
                | Item::ExternBlock(_)
                | Item::Actor(_)
                | Item::Supervisor(_)
                | Item::Record(_) => {}
            }
        }
        // Imported modules' constructors, private ones included: the module's
        // own bodies use them.
        if let Some(ref mg) = program.module_graph {
            for mod_id in &mg.topo_order {
                if *mod_id == mg.root || selected_builtin_graph_module == Some(mod_id) {
                    continue;
                }
                if let Some(module) = mg.modules.get(mod_id) {
                    let source_module = mod_id.dotted();
                    for (item, _) in module.items.iter() {
                        match item {
                            Item::Machine(md) => {
                                let event_type_name = format!("{}.Event", md.name);
                                let source_state_type = format!("{source_module}.{}", md.name);
                                let source_event_type =
                                    format!("{source_module}.{event_type_name}");
                                for (idx, state) in md.states.iter().enumerate() {
                                    let module_qualified =
                                        format!("{source_module}.{}::{}", md.name, state.name);
                                    ctx.machine_ctor_registry
                                        .insert(module_qualified, (source_state_type.clone(), idx));
                                    let surface = tagged_union_surface_ctor_key(
                                        md.name.name.as_str(),
                                        state.name.name.as_str(),
                                    );
                                    if surface_ctor_counts.get(&surface).copied() == Some(1) {
                                        ctx.machine_ctor_registry
                                            .entry(surface)
                                            .or_insert_with(|| (source_state_type.clone(), idx));
                                    }
                                    if bare_counts.get(state.name.name.as_str()).copied() == Some(1)
                                    {
                                        ctx.machine_ctor_registry
                                            .entry(state.name.to_string())
                                            .or_insert_with(|| (source_state_type.clone(), idx));
                                    }
                                }
                                for (idx, event) in md.events.iter().enumerate() {
                                    let module_qualified = format!(
                                        "{source_module}.{event_type_name}::{}",
                                        event.name
                                    );
                                    ctx.machine_ctor_registry
                                        .insert(module_qualified, (source_event_type.clone(), idx));
                                    let surface = tagged_union_surface_ctor_key(
                                        &event_type_name,
                                        event.name.name.as_str(),
                                    );
                                    if surface_ctor_counts.get(&surface).copied() == Some(1) {
                                        ctx.machine_ctor_registry
                                            .entry(surface)
                                            .or_insert_with(|| (source_event_type.clone(), idx));
                                    }
                                    if bare_counts.get(event.name.name.as_str()).copied() == Some(1)
                                    {
                                        ctx.machine_ctor_registry
                                            .entry(event.name.to_string())
                                            .or_insert_with(|| (source_event_type.clone(), idx));
                                    }
                                }
                            }
                            Item::TypeDecl(td) if td.kind == TypeDeclKind::Enum => {
                                let source_enum_name = format!("{source_module}.{}", td.name);
                                let mut variant_idx: usize = 0;
                                for body_item in &td.body {
                                    if let TypeBodyItem::Variant(v) = body_item {
                                        let module_qualified =
                                            format!("{source_module}.{}::{}", td.name, v.name);
                                        ctx.machine_ctor_registry.insert(
                                            module_qualified,
                                            (source_enum_name.clone(), variant_idx),
                                        );
                                        let surface = tagged_union_surface_ctor_key(
                                            td.name.name.as_str(),
                                            v.name.name.as_str(),
                                        );
                                        if surface_ctor_counts.get(&surface).copied() == Some(1) {
                                            ctx.machine_ctor_registry
                                                .entry(surface)
                                                .or_insert_with(|| {
                                                    (source_enum_name.clone(), variant_idx)
                                                });
                                        }
                                        if bare_counts.get(v.name.name.as_str()).copied() == Some(1)
                                        {
                                            ctx.machine_ctor_registry
                                                .entry(v.name.to_string())
                                                .or_insert_with(|| {
                                                    (source_enum_name.clone(), variant_idx)
                                                });
                                        }
                                        variant_idx += 1;
                                    }
                                }
                            }
                            Item::Macro(_)
                            | Item::MacroCall(_)
                            | Item::Import(_)
                            | Item::Const(_)
                            | Item::TypeDecl(_)
                            | Item::TypeAlias(_)
                            | Item::Trait(_)
                            | Item::Impl(_)
                            | Item::Function(_)
                            | Item::ExternBlock(_)
                            | Item::Actor(_)
                            | Item::Supervisor(_)
                            | Item::Record(_) => {}
                        }
                    }
                }
            }
        }
        // Builtin tagged unions have no source declaration here but share the
        // constructor registries. A bare name the root program declared is
        // left to the user's variant.
        for spec in BUILTIN_ENUM_SPECS {
            for (variant_idx, variant_name) in spec.variant_names().enumerate() {
                let canonical = format!("{}::{variant_name}", spec.canonical_type_name);
                ctx.machine_ctor_registry.insert(
                    canonical,
                    (spec.canonical_type_name.to_string(), variant_idx),
                );
                // Register the bare form only when count == 1 (unique) AND
                // the user has not declared their own variant with this name.
                if bare_counts.get(variant_name).copied().unwrap_or(0) == 1
                    && !user_declared_variant_names.contains(variant_name)
                {
                    ctx.machine_ctor_registry.insert(
                        variant_name.to_string(),
                        (spec.canonical_type_name.to_string(), variant_idx),
                    );
                }
            }
        }
    }

    for spec in BUILTIN_ENUM_SPECS {
        let variants = builtin_enum_hir_variants(spec);
        ctx.enum_variants_by_name
            .insert(spec.canonical_type_name.to_string(), variants);
        ctx.enum_type_params
            .insert(spec.canonical_type_name.to_string(), spec.parameter_heads());
        if spec.type_params.is_empty() {
            ctx.type_classes.insert(
                spec.canonical_type_name.to_string(),
                (ResourceMarker::BitCopy, None),
            );
        }
    }

    // Discard pre-pass diagnostics from `lower_type`; the third pass re-emits
    // any real ones when it produces the canonical HirTypeDecl/HirRecordDecl.
    ctx.diagnostics.clear();

    // Second pass: lower type declarations, which function bodies depend on
    // through their markers. They are cached for the source-order pass.
    let mut type_decl_cache: HashMap<*const hew_parser::ast::TypeDecl, HirTypeDecl> =
        HashMap::default();
    let mut diagnostic_source_modules: HashMap<ItemId, String> = HashMap::default();
    for (item_idx, (item, span)) in program.items.iter().enumerate() {
        ctx.current_item_ordinal = item_idx;
        if let Item::TypeDecl(decl) = item {
            let Some(hir_decl) = ctx.lower_type_decl(decl, span.clone()) else {
                continue;
            };
            let marker = hir_decl.marker;
            let close_method = if marker == ResourceMarker::Resource {
                ctx.resource_close
                    .get(&hew_types::NominalId::of_declaration(hir_decl.declaration))
                    .map(|close_def| ctx.defs.name(*close_def).to_string())
            } else {
                None
            };
            let class_entry = (marker, close_method);
            ctx.type_classes
                .insert(hir_decl.name.clone(), class_entry.clone());
            if hir_decl.defining_module.is_some() {
                ctx.type_classes
                    .insert(hir_decl.qualified_name(&ctx.defs), class_entry);
            }
            // Snapshot the enum's variant descriptors so call/struct-init
            // lowering can resolve payload ctors to `MachineVariantCtor`
            // without re-walking the parser AST.
            if hir_decl.kind == HirTypeDeclKind::Enum {
                // Keyed by declaration, not leaf name: a root `Delivery` and
                // `std.builtins.Delivery` must not overwrite each other.
                let enum_name = hir_decl.qualified_name(&ctx.defs);
                ctx.enum_variants_by_name
                    .insert(enum_name.clone(), hir_decl.variants.clone());
            }
            if decl.kind == TypeDeclKind::Enum {
                let enum_name = hir_decl.qualified_name(&ctx.defs);
                ctx.enum_type_params
                    .insert(enum_name.clone(), hir_decl.type_params.clone());
            }
            type_decl_cache.insert(decl as *const _, hir_decl);
        }
    }
    ctx.current_module_idx = 0;
    ctx.current_module_name = None;
    for (item_idx, (item, span)) in program.items.iter().enumerate() {
        ctx.current_item_ordinal = item_idx;
        if let Item::Machine(machine) = item {
            ctx.register_machine_ctor_variant_metadata(None, machine, span);
        }
    }
    ctx.current_module_idx = 0;
    ctx.current_module_name = None;
    if let Some(ref mg) = program.module_graph {
        for mod_id in &mg.topo_order {
            if *mod_id == mg.root || selected_builtin_graph_module == Some(mod_id) {
                continue;
            }
            if let Some(module) = mg.modules.get(mod_id) {
                let source_module = mod_id.dotted();
                let diag_start = ctx.diagnostics.len();
                // Resolve this module's member aliases in its own context.
                let saved_module_name = ctx.current_module_name.replace(source_module.clone());
                let saved_module_idx = ctx.current_module_idx;
                for (item_idx, (item, span)) in module.items.iter().enumerate() {
                    ctx.current_item_ordinal = item_idx;
                    ctx.current_module_idx = span_indices
                        .item_index(mod_id, item_idx)
                        .unwrap_or_default();
                    match item {
                        Item::TypeDecl(decl)
                            if decl.visibility.is_pub() && decl.kind == TypeDeclKind::Enum =>
                        {
                            let Some(hir_decl) = ctx.lower_type_decl(decl, span.clone()) else {
                                continue;
                            };
                            let canonical_name = format!("{source_module}.{}", hir_decl.name);
                            if hir_decl.kind == HirTypeDeclKind::Enum {
                                ctx.enum_variants_by_name
                                    .insert(canonical_name.clone(), hir_decl.variants.clone());
                            }
                            ctx.enum_type_params
                                .insert(canonical_name.clone(), hir_decl.type_params.clone());
                        }
                        Item::Machine(machine) if machine.visibility.is_pub() => {
                            ctx.register_machine_ctor_variant_metadata(
                                Some(&source_module),
                                machine,
                                span,
                            );
                        }
                        // No enum-variant metadata for these items in imported
                        // modules. Compiler enforces exhaustivity if a new
                        // Item variant is added.
                        Item::Macro(_)
                        | Item::MacroCall(_)
                        | Item::Import(_)
                        | Item::Const(_)
                        | Item::TypeDecl(_)
                        | Item::TypeAlias(_)
                        | Item::Trait(_)
                        | Item::Impl(_)
                        | Item::Function(_)
                        | Item::ExternBlock(_)
                        | Item::Machine(_)
                        | Item::Actor(_)
                        | Item::Supervisor(_)
                        | Item::Record(_) => {}
                    }
                }
                ctx.tag_diagnostics_since(diag_start, &source_module);
                ctx.current_module_idx = saved_module_idx;
                ctx.current_module_name = saved_module_name;
            }
        }
    }

    if let Some(ref mg) = program.module_graph {
        for mod_id in &mg.topo_order {
            if *mod_id == mg.root || selected_builtin_graph_module == Some(mod_id) {
                continue;
            }
            if let Some(module) = mg.modules.get(mod_id) {
                let source_module = mod_id.dotted();
                let diag_start = ctx.diagnostics.len();
                // Resolve this module's member aliases in its own context.
                let saved_module_name = ctx.current_module_name.replace(source_module.clone());
                let saved_module_idx = ctx.current_module_idx;
                for (item_idx, (item, span)) in module.items.iter().enumerate() {
                    ctx.current_item_ordinal = item_idx;
                    ctx.current_module_idx = span_indices
                        .item_index(mod_id, item_idx)
                        .unwrap_or_default();
                    match item {
                        Item::TypeDecl(decl) => {
                            let Some(hir_decl) =
                                ctx.lower_imported_type_decl(decl, span.clone(), &source_module)
                            else {
                                continue;
                            };
                            let close_method = if hir_decl.marker == ResourceMarker::Resource {
                                ctx.resource_close
                                    .get(&hew_types::NominalId::of_declaration(
                                        hir_decl.declaration,
                                    ))
                                    .map(|close_def| ctx.defs.name(*close_def).to_string())
                            } else {
                                None
                            };
                            let bare_entry = ctx
                                .type_classes
                                .entry(hir_decl.name.clone())
                                .or_insert((hir_decl.marker, close_method.clone()));
                            if hir_decl.marker == ResourceMarker::Resource
                                && bare_entry.1.is_none()
                                && close_method.is_some()
                            {
                                bare_entry.1.clone_from(&close_method);
                            }
                            let qualified_entry = ctx
                                .type_classes
                                .entry(format!("{source_module}.{}", hir_decl.name))
                                .or_insert((hir_decl.marker, close_method.clone()));
                            if hir_decl.marker == ResourceMarker::Resource
                                && qualified_entry.1.is_none()
                                && close_method.is_some()
                            {
                                qualified_entry.1 = close_method;
                            }
                            if hir_decl.kind == HirTypeDeclKind::Enum {
                                ctx.enum_variants_by_name.insert(
                                    format!("{source_module}.{}", hir_decl.name),
                                    hir_decl.variants.clone(),
                                );
                            }
                            // Pattern lowering needs enum parameters under the
                            // canonical owner, independently of record declarations.
                            if decl.kind == TypeDeclKind::Enum {
                                ctx.enum_type_params.insert(
                                    format!("{source_module}.{}", hir_decl.name),
                                    hir_decl.type_params.clone(),
                                );
                            }
                            type_decl_cache.insert(decl as *const _, hir_decl);
                        }
                        Item::Machine(md) => {
                            ctx.register_machine_ctor_variant_metadata(
                                Some(&source_module),
                                md,
                                span,
                            );
                        }
                        Item::Macro(_)
                        | Item::MacroCall(_)
                        | Item::Import(_)
                        | Item::Const(_)
                        | Item::TypeAlias(_)
                        | Item::Trait(_)
                        | Item::Impl(_)
                        | Item::Function(_)
                        | Item::ExternBlock(_)
                        | Item::Actor(_)
                        | Item::Supervisor(_)
                        | Item::Record(_) => {}
                    }
                }
                ctx.tag_diagnostics_since(diag_start, &source_module);
                ctx.current_module_idx = saved_module_idx;
                ctx.current_module_name = saved_module_name;
            }
        }
    }

    // Project structural ownership from the checker's canonical classifier.
    // It resolves nested declarations directly, so HIR needs no fixed-point
    // inference over a second ownership table.
    let classes = hew_types::value_class::ClassContext::new(&ctx.type_declarations);
    for declaration in type_decl_cache.values() {
        if declaration.marker == ResourceMarker::None
            && declaration.kind == HirTypeDeclKind::Struct
            && declaration.type_params.is_empty()
            && !declaration.fields.is_empty()
            && ctx
                .type_classes
                .get(&declaration.name)
                .is_some_and(|(marker, _)| *marker == ResourceMarker::None)
            && declaration.fields.iter().all(|field| {
                hew_types::ValueClass::of_ty(&field.ty, &classes)
                    == Ok(hew_types::ValueClass::BitCopy)
            })
        {
            if let Some((marker, _)) = ctx.type_classes.get_mut(&declaration.name) {
                *marker = ResourceMarker::BitCopy;
            }
        }
    }

    let mut lowered_type_declarations: HashSet<_> = type_decl_cache
        .values()
        .map(|declaration| declaration.declaration)
        .collect();
    let builtin_method_demands = BuiltinMethodDemands::for_program(type_check_output);
    // Only reached impls need a symbol owner and a body emission plan.
    // Carry that decision by source ordinal, independent of linker spelling.
    let mut builtin_impls = HashMap::default();
    // Register executable std builtins.hew impl methods only after all user
    // item IDs have been preallocated. This makes builtin bodies visible to
    // source-body lowering without perturbing stable user `ItemId`s. Ordinary
    // trait impls use the same module-qualified symbols as imported impls;
    // receiver-specific cursor and duration impls retain their compiler owner.
    if let Some(builtins) = builtin_items {
        let saved_index = ctx.current_module_idx;
        let saved_ordinal = ctx.current_item_ordinal;
        let saved_module = ctx.current_module_name.replace("std.builtins".to_string());
        for (ordinal, (item, span)) in builtins.iter().enumerate() {
            ctx.current_item_ordinal = ordinal;
            ctx.current_module_idx = builtin_item_index(ordinal);
            if let Item::Function(function) = item {
                let symbol = format!("std.builtins.{}", function.name);
                ctx.register_declared_fn_entry(&symbol, function, span);
            }
            if let Item::ExternBlock(block) = item {
                for function in &block.functions {
                    ctx.register_extern_fn_entry(function);
                    let path = format!("std.builtins.{}", function.name);
                    if let Some(declaration) = ctx.defs.lookup_path(&path).filter(|declaration| {
                        ctx.defs.kind(*declaration) == hew_types::DeclarationKind::ExternFunction
                    }) {
                        let stable = ctx.library_item_id(declaration);
                        if let Some(entry) = ctx.fn_registry.get_mut(function.name.name.as_str()) {
                            if let Some(id) = stable {
                                entry.id = id;
                            }
                            ctx.source_fn_entries
                                .insert(declaration, (function.name.to_string(), entry.clone()));
                        }
                    }
                }
            }
            if let Item::Impl(impl_decl) = item {
                if !is_builtin_callable_impl(item) {
                    continue;
                }
                if let Some((symbol_owner, receiver_specific)) =
                    ctx.injected_impl_symbol_owner(item, &impl_decl.target_type)
                {
                    let mut parameters = None;
                    let mut skipped = Vec::new();
                    for method in &impl_decl.methods {
                        let declaration = ctx.source_declaration(
                            &method.fn_span,
                            hew_types::DeclarationKind::ImplMethod,
                            0,
                        );
                        let Some(declaration) = declaration else {
                            continue;
                        };
                        if !receiver_specific
                            && !type_check_output
                                .fn_sigs
                                .get(&declaration)
                                .is_some_and(|signature| builtin_method_demands.selects(signature))
                        {
                            skipped.push(declaration);
                            continue;
                        }
                        let emitted_symbol = ctx.emitted_impl_method_symbol(
                            declaration,
                            &symbol_owner,
                            method.name.name.as_str(),
                        );
                        if ctx.fn_registry.contains_key(&emitted_symbol) {
                            skipped.push(declaration);
                            continue;
                        }
                        let impl_type_params = parameters
                            .get_or_insert_with(|| impl_type_parameters(&mut ctx, impl_decl));
                        ctx.register_impl_method_fn_entry(&symbol_owner, method, impl_type_params);
                        // Plan the builtin body now: user bodies (third pass)
                        // call `x.fmt()` before the fourth pass emits it, and
                        // `plan_imported_impl_bodies` does not see the
                        // separate builtins program.
                        ctx.impl_body_plan.compiler_selected.insert(declaration);
                        ctx.impl_body_plan
                            .symbols
                            .entry(declaration)
                            .or_insert(emitted_symbol);
                    }
                    if parameters.is_some() {
                        builtin_impls.insert(ordinal, (symbol_owner, receiver_specific, skipped));
                    }
                }
            }
        }
        ctx.current_module_idx = saved_index;
        ctx.current_item_ordinal = saved_ordinal;
        ctx.current_module_name = saved_module;
    }

    // Plan every impl body before lowering source bodies: a root function can
    // call an imported method that the fourth pass emits later.
    plan_imported_impl_bodies(
        &mut ctx,
        program,
        &preferred_modules,
        span_indices,
        selected_builtin_graph_module,
    );

    // Third pass: emit all items in source order now that both fn signatures
    // and type markers are fully resolved.
    // Prelude declarations must precede lazy body checking, independently of
    // whether their executable methods are needed or have checked successfully.
    let actor_intercept_types = ctx.lower_actor_intercept_types();
    let mut prelude_declarations = Vec::new();
    // The checker registers the compiled-in failure declarations when no
    // source graph supplies that module. Project the same source declarations
    // into HIR so their nested payloads have the same concrete shapes as in a
    // file-based compilation.
    let embedded_failure = program
        .module_graph
        .as_ref()
        .is_none_or(|graph| !graph.modules.keys().any(|id| id.dotted() == "std.failure"))
        .then(|| type_check_output.embedded_prelude.failure_items())
        .flatten();
    let prelude_sources = builtin_items
        .into_iter()
        .map(|items| ("std.builtins", items.as_slice()))
        .chain(embedded_failure.map(|program| ("std.failure", program)));
    for (owner, prelude) in prelude_sources {
        for (source, span) in prelude.iter().filter_map(|(item, span)| {
            if let Item::TypeDecl(decl) = item {
                Some((decl, span))
            } else {
                None
            }
        }) {
            let canonical_name = format!("{owner}.{}", source.name);
            let Some(declaration) = ctx.defs.lookup_path(&canonical_name) else {
                ctx.missing_checked_fact(
                    span.clone(),
                    "source prelude declaration identity",
                    "checker-boundary",
                );
                continue;
            };
            let Some(decl) = ctx.lower_type_decl_with_identity(
                source,
                &canonical_name,
                span.clone(),
                declaration,
            ) else {
                continue;
            };
            ctx.type_classes
                .insert(canonical_name.clone(), (decl.marker, None));
            if decl.kind == HirTypeDeclKind::Struct {
                ctx.record_registry.insert(
                    canonical_name.clone(),
                    RecordEntry {
                        id: decl.id,
                        type_params: decl.type_params.clone(),
                        fields: decl
                            .fields
                            .iter()
                            .map(|field| (field.name.clone(), field.ty.clone()))
                            .collect(),
                    },
                );
            }
            if decl.kind == HirTypeDeclKind::Enum {
                ctx.enum_variants_by_name
                    .insert(canonical_name.clone(), decl.variants.clone());
                ctx.enum_type_params
                    .insert(canonical_name.clone(), decl.type_params.clone());

                for (index, variant) in decl.variants.iter().enumerate() {
                    ctx.machine_ctor_registry.insert(
                        format!("{canonical_name}::{}", variant.name),
                        (canonical_name.clone(), index),
                    );
                }
            }
            lowered_type_declarations.insert(declaration);
            prelude_declarations.push(decl);
        }
    }
    let mut items: Vec<HirItem> = Vec::new();
    for (item_idx, (item, span)) in program.items.iter().enumerate() {
        ctx.current_item_ordinal = item_idx;
        match item {
            Item::TypeDecl(decl) => {
                // Retrieve the already-lowered decl so diagnostics are not
                // emitted a second time.
                if let Some(hir_decl) = type_decl_cache.remove(&(decl as *const _)) {
                    items.push(HirItem::TypeDecl(hir_decl));
                }
            }
            Item::Function(func) => {
                // An `#[intrinsic("key")]` body is not lowered: the catalog
                // supplies its semantics, and an unknown key is an error.
                if let Some(intrinsic_key) = ctx
                    .intrinsic_declarations
                    .get(func.name.name.as_str())
                    .cloned()
                {
                    let known = crate::stdlib_catalog::entries()
                        .iter()
                        .any(|e| e.name == intrinsic_key);
                    if !known {
                        ctx.diagnostics.push(HirDiagnostic::new(
                            HirDiagnosticKind::UnknownIntrinsic {
                                fn_name: func.name.to_string(),
                                intrinsic_key,
                            },
                            span.clone(),
                            "intrinsic key not found in stdlib catalog; \
                             check the #[intrinsic(\"..\")] argument matches a catalog entry name",
                        ));
                    }
                    // Either way, do not lower a body — the declaration is a
                    // typed substrate stub that must match an existing catalog entry.
                } else {
                    let Some(mut hir_fn) = ctx.lower_fn(func, span.clone()) else {
                        continue;
                    };
                    // The process adapter owns the external `main` symbol. A
                    // source `main` displaced by a selected test stays callable
                    // under an internal symbol; calls reach it by `DefId`.
                    if let Some(symbol) = ctx.fn_symbol_overrides.get(&hir_fn.id) {
                        Arc::make_mut(&mut hir_fn).name.clone_from(symbol);
                    }
                    // Injected items are lowered at index 0 but their spans
                    // index a library file.
                    if ctx.current_module_idx == 0 && !ctx.lowering_injected_items {
                        ctx.root_item_ids.insert(hir_fn.id);
                    }
                    items.push(HirItem::Function(hir_fn));
                }
            }
            Item::Impl(impl_decl) => {
                ctx.lower_impl_block(impl_decl, span.clone(), &mut items, false, None);
            }
            Item::Actor(actor) => {
                check_actor_target_gate(&mut ctx, actor.name, span);
                let defining_module = ctx.current_module_name.clone();
                if let Some(actor) =
                    ctx.lower_actor(actor, span.clone(), defining_module.as_deref())
                {
                    if ctx.current_module_idx == 0 && !ctx.lowering_injected_items {
                        ctx.root_item_ids.insert(actor.id);
                    }
                    items.push(HirItem::Actor(actor));
                }
            }
            Item::Record(decl) => {
                if let Some(record) = ctx.lower_record_decl(decl, span.clone()) {
                    items.push(HirItem::Record(record));
                }
            }
            Item::Supervisor(decl) => {
                check_supervisor_target_gate(&mut ctx, decl.name, span);
                if let Some(supervisor) = ctx.lower_supervisor(decl, span.clone()) {
                    if ctx.current_module_idx == 0 && !ctx.lowering_injected_items {
                        ctx.root_item_ids.insert(supervisor.id);
                    }
                    items.push(HirItem::Supervisor(supervisor));
                }
            }
            Item::Macro(_)
            | Item::MacroCall(_)
            | Item::Import(_)
            | Item::TypeAlias(_)
            | Item::Machine(_) => {
                // Machines are normalized by the checker, imported modules are
                // lowered from `program.module_graph` below, and type aliases
                // are expanded where they are used.
            }
            Item::Trait(trait_decl) => {
                // A trait has no runtime artefact. A bodyless trait method's
                // impls could disagree on whether a `#[resource]`/`#[linear]`
                // parameter is borrowed or consumed, so the signature must say
                // `consume`; a default body can be scanned instead.
                for trait_item in &trait_decl.items {
                    if let TraitItem::Method(method) = trait_item {
                        if method.body.is_none() {}
                    }
                }
            }
            Item::Const(const_decl) => {
                if let Some(constant) = ctx.lower_const(const_decl, span.clone()) {
                    items.push(HirItem::Const(constant));
                }
            }
            Item::ExternBlock(block) => {
                for (func_index, func) in block.functions.iter().enumerate() {
                    let params = func
                        .params
                        .iter()
                        .map(|p| hew_types::CallableParameter {
                            ty: ctx.lower_type(&p.ty),
                            ownership: hew_types::ParameterOwnership::from_consume(p.is_consume),
                        })
                        .collect::<Vec<_>>();
                    let return_ty = func
                        .return_type
                        .as_ref()
                        .map_or(ResolvedTy::Unit, |ret| ctx.lower_type(ret));
                    let provenance = extern_provenance(ctx.current_module_name.as_deref());
                    let runtime_capability =
                        extern_runtime_capability(&provenance, func.name.name.as_str());
                    let Some(declaration) = ctx.source_declaration(
                        span,
                        hew_types::DeclarationKind::ExternFunction,
                        func_index,
                    ) else {
                        continue;
                    };
                    items.push(HirItem::ExternFn(crate::node::HirExternFn {
                        failure_domain: hew_types::CallableFailureDomain::Abort,
                        id: ctx.ids.item(),
                        node: ctx.ids.node(),
                        declaration,
                        name: type_check_output
                            .extern_contracts
                            .contract_for_declaration(declaration)
                            .map_or_else(
                                || func.name.to_string(),
                                |contract| contract.symbol.clone(),
                            ),
                        abi: block.abi.clone(),
                        params,
                        return_ty,
                        provenance,
                        runtime_capability,
                        offload: type_check_output
                            .extern_contracts
                            .offload(declaration)
                            .cloned(),
                        is_variadic: func.is_variadic,
                        span: func.span.clone(),
                        param_sites: extern_param_sites(&func.params),
                        return_site: func.return_type.as_ref().map(|ty| ty.1.clone()),
                    }));
                }
            }
        }
    }

    // Fourth pass: imported modules' items, under their qualified symbol-safe
    // names (`greeting$hello`). They are not in `program.items`.
    if let Some(ref mg) = program.module_graph {
        // HIR must use the checker's per-file span index, or a span key would
        // resolve against another file's entry at the same byte offsets.
        for mod_id in &mg.topo_order {
            if *mod_id == mg.root || selected_builtin_graph_module == Some(mod_id) {
                continue;
            }
            if let Some(module) = mg.modules.get(mod_id) {
                let module_idx = span_indices.module_base(mod_id).unwrap_or_default();
                ctx.current_module_idx = module_idx;
                let source_module = mod_id.dotted();
                // Keep source attribution under the checker's full module owner.
                ctx.current_module_name = Some(source_module.clone());
                let imported_private_closure = &private_functions[mod_id];
                let same_module_actor_rewrites: HashMap<String, String> = module
                    .items
                    .iter()
                    .filter_map(|(it, _)| {
                        if let Item::Actor(actor) = it {
                            Some((
                                actor.name.to_string(),
                                format!("{source_module}.{}", actor.name),
                            ))
                        } else {
                            None
                        }
                    })
                    .collect();
                let prev_actor_rewrites = ctx
                    .imported_actor_rewrites
                    .replace(same_module_actor_rewrites);
                // The module's bodies name its consts bare (`STATUS_OK`), while
                // `const_registry` keys them qualified.
                let module_consts_scope: HashMap<String, ConstEntry> = module
                    .items
                    .iter()
                    .filter_map(|(it, _)| {
                        if let Item::Const(cd) = it {
                            let qualified = format!("{source_module}.{}", cd.name);
                            ctx.const_registry
                                .get(&qualified)
                                .map(|entry| (cd.name.to_string(), entry.clone()))
                        } else {
                            None
                        }
                    })
                    .collect();
                let prev_module_consts = ctx.imported_module_consts.replace(module_consts_scope);

                for (item_idx, (item, span)) in module.items.iter().enumerate() {
                    ctx.current_item_ordinal = item_idx;
                    // Re-key per item: a directory module's peer files share
                    // this module but each owns its own span index.
                    ctx.current_module_idx = span_indices
                        .item_index(mod_id, item_idx)
                        .unwrap_or(module_idx);
                    let diag_start = ctx.diagnostics.len();
                    let item_start = items.len();
                    let lambda_actor_start = ctx.pending_lambda_actors.len();
                    match item {
                        Item::Function(func) if func.visibility.is_pub() => {
                            if item_is_duplicated_in_distinct_leaf_module(
                                program,
                                &preferred_modules,
                                mod_id,
                                item,
                                span,
                            ) {
                                continue;
                            }
                            let qualified = crate::mangle_dotted_name(&format!(
                                "{source_module}.{}",
                                func.name
                            ));
                            if let Some(lowered) = ctx.lower_imported_fn_floor_aware(
                                func,
                                &qualified,
                                &source_module,
                                span.clone(),
                            ) {
                                items.push(HirItem::Function(lowered));
                            }
                        }
                        Item::Function(func) if imported_private_closure.contains(&item_idx) => {
                            if item_is_duplicated_in_distinct_leaf_module(
                                program,
                                &preferred_modules,
                                mod_id,
                                item,
                                span,
                            ) {
                                continue;
                            }
                            let qualified = crate::mangle_dotted_name(&format!(
                                "{source_module}.{}",
                                func.name
                            ));
                            if let Some(lowered) = ctx.lower_imported_fn_floor_aware(
                                func,
                                &qualified,
                                &source_module,
                                span.clone(),
                            ) {
                                items.push(HirItem::Function(lowered));
                            }
                        }
                        Item::TypeDecl(decl) => {
                            if item_is_duplicated_in_preferred_module(
                                program,
                                &preferred_modules,
                                mod_id,
                                item,
                            ) {
                                continue;
                            }
                            let hir_decl = if let Some(hir_decl) =
                                type_decl_cache.remove(&(decl as *const _))
                            {
                                hir_decl
                            } else {
                                let Some(hir_decl) = ctx.lower_imported_type_decl(
                                    decl,
                                    span.clone(),
                                    &source_module,
                                ) else {
                                    continue;
                                };
                                hir_decl
                            };
                            items.push(HirItem::TypeDecl(hir_decl));
                        }
                        Item::ExternBlock(block) => {
                            for (func_index, func) in block.functions.iter().enumerate() {
                                let Some(declaration) = ctx.source_declaration(
                                    span,
                                    hew_types::DeclarationKind::ExternFunction,
                                    func_index,
                                ) else {
                                    continue;
                                };
                                let lowered = ctx.lower_item(
                                    declaration,
                                    |items| &items.externs,
                                    |ctx| {
                                        let params = func
                                            .params
                                            .iter()
                                            .map(|p| hew_types::CallableParameter {
                                                ty: ctx.lower_type(&p.ty),
                                                ownership:
                                                    hew_types::ParameterOwnership::from_consume(
                                                        p.is_consume,
                                                    ),
                                            })
                                            .collect::<Vec<_>>();
                                        let return_ty = func
                                            .return_type
                                            .as_ref()
                                            .map_or(ResolvedTy::Unit, |ret| ctx.lower_type(ret));
                                        let provenance =
                                            extern_provenance(ctx.current_module_name.as_deref());
                                        let runtime_capability = extern_runtime_capability(
                                            &provenance,
                                            func.name.name.as_str(),
                                        );
                                        Some(crate::node::HirExternFn {
                                            failure_domain: hew_types::CallableFailureDomain::Abort,
                                            id: ctx
                                                .library_item_id(declaration)
                                                .unwrap_or_else(|| ctx.ids.item()),
                                            node: ctx.ids.node(),
                                            declaration,
                                            name: type_check_output
                                                .extern_contracts
                                                .contract_for_declaration(declaration)
                                                .map_or_else(
                                                    || func.name.to_string(),
                                                    |contract| contract.symbol.clone(),
                                                ),
                                            abi: block.abi.clone(),
                                            params,
                                            return_ty,
                                            provenance,
                                            runtime_capability,
                                            offload: type_check_output
                                                .extern_contracts
                                                .offload(declaration)
                                                .cloned(),
                                            is_variadic: func.is_variadic,
                                            span: func.span.clone(),
                                            param_sites: extern_param_sites(&func.params),
                                            return_site: func
                                                .return_type
                                                .as_ref()
                                                .map(|ty| ty.1.clone()),
                                        })
                                    },
                                );
                                if let Some(item) = lowered {
                                    items.push(HirItem::ExternFn(item));
                                }
                            }
                        }
                        // A declaration without a checked body is skipped; a
                        // call to it fails later at the callable-set boundary.
                        Item::Impl(impl_decl) => {
                            // A directory module may absorb an impl its
                            // submodule also contributes; keep the submodule's.
                            if item_is_duplicated_in_preferred_module(
                                program,
                                &preferred_modules,
                                mod_id,
                                item,
                            ) {
                                continue;
                            }
                            if impl_decl.target_type.0.is_impl_target() {
                                let self_type_name = ctx
                                    .impl_target_symbol_owner(&impl_decl.target_type)
                                    .unwrap_or_else(|| "<unresolved>".to_string());
                                // The pre-lowering plan and this emitter share
                                // the same exact declaration eligibility set.
                                let skip_methods = ctx
                                    .impl_body_plan
                                    .skipped
                                    .remove(&std::ptr::from_ref(impl_decl))
                                    .unwrap_or_default();
                                // Take the owner from the declaration plan,
                                // not from the source spelling.
                                let planned_symbol_self_name = ctx
                                    .impl_body_plan
                                    .symbol_self_names
                                    .get(&(impl_decl as *const _))
                                    .cloned();
                                if planned_symbol_self_name.is_none() {
                                    ctx.diagnostics.push(HirDiagnostic::new(
                                        HirDiagnosticKind::CheckerBoundaryViolation {
                                            name: format!(
                                                "impl body `{source_module}.{self_type_name}`"
                                            ),
                                            reason:
                                                "no pre-lowering canonical owner".to_string(),
                                        },
                                        span.clone(),
                                        "imported implementation body has no declaration-keyed owner plan",
                                    ));
                                    continue;
                                }
                                ctx.lower_impl_block(
                                    impl_decl,
                                    span.clone(),
                                    &mut items,
                                    false,
                                    Some(&ImportedImplLowering {
                                        skip_methods: &skip_methods,
                                        symbol_self_name: planned_symbol_self_name.as_deref(),
                                    }),
                                );
                            }
                        }
                        // Private consts too: the module's own bodies use them.
                        Item::Const(const_decl) => {
                            if let Some(lowered) = ctx.lower_const(const_decl, span.clone()) {
                                items.push(HirItem::Const(lowered));
                            }
                        }
                        // Private actors too: the module's pub functions may
                        // spawn them.
                        Item::Actor(actor) => {
                            check_actor_target_gate(&mut ctx, actor.name, span);
                            let lowered =
                                ctx.lower_actor(actor, span.clone(), Some(&source_module));
                            if let Some(lowered) = lowered {
                                items.push(HirItem::Actor(lowered));
                            }
                        }
                        // SIR matches a spawned supervisor handle to this
                        // declaration.
                        Item::Supervisor(supervisor) => {
                            check_supervisor_target_gate(&mut ctx, supervisor.name, span);
                            if let Some(lowered) = ctx.lower_supervisor(supervisor, span.clone()) {
                                items.push(HirItem::Supervisor(lowered));
                            }
                        }
                        Item::Record(decl) => {
                            if let Some(mut record) = ctx.lower_record_decl(decl, span.clone()) {
                                record.defining_module = Some(source_module.clone());
                                items.push(HirItem::Record(record));
                            }
                        }
                        // Machines are normalized into ordinary declarations
                        // by the checker before HIR.
                        Item::Trait(_)
                        | Item::Macro(_)
                        | Item::MacroCall(_)
                        | Item::Import(_)
                        | Item::Function(_)
                        | Item::TypeAlias(_)
                        | Item::Machine(_) => {}
                    }
                    // The namespace is shared, but diagnostics, faults and
                    // coverage index the file that supplied this item.
                    let peer = (ctx.current_module_idx != module_idx)
                        .then(|| span_indices.file_path(ctx.current_module_idx))
                        .flatten()
                        .map(|path| path.display().to_string());
                    let origin = peer.as_deref().unwrap_or(&source_module);
                    ctx.tag_diagnostics_since(diag_start, origin);
                    record_source_modules_for_items(
                        &items[item_start..],
                        origin,
                        &mut diagnostic_source_modules,
                    );
                    diagnostic_source_modules.extend(
                        ctx.pending_lambda_actors[lambda_actor_start..]
                            .iter()
                            .map(|actor| (actor.id, origin.to_string())),
                    );
                }
                // Restore the const scope after lowering this module's bodies.
                ctx.imported_module_consts = prev_module_consts;
                ctx.imported_actor_rewrites = prev_actor_rewrites;
            }
        }
        // Restore to 0 so any subsequent root-level expression lowering (e.g.
        // `check_await_task_result`) uses module_idx=0 matching the checker.
        ctx.current_module_idx = 0;
        ctx.current_module_name = None;
    }

    items.extend(
        std::mem::take(&mut ctx.snapshot_methods)
            .into_iter()
            .map(Arc::new)
            .map(HirItem::Function),
    );

    // Every `actor |msg| { .. }` lowered above synthesized an ordinary actor
    // declaration. Publish them as items so the mono closure, the layout
    // passes and SIR see them exactly as they see a named actor.
    items.extend(
        std::mem::take(&mut ctx.pending_lambda_actors)
            .into_iter()
            .map(HirItem::Actor),
    );

    // Builtin impls are lowered after source items so user item order is
    // unaffected.
    if let Some(builtins) = builtin_items {
        let item_start = items.len();
        let saved_module_idx = ctx.current_module_idx;
        let saved_ordinal = ctx.current_item_ordinal;
        let saved_module = ctx.current_module_name.replace("std.builtins".to_string());
        let saved_injected = ctx.lowering_injected_items;
        ctx.lowering_injected_items = true;
        let private_helpers = super::private_refs::collect_builtin_private_fn_closure(
            &mut ctx,
            builtins,
            builtin_item_index,
            &declaration_uses,
        );
        let saved_some = ctx
            .machine_ctor_registry
            .insert("Some".to_string(), ("Option".to_string(), 0));
        let saved_none = ctx
            .machine_ctor_registry
            .insert("None".to_string(), ("Option".to_string(), 1));
        for (ordinal, (item, span)) in builtins.iter().enumerate() {
            ctx.current_item_ordinal = ordinal;
            ctx.current_module_idx = builtin_item_index(ordinal);
            if let Item::Function(function) = item {
                let declaration =
                    ctx.source_declaration(span, hew_types::DeclarationKind::Function, 0);
                let ordinary = declaration.is_some_and(|declaration| {
                    matches!(type_check_output.source_function_targets.get(&declaration),
                        Some(CallTarget::User(target)) if *target == declaration)
                });
                if ordinary && (function.visibility.is_pub() || private_helpers.contains(&ordinal))
                {
                    if let Some(function) = ctx.lower_fn(function, span.clone()) {
                        items.push(HirItem::Function(function));
                    }
                }
            }
            if let Item::ExternBlock(block) = item {
                for function in &block.functions {
                    let owner = format!("std.builtins.{}", function.name);
                    let Some(declaration) = ctx.defs.lookup_path(&owner) else {
                        continue;
                    };
                    let provenance = extern_provenance(Some("std.builtins"));
                    items.push(HirItem::ExternFn(crate::node::HirExternFn {
                        failure_domain: hew_types::CallableFailureDomain::Abort,
                        id: ctx
                            .library_item_id(declaration)
                            .unwrap_or_else(|| ctx.ids.item()),
                        node: ctx.ids.node(),
                        declaration,
                        name: function.name.to_string(),
                        abi: block.abi.clone(),
                        params: function
                            .params
                            .iter()
                            .map(|parameter| hew_types::CallableParameter {
                                ty: ctx.lower_type(&parameter.ty),
                                ownership: hew_types::ParameterOwnership::from_consume(
                                    parameter.is_consume,
                                ),
                            })
                            .collect(),
                        return_ty: function
                            .return_type
                            .as_ref()
                            .map_or(ResolvedTy::Unit, |ty| ctx.lower_type(ty)),
                        runtime_capability: extern_runtime_capability(
                            &provenance,
                            function.name.name.as_str(),
                        ),
                        provenance,
                        offload: None,
                        is_variadic: function.is_variadic,
                        span: function.span.clone(),
                        param_sites: extern_param_sites(&function.params),
                        return_site: function.return_type.as_ref().map(|ty| ty.1.clone()),
                    }));
                }
            }
            if let Item::Impl(impl_decl) = item {
                let Some((symbol_owner, receiver_specific, skipped)) =
                    builtin_impls.remove(&ordinal)
                else {
                    continue;
                };
                if receiver_specific {
                    ctx.lower_impl_block(impl_decl, span.clone(), &mut items, false, None);
                } else {
                    let imported = ImportedImplLowering {
                        skip_methods: &skipped.into_iter().collect(),
                        symbol_self_name: Some(&symbol_owner),
                    };
                    ctx.lower_impl_block(
                        impl_decl,
                        span.clone(),
                        &mut items,
                        false,
                        Some(&imported),
                    );
                }
            }
        }
        if let Some(previous) = saved_some {
            ctx.machine_ctor_registry
                .insert("Some".to_string(), previous);
        } else {
            ctx.machine_ctor_registry.remove("Some");
        }
        if let Some(previous) = saved_none {
            ctx.machine_ctor_registry
                .insert("None".to_string(), previous);
        } else {
            ctx.machine_ctor_registry.remove("None");
        }
        ctx.lowering_injected_items = saved_injected;
        ctx.current_module_idx = saved_module_idx;
        ctx.current_item_ordinal = saved_ordinal;
        ctx.current_module_name = saved_module;
        record_source_modules_for_items(
            &items[item_start..],
            "std.builtins",
            &mut diagnostic_source_modules,
        );
    }

    // A materialized trait default sits in its impl's module but indexes the
    // trait's file.
    diagnostic_source_modules.retain(|id, _| !ctx.root_item_ids.contains(id));
    diagnostic_source_modules.extend(std::mem::take(&mut ctx.default_body_modules));

    // An `#[extern_symbol]` method declares its C boundary with its own Hew
    // signature. Emit one extern declaration per dispatched method so later
    // stages read the declared parameters, their `consume` dispositions and
    // the return type from a single shape, exactly as for an `extern` block.
    for ((declaration, _), (id, signature)) in std::mem::take(&mut ctx.extern_method_signatures) {
        let (Ok(params), Ok(return_ty)) = (
            signature
                .params
                .iter()
                .map(|parameter| {
                    ResolvedTy::from_ty(&parameter.ty).map(|ty| hew_types::CallableParameter {
                        ty,
                        ownership: parameter.ownership,
                    })
                })
                .collect::<Result<Vec<_>, _>>(),
            ResolvedTy::from_ty(&signature.result),
        ) else {
            continue;
        };
        let provenance = extern_provenance(signature.declaring_module.as_deref());
        let runtime_capability = extern_runtime_capability(&provenance, &signature.endpoint);
        items.push(HirItem::ExternFn(crate::node::HirExternFn {
            failure_domain: hew_types::CallableFailureDomain::Abort,
            id,
            node: ctx.ids.node(),
            declaration,
            name: signature.endpoint,
            abi: "C".to_string(),
            params,
            return_ty,
            provenance,
            runtime_capability,
            offload: None,
            is_variadic: false,
            span: hew_parser::ast::Span::default(),
            param_sites: Vec::new(),
            return_site: None,
        }));
    }
    items.extend(prelude_declarations.into_iter().map(HirItem::TypeDecl));
    items.extend(actor_intercept_types.into_iter().map(HirItem::TypeDecl));

    let call_site_type_args = ctx.call_site_type_args;
    let supervisor_child_slots = ctx.supervisor_child_slots;

    // Records named by `#[extern_symbol]` methods (collected during impl
    // lowering) and by `extern` block signatures.
    let mut extern_backed_records = std::mem::take(&mut ctx.extern_backed_record_names);
    for item in &items {
        if let HirItem::ExternFn(extern_fn) = item {
            for ty in extern_fn
                .params
                .iter()
                .map(|parameter| &parameter.ty)
                .chain(std::iter::once(&extern_fn.return_ty))
            {
                for name in crate::value_class::named_type_names(ty) {
                    if let crate::node::ExternProvenance::Module(module) = &extern_fn.provenance {
                        extern_backed_records.insert(format!("{module}.{name}"));
                    }
                    extern_backed_records.insert(name);
                }
            }
        }
    }

    finalize_user_record_value_classes(
        &ctx.record_registry,
        &extern_backed_records,
        &mut ctx.type_classes,
        &ctx.type_declarations,
    );

    check_call_shape_gates(&items, &mut ctx.diagnostics);

    admit_opaque_resource_lifecycles(
        &ctx.defs,
        &items,
        ctx.opaque_resource_candidates,
        &mut ctx.type_classes,
        &mut ctx.diagnostics,
    );
    admit_declared_opaque_resource_lifecycles(
        &items,
        ctx.opaque_resource_candidates,
        &ctx.defs,
        ctx.resource_close,
        &mut ctx.type_classes,
        &mut ctx.diagnostics,
    );
    admit_resource_record_lifecycles(
        &items,
        &lowered_type_declarations,
        ctx.display_facts.context(),
        &ctx.defs,
        &ReleaseMethods {
            close: ctx.resource_close,
            abandon: ctx.linear_abandon,
        },
        &mut ctx.type_classes,
        &mut ctx.diagnostics,
    );

    let module = HirModule {
        function_proofs: ctx.function_proofs,
        first_synthetic_binding: ctx.ids.binding(),
        session_entry: None,
        source_origins: type_check_output
            .normalized_program
            .as_ref()
            .map_or_else(Arc::default, |normalized| {
                Arc::clone(&normalized.source_origins)
            }),
        io_timeouts: ctx
            .checked_sites
            .iter()
            .filter_map(|(site, key)| type_check_output.io_timeouts.contains(key).then_some(*site))
            .collect(),
        pattern_scopes: ctx.pattern_scopes,
        checked_sites: ctx.checked_sites,
        indexed_place_operations: ctx.indexed_place_operations,
        items,
        diagnostic_source_modules,
        item_files: ctx.item_files,
        item_receivers: ctx.item_receivers,
        root_item_ids: ctx.root_item_ids,
        entry_exit_plan,
        test_entry_plans: type_check_output.test_entry_plans.clone(),
        trait_object_layouts: Arc::clone(&ctx.trait_object_layouts),
        type_classes: ctx.type_classes,
        call_site_type_args,
        supervisor_child_slots,
        regex_literals: ctx.regex_literals,
        defs: Arc::clone(&ctx.defs),
    };

    LowerOutput {
        module,
        diagnostics: ctx.diagnostics,
    }
}

pub(super) fn finalize_user_record_value_classes(
    record_registry: &HashMap<String, RecordEntry>,
    extern_backed_records: &HashSet<String>,
    type_classes: &mut crate::value_class::TypeClassTable,
    declarations: &std::collections::BTreeMap<
        hew_types::NominalId,
        hew_types::value_class::DeclaredType,
    >,
) {
    for name in record_registry.keys() {
        type_classes
            .entry(name.clone())
            .or_insert((ResourceMarker::None, None));
    }

    // A zero-field record is uninferable, except a non-generic one named in
    // an extern signature: its values exist only behind the C ABI, so it is a
    // pointer-width handle with no implicit drop, like `#[opaque]`. An
    // explicit `#[resource]`/`#[linear]` marker still wins.
    for (name, entry) in record_registry {
        if entry.type_params.is_empty()
            && entry.fields.is_empty()
            && extern_backed_records.contains(name)
        {
            if let Some(slot) = type_classes.get_mut(name) {
                if slot.0 == ResourceMarker::None {
                    slot.0 = ResourceMarker::BitCopy;
                }
            }
        }
    }

    let classes = hew_types::value_class::ClassContext::new(declarations);

    for (name, entry) in record_registry {
        let Some((marker, _)) = type_classes.get(name) else {
            continue;
        };
        if *marker != ResourceMarker::None
            || !entry.type_params.is_empty()
            || entry.fields.is_empty()
        {
            continue;
        }
        if entry.fields.iter().all(|(_, ty)| {
            hew_types::ValueClass::of_ty(ty, &classes) == Ok(hew_types::ValueClass::BitCopy)
        }) {
            if let Some((marker, _)) = type_classes.get_mut(name) {
                *marker = ResourceMarker::BitCopy;
            }
        }
    }
}

/// The one mapping every `extern` construction site uses.
fn extern_provenance(current_module_name: Option<&str>) -> ExternProvenance {
    match current_module_name {
        None => ExternProvenance::Root,
        Some(name) => ExternProvenance::Module(name.to_string()),
    }
}

fn extern_runtime_capability(
    provenance: &ExternProvenance,
    declaration: &str,
) -> Option<hew_types::ExternRuntimeCapability> {
    let ExternProvenance::Module(module_name) = provenance else {
        return None;
    };
    hew_types::stdlib_authority().extern_runtime_capability(module_name, declaration)
}

fn extern_param_sites(params: &[hew_parser::ast::Param]) -> Vec<crate::node::HirExternParamSite> {
    params
        .iter()
        .map(|param| crate::node::HirExternParamSite {
            name: param.name.to_string(),
            ty: hew_parser::fmt::format_type(&param.ty),
            span: param.name_span.start..param.ty.1.end,
        })
        .collect()
}

fn record_source_modules_for_items(
    items: &[HirItem],
    source_module: &str,
    diagnostic_source_modules: &mut HashMap<ItemId, String>,
) {
    for item in items {
        let id = match item {
            HirItem::Function(item) => item.id,
            HirItem::TypeDecl(item) => item.id,
            HirItem::Record(item) => item.id,
            HirItem::Actor(item) => item.id,
            HirItem::Supervisor(item) => item.id,
            HirItem::Impl(item) => item.id,
            HirItem::ExternFn(item) => item.id,
            HirItem::Const(item) => item.id,
        };
        diagnostic_source_modules.insert(id, source_module.to_string());
    }
}
