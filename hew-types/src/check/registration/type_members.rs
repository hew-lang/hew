//! Checker methods grouped by responsibility: type members.
//! Split from `registration.rs`: checker methods, part 1 of 6.
#![allow(
    unused_imports,
    redundant_imports,
    clippy::wildcard_imports,
    reason = "chunk files share the parent module's import header"
)]
use super::super::types::ImportBindingKey;
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::super::*;
use super::*;
use crate::BuiltinType;
use hew_parser::ast::Ident;
use hew_parser::ast::WireMetadata;

impl Checker {
    fn register_opaque_handle(&mut self, declaration: crate::NominalId) {
        self.opaque_type_ids.insert(declaration);
        if !self.is_stdlib_source
            && !self
                .current_module
                .as_ref()
                .is_some_and(|module| self.canonical_std_module_sources.contains(module))
        {
            self.registry.user_handles.insert(declaration);
        }
    }

    pub(super) fn refresh_handle_bearing_structs(&mut self) {
        // Tracked for testing: callers can assert this stays O(1) after the
        // deferred-refresh fix (see `ensure_handle_bearing_fresh`).
        self.refresh_call_count += 1;

        let struct_ids: Vec<crate::NominalId> = self
            .type_defs
            .iter()
            .filter(|&(_id, type_def)| type_def.kind == TypeDefKind::Struct)
            .map(|(id, _type_def)| *id)
            .collect();

        self.handle_bearing_structs = struct_ids
            .into_iter()
            .filter(|name| self.type_contains_owned_handle(*name, &mut HashSet::new()))
            .collect();
    }

    /// Refresh the handle-bearing set once, iff it has been dirtied since the
    /// last refresh. Converts O(N²) repeated full scans during batch
    /// registration into a single fixpoint pass before the first lookup.
    pub(in crate::check) fn ensure_handle_bearing_fresh(&mut self) {
        if self.handle_bearing_dirty {
            self.handle_bearing_dirty = false;
            self.refresh_handle_bearing_structs();
        }
    }

    pub(in crate::check) fn structural_member_types_for_type(type_def: &TypeDef) -> Vec<Ty> {
        let mut member_types: Vec<Ty> = type_def.fields.values().cloned().collect();
        for variant in type_def.variants.values() {
            match variant {
                VariantDef::Unit => {}
                VariantDef::Tuple(tys) => member_types.extend(tys.iter().cloned()),
                VariantDef::Struct(fields) => {
                    member_types.extend(fields.iter().map(|(_, ty)| ty.clone()));
                }
            }
        }
        member_types
    }

    /// Expand type aliases in a member-type list before it is handed to the
    /// `TraitRegistry` for marker derivation (Send/Sync/Copy/Eq/Hash/
    /// Encode/Decode/…). `TraitRegistry` has no alias table of its own — it
    /// only knows nominal struct/record/enum member sets — so a field typed
    /// `Ty::Named { Label }` where `Label` is a top-level alias reads as an
    /// unknown nominal and derives conservatively false for every marker
    /// (`cannot send AppConfig to actor: type is not Send` even when `Label`
    /// is `string`). `type_def.fields` itself stays unexpanded: alias
    /// identity is still needed at annotation/impl-lookup sites; only
    /// this admission-facing copy is normalized.
    pub(super) fn expand_for_marker_registration(&self, types: &[Ty]) -> Vec<Ty> {
        types.iter().map(|ty| self.normalize_for_use(ty)).collect()
    }

    /// Record the nominal type name a top-level item declares (if any) into
    /// `declared_nominal_type_names`. Mirrors the type-name registration in
    /// `collect_types`, but is a program-wide harvest the undefined-named-type
    /// guard consults so an imported module's own types/traits resolve even in
    /// the pass that registers that module's signatures.
    pub(super) fn collect_item_nominal_type_name(&mut self, item: &Item) {
        match item {
            Item::TypeDecl(td) => {
                self.declared_nominal_type_names.insert(td.name.to_string());
            }
            Item::TypeAlias(ta) => {
                self.declared_nominal_type_names.insert(ta.name.to_string());
            }
            Item::Trait(tr) => {
                self.declared_nominal_type_names.insert(tr.name.to_string());
            }
            Item::Actor(ad) => {
                self.declared_nominal_type_names.insert(ad.name.to_string());
            }
            Item::Supervisor(sd) => {
                self.declared_nominal_type_names.insert(sd.name.to_string());
            }
            Item::Record(rd) => {
                self.declared_nominal_type_names.insert(rd.name.to_string());
            }
            _ => {}
        }
    }

    fn report_substrate_attribute_outside_std(&mut self, name: &str, span: Span) {
        self.errors.push(TypeError::new(
            TypeErrorKind::UnknownAttribute {
                name: name.to_string(),
            },
            span,
            format!("unrecognized attribute `#[{name}]` in this position [E_UNKNOWN_ATTRIBUTE]"),
        ));
    }

    fn reject_substrate_attributes_in_list(
        &mut self,
        attributes: &[hew_parser::ast::Attribute],
    ) -> (bool, bool) {
        let mut saw_lang_item = false;
        let mut saw_intrinsic = false;
        for attr in attributes {
            if hew_parser::is_substrate_attribute(attr.name.as_str()) {
                if attr.name == "lang_item" {
                    saw_lang_item = true;
                }
                if attr.name == "intrinsic" {
                    saw_intrinsic = true;
                }
                self.report_substrate_attribute_outside_std(&attr.name, attr.span.clone());
            }
        }
        (saw_lang_item, saw_intrinsic)
    }

    /// Reject compiler-internal substrate attributes (`#[lang_item]`,
    /// `#[intrinsic]`, `#[runtime_capability]`, `#[runtime]`) outside `std/`
    /// with `E_UNKNOWN_ATTRIBUTE` per HEW-SPEC-2026 §12.6.
    fn reject_substrate_attributes_on_item(&mut self, item: &Item, span: &Span) {
        match item {
            Item::TypeDecl(td) => {
                if td.lang_item.is_some() {
                    self.report_substrate_attribute_outside_std("lang_item", span.clone());
                }
            }
            Item::Trait(td) => {
                if td.lang_item.is_some() {
                    self.report_substrate_attribute_outside_std("lang_item", span.clone());
                }
                for trait_item in &td.items {
                    if let TraitItem::Method(method) = trait_item {
                        let (saw_lang_item, _) =
                            self.reject_substrate_attributes_in_list(&method.attributes);
                        if method.lang_item.is_some() && !saw_lang_item {
                            self.report_substrate_attribute_outside_std(
                                "lang_item",
                                method.span.clone(),
                            );
                        }
                    }
                }
            }
            Item::Function(fd) => {
                let (_, saw_intrinsic) = self.reject_substrate_attributes_in_list(&fd.attributes);
                if fd.intrinsic.is_some() && !saw_intrinsic {
                    self.report_substrate_attribute_outside_std("intrinsic", fd.decl_span.clone());
                }
            }
            Item::Impl(impl_decl) => {
                for method in &impl_decl.methods {
                    let (_, saw_intrinsic) =
                        self.reject_substrate_attributes_in_list(&method.attributes);
                    if method.intrinsic.is_some() && !saw_intrinsic {
                        self.report_substrate_attribute_outside_std(
                            "intrinsic",
                            method.decl_span.clone(),
                        );
                    }
                }
            }
            Item::ExternBlock(eb) => {
                for ef in &eb.functions {
                    self.reject_substrate_attributes_in_list(&ef.attributes);
                }
            }
            _ => {}
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "ordered multi-pass declaration registration per module and root"
    )]
    /// Register all declarations, imports, type aliases, type bodies, traits,
    /// functions, and impls in declaration-dependency order (`Scope`-resolved).
    pub(in crate::check) fn collect_declarations(&mut self, program: &Program) {
        if let Some(ref mg) = program.module_graph {
            let span_indices = std::sync::Arc::clone(&self.file_span_indices);
            for mod_id in &mg.topo_order {
                if *mod_id == mg.root {
                    continue;
                }
                let Some(module) = mg.modules.get(mod_id) else {
                    continue;
                };
                let module_name = mod_id.dotted();
                self.record_canonical_std_module_source(&module_name, &module.source_paths);
                self.current_module = Some(module_name.clone());
                self.current_module_is_canonical_std =
                    self.canonical_std_graph_modules.contains(mod_id);
                self.seed_resolved_lifecycle_import_bindings(module, Some(&module_name), mg);
                self.current_module_direct_imports = module
                    .imports
                    .iter()
                    .map(|import| import.target.dotted())
                    .collect();
                self.current_module_direct_import_bindings = module
                    .imports
                    .iter()
                    .map(|import| (import.target.dotted(), import.spec.clone()))
                    .collect();
                let saved_local_type_defs = std::mem::take(&mut self.local_type_defs);
                let saved_source_type_defs = std::mem::take(&mut self.source_type_defs);
                for (item, _) in &module.items {
                    match item {
                        Item::TypeDecl(td) => {
                            self.local_type_defs.insert(td.name.to_string());
                            self.source_type_defs.insert(td.name.to_string());
                        }
                        Item::Actor(ad) => {
                            self.local_type_defs.insert(ad.name.to_string());
                            self.source_type_defs.insert(ad.name.to_string());
                        }
                        Item::TypeAlias(ta) => {
                            self.local_type_defs.insert(ta.name.to_string());
                            self.source_type_defs.insert(ta.name.to_string());
                        }
                        Item::Record(rd) => {
                            self.local_type_defs.insert(rd.name.to_string());
                            self.source_type_defs.insert(rd.name.to_string());
                        }
                        Item::Supervisor(sd) => {
                            self.local_type_defs.insert(sd.name.to_string());
                            self.source_type_defs.insert(sd.name.to_string());
                        }
                        Item::Machine(md) => {
                            self.local_type_defs.insert(md.name.to_string());
                            self.source_type_defs.insert(md.name.to_string());
                            let event_type_name = format!("{}.Event", md.name);
                            self.local_type_defs.insert(event_type_name.clone());
                            self.source_type_defs.insert(event_type_name);
                        }
                        _ => {}
                    }
                }
                let err_before = self.errors.len();
                let warn_before = self.warnings.len();
                let item_sources = self.module_item_sources.get(&module_name).cloned();
                for (item_idx, (item, _)) in module.items.iter().enumerate() {
                    let declared = match item {
                        Item::TypeDecl(td) => Some(td.name),
                        _ => None,
                    };
                    if let (Some(name), Some(source)) = (
                        declared,
                        item_sources
                            .as_ref()
                            .and_then(|sources| sources.get(item_idx)),
                    ) {
                        self.file_type_decls
                            .entry(source.clone())
                            .or_default()
                            .insert(name.to_string());
                    }
                }
                let set_ctx = |checker: &mut Self, item_idx: usize| {
                    checker.current_item_source = item_sources
                        .as_ref()
                        .and_then(|sources| sources.get(item_idx))
                        .or_else(|| module.source_paths.first())
                        .cloned();
                    checker.current_item_ordinal = item_idx;
                    checker.current_module_idx = span_indices
                        .item_index(mod_id, item_idx)
                        .unwrap_or_default();
                };
                if !self.current_module_is_canonical_std {
                    for (item_idx, (item, span)) in module.items.iter().enumerate() {
                        set_ctx(self, item_idx);
                        self.reject_substrate_attributes_on_item(item, span);
                    }
                }
                // 1. Bind & register imports first so every imported type/trait is in Scope.
                for (item_idx, (item, span)) in module.items.iter().enumerate() {
                    if matches!(item, Item::Import(_)) {
                        set_ctx(self, item_idx);
                        self.collect_function_item(item, span);
                    }
                }
                // 2. Insert trait shells so bounds can reference sibling traits cleanly.
                for (item_idx, (item, _span)) in module.items.iter().enumerate() {
                    if let Item::Trait(td) = item {
                        set_ctx(self, item_idx);
                        let qualified = format!("{module_name}.{}", td.name);
                        let registered = self
                            .lookup_declaration(&qualified)
                            .is_some_and(|id| self.trait_defs.contains_key(&id));
                        if !registered {
                            let info = self.trait_shell_from_decl(
                                td,
                                Some(module_name.clone()),
                                self.current_module_idx,
                            );
                            self.insert_trait_def(&qualified, info);
                        }
                    }
                }
                // 3. Resolve type aliases before member fields and signatures use them.
                for (item_idx, (item, span)) in module.items.iter().enumerate() {
                    if let Item::TypeAlias(decl) = item {
                        set_ctx(self, item_idx);
                        self.register_type_alias_decl(decl, span);
                    }
                }
                // 4. Complete traits (supertraits + methods), type bodies, actors, and supervisors.
                for (item_idx, (item, span)) in module.items.iter().enumerate() {
                    match item {
                        Item::Trait(td) => {
                            set_ctx(self, item_idx);
                            let qualified = format!("{module_name}.{}", td.name);
                            if let Some(trait_id) = self.lookup_declaration(&qualified) {
                                self.register_trait_supers(trait_id, td);
                            }
                            self.collect_function_item(item, span);
                        }
                        Item::TypeDecl(td) => {
                            set_ctx(self, item_idx);
                            self.pre_register_type_decl(td);
                        }
                        Item::Actor(_) => {
                            set_ctx(self, item_idx);
                            self.collect_function_item(item, span);
                        }
                        Item::Supervisor(sd) => {
                            set_ctx(self, item_idx);
                            if !sd.visibility.is_pub() {
                                let identity = self.declaration_identity(sd.name);
                                self.register_supervisor_decl_as(sd, &identity);
                            }
                            self.collect_function_item(item, span);
                        }
                        _ => {}
                    }
                }
                // 5. Register functions, extern blocks, constants, then impl blocks.
                for (item_idx, (item, span)) in module.items.iter().enumerate() {
                    if matches!(
                        item,
                        Item::Function(_) | Item::ExternBlock(_) | Item::Const(_)
                    ) {
                        set_ctx(self, item_idx);
                        self.collect_function_item(item, span);
                    }
                }
                for (item_idx, (item, span)) in module.items.iter().enumerate() {
                    if matches!(item, Item::Impl(_)) {
                        set_ctx(self, item_idx);
                        self.collect_function_item(item, span);
                    }
                }
                self.current_item_source = None;
                self.current_item_ordinal = 0;
                for e in &mut self.errors[err_before..] {
                    if e.source_module.is_none() {
                        e.source_module = Some(module_name.clone());
                    }
                }
                for w in &mut self.warnings[warn_before..] {
                    if w.source_module.is_none() {
                        w.source_module = Some(module_name.clone());
                    }
                }
                self.local_type_defs = saved_local_type_defs;
                self.source_type_defs = saved_source_type_defs;
            }
        }
        self.current_module = None;
        self.current_module_idx = 0;
        self.current_module_is_canonical_std = false;

        if let Some(ref mg) = program.module_graph {
            if let Some(root) = mg.modules.get(&mg.root) {
                self.seed_resolved_lifecycle_import_bindings(root, None, mg);
            }
        }
        self.seed_type_registration_scope(&program.items);
        self.current_module_direct_imports = program
            .module_graph
            .as_ref()
            .and_then(|graph| graph.modules.get(&graph.root))
            .map(|root| {
                root.imports
                    .iter()
                    .map(|import| import.target.dotted())
                    .collect()
            })
            .unwrap_or_default();
        self.current_module_direct_import_bindings = program
            .module_graph
            .as_ref()
            .and_then(|graph| graph.modules.get(&graph.root))
            .map(|root| {
                root.imports
                    .iter()
                    .map(|import| (import.target.dotted(), import.spec.clone()))
                    .collect()
            })
            .unwrap_or_default();

        // Root 0: Reject compiler-internal substrate attributes outside `std/`.
        for (item_ordinal, (item, span)) in program.items.iter().enumerate() {
            self.current_item_ordinal = item_ordinal;
            self.reject_substrate_attributes_on_item(item, span);
        }
        // Root 1: Imports first.
        for (item_ordinal, (item, span)) in program.items.iter().enumerate() {
            if matches!(item, Item::Import(_)) {
                self.current_item_ordinal = item_ordinal;
                self.collect_function_item(item, span);
            }
        }
        // Root 2: Trait shells.
        let mut valid_traits = std::collections::HashSet::new();
        for (item_ordinal, (item, span)) in program.items.iter().enumerate() {
            if let Item::Trait(td) = item {
                self.current_item_ordinal = item_ordinal;
                if !self.register_type_namespace_name(None, td.name, span) {
                    continue;
                }
                let mut trait_errors = Vec::new();
                let info = self.trait_shell_from_decl_with_diagnostics(
                    td,
                    self.current_module.clone(),
                    self.current_module_idx,
                    &mut trait_errors,
                );
                self.errors.extend(trait_errors);
                let declaration = self.declaration_identity(td.name);
                if self.insert_trait_def(&declaration, info).is_some() {
                    valid_traits.insert(item_ordinal);
                }
                self.register_trait_lang_items(td, span.clone());
            }
        }
        // Root 3: Type aliases.
        for (item_ordinal, (item, span)) in program.items.iter().enumerate() {
            if let Item::TypeAlias(ta) = item {
                self.current_item_ordinal = item_ordinal;
                if !self.register_type_namespace_name(None, ta.name, span) {
                    continue;
                }
                self.register_type_alias_decl(ta, span);
                self.local_type_defs.insert(ta.name.to_string());
                self.source_type_defs.insert(ta.name.to_string());
            }
        }
        // Root 4: Complete traits (supertraits + methods), types, actors, supervisors, records.
        for (item_ordinal, (item, span)) in program.items.iter().enumerate() {
            self.current_item_ordinal = item_ordinal;
            match item {
                Item::Trait(td) => {
                    if valid_traits.contains(&item_ordinal) {
                        let declaration = self.declaration_identity(td.name);
                        if let Some(trait_id) = self.require_declaration_path(&declaration, span) {
                            self.register_trait_supers(trait_id, td);
                        }
                    }
                    self.collect_function_item(item, span);
                }
                Item::TypeDecl(td) => {
                    if !self.register_type_namespace_name(None, td.name, span) {
                        continue;
                    }
                    self.register_type_decl(td);
                    self.local_type_defs.insert(td.name.to_string());
                    self.source_type_defs.insert(td.name.to_string());
                }
                Item::Actor(ad) => {
                    if self.register_type_namespace_name(None, ad.name, span) {
                        self.register_actor_decl(ad);
                        self.local_type_defs.insert(ad.name.to_string());
                        self.source_type_defs.insert(ad.name.to_string());
                    }
                    self.collect_function_item(item, span);
                }
                Item::Supervisor(sd) => {
                    if self.register_type_namespace_name(None, sd.name, span) {
                        let identity = self.declaration_identity(sd.name);
                        self.register_supervisor_decl_as(sd, &identity);
                        self.local_type_defs.insert(identity.clone());
                        self.source_type_defs.insert(identity);
                    }
                    self.collect_function_item(item, span);
                }
                Item::Record(rd) => {
                    if !self.register_type_namespace_name(None, rd.name, span) {
                        continue;
                    }
                    self.register_record_decl(rd);
                    self.local_type_defs.insert(rd.name.to_string());
                    self.source_type_defs.insert(rd.name.to_string());
                }
                _ => {}
            }
        }
        // Root 5: Functions, extern blocks, constants, then impl blocks.
        for (item_ordinal, (item, span)) in program.items.iter().enumerate() {
            if matches!(
                item,
                Item::Function(_) | Item::ExternBlock(_) | Item::Const(_)
            ) {
                self.current_item_ordinal = item_ordinal;
                self.collect_function_item(item, span);
            }
        }
        for (item_ordinal, (item, span)) in program.items.iter().enumerate() {
            if matches!(item, Item::Impl(_)) {
                self.current_item_ordinal = item_ordinal;
                self.collect_function_item(item, span);
            }
        }
        self.current_item_ordinal = 0;
        self.current_module_direct_imports.clear();
        self.current_module_direct_import_bindings.clear();

        if self.lookup_declaration("std.text.regex.Pattern").is_none()
            && super::super::lints::program_contains_regex_literal(program)
        {
            self.register_embedded_regex_module();
        }

        self.report_recursive_alias_declarations();
        self.report_supertrait_cycles();
        self.collect_declared_type_param_names(program);
        self.impls_registered = true;
    }

    /// Register the target under the declaration's canonical identity. Imports
    /// publish bindings separately and never create another alias definition.
    pub(super) fn register_type_alias_decl(
        &mut self,
        decl: &hew_parser::ast::TypeAliasDecl,
        span: &Span,
    ) {
        let path = self.named_item_declaration(decl.name).map_or_else(
            || decl.name.to_string(),
            |id| self.defs.path(id).to_string(),
        );
        let Some(declaration) = self.require_declaration_path(&path, span) else {
            return;
        };
        let identity = self.defs.path(declaration).to_string();
        self.known_types.insert(identity.clone());
        self.type_visibility.insert(
            identity.clone(),
            (decl.visibility, self.current_module.clone()),
        );
        self.type_def_spans
            .entry(identity.clone())
            .or_insert_with(|| span.clone());
        let type_params = self.scopes.declaration_parameters(declaration);
        self.generic_ctx.push(
            type_params
                .iter()
                .map(|param| (param.spelling.to_string(), Ty::param(*param)))
                .collect(),
        );
        let bounds =
            self.collect_type_param_bounds(decl.type_params.as_ref(), None, &mut Vec::new());
        self.current_type_param_bounds.push(bounds);
        let mut holes = Vec::new();
        let target = self.resolve_type_expr_tracking_holes(&decl.ty, &mut holes);
        self.current_type_param_bounds.pop();
        self.generic_ctx.pop();
        self.type_aliases.insert(
            declaration,
            TypeAliasDef {
                declaration,
                type_params,
                target,
                source_module: self.current_module.clone(),
                file_index: self.current_module_idx,
            },
        );
        self.record_type_def_inference_holes(&identity, holes);
    }

    pub(in crate::check) fn resolved_type_aliases(
        &mut self,
    ) -> HashMap<crate::DefId, TypeAliasDef> {
        let previous_module = self.current_module.clone();
        let previous_index = self.current_module_idx;
        let aliases = self.type_aliases.values().cloned().collect::<Vec<_>>();
        let mut resolved = HashMap::new();
        for mut alias in aliases {
            self.current_module.clone_from(&alias.source_module);
            self.current_module_idx = alias.file_index;
            alias.target = self
                .normalize_for_use(&alias.target)
                .materialize_literal_defaults();
            resolved.insert(alias.declaration, alias);
        }
        self.current_module = previous_module;
        self.current_module_idx = previous_index;
        resolved
    }

    /// Seed root-owned names before resolving any root declaration members.
    ///
    /// Besides making declarations source-order independent, this is the
    /// local-shadow boundary for source-owned lifecycle spellings: a local
    /// `CrashNotification` remains an ordinary user type even when a canonical
    /// std import with the same leaf name is present.
    pub(super) fn seed_type_registration_scope(&mut self, items: &[Spanned<Item>]) {
        for (item, _) in items {
            match item {
                Item::TypeDecl(td) => {
                    self.local_type_defs.insert(td.name.to_string());
                    self.source_type_defs.insert(td.name.to_string());
                }
                Item::Actor(ad) => {
                    self.local_type_defs.insert(ad.name.to_string());
                    self.source_type_defs.insert(ad.name.to_string());
                }
                Item::TypeAlias(ta) => {
                    self.local_type_defs.insert(ta.name.to_string());
                    self.source_type_defs.insert(ta.name.to_string());
                }
                Item::Record(rd) => {
                    self.local_type_defs.insert(rd.name.to_string());
                    self.source_type_defs.insert(rd.name.to_string());
                }
                _ => {}
            }
        }
    }

    /// Admit `optional` wire fields only when their final semantic type is
    /// `Option<T>`.
    ///
    /// The parser cannot make this decision from syntax without rejecting a
    /// valid alias. Keeping this as the one checker-side gate means every
    /// later consumer sees either an admitted `Option<T>` field or a hard type
    /// error.
    pub(in crate::check) fn validate_wire_optional_field_admission(&mut self, program: &Program) {
        if let Some(module_graph) = &program.module_graph {
            for module_id in &module_graph.topo_order {
                if *module_id == module_graph.root {
                    continue;
                }
                let Some(module) = module_graph.modules.get(module_id) else {
                    continue;
                };
                self.current_module = Some(module_id.dotted());
                for (item, _) in &module.items {
                    self.validate_type_decl_wire_optional_fields(item);
                }
            }
        }

        self.current_module = None;
        for (item, _) in &program.items {
            self.validate_type_decl_wire_optional_fields(item);
        }
        self.current_module_idx = 0;
    }

    /// Resolve the diagnostic `source_module` routing token for a registered
    /// declaration from `self.defs`. Root-module declarations return `None`.
    pub(in crate::check) fn declaration_diagnostic_source(
        &self,
        declaration: crate::DefId,
    ) -> Option<String> {
        let module = self
            .defs
            .site(declaration)
            .and_then(crate::DeclarationOccurrence::module)
            .or_else(|| self.defs.module(declaration))?;
        if self.defs.root_module() == Some(module) {
            return None;
        }
        if let Some(source) = self.defs.module_source(module) {
            return Some(source.display().to_string());
        }
        let path = self.defs.module_path(module);
        (!path.is_empty()).then(|| path.to_string())
    }

    /// Return the checker-validated inherent `close` declaration for a
    /// `#[resource]` type, if any.
    pub(in crate::check) fn resource_close_for_ty(&self, ty: &Ty) -> Option<crate::DefId> {
        let Ty::Named { head, .. } = ty else {
            return None;
        };
        let nominal = head.nominal()?;
        self.resource_close.get(&nominal).copied()
    }

    /// Single authority for the `#[resource]` close contract, generic-opaque
    /// resource/linear restriction, and `#[linear]` abandonment-action rule.
    ///
    /// Runs once at the end of registration, before any function body is
    /// checked, and publishes `self.resource_close: NominalId -> DefId`.
    /// Every downstream stage (body checking, cleanup effects, machine purity,
    /// HIR lifecycle admission, SIR) reads `resource_close` by identity rather
    /// than scanning for `"close"`.
    pub(in crate::check) fn validate_and_index_resource_contracts(&mut self) {
        self.resource_close.clear();
        self.linear_abandon.clear();
        self.validate_misplaced_abandon_hooks();

        let mut nominals: std::collections::BTreeSet<crate::NominalId> =
            std::collections::BTreeSet::new();
        nominals.extend(self.registry.resource_type_ids().iter().copied());
        nominals.extend(self.registry.linear_type_ids().iter().copied());
        nominals.extend(self.opaque_type_ids.iter().copied());

        // Collect inherent impl methods grouped by receiver declaration once.
        let mut inherent_by_receiver: HashMap<crate::DefId, Vec<crate::DefId>> = HashMap::new();
        for (&def_id, sig) in &self.fn_sigs {
            let Some(origin) = &sig.impl_method else {
                continue;
            };
            if origin.is_inherent {
                if let Some(receiver) = origin.receiver {
                    inherent_by_receiver
                        .entry(receiver)
                        .or_default()
                        .push(def_id);
                }
            }
        }
        for methods in inherent_by_receiver.values_mut() {
            methods.sort();
        }

        let call_decl = crate::DefTable::known(crate::KnownDecl::Call);
        let outcome_decl = crate::DefTable::known(crate::KnownDecl::Outcome);
        let service_export_decl = crate::DefTable::known(crate::KnownDecl::ServiceExport);

        for nominal in nominals {
            let decl_id = nominal.declaration();
            let inherent_methods = inherent_by_receiver
                .get(&decl_id)
                .map(Vec::as_slice)
                .unwrap_or_default();
            let is_interceptor = decl_id == call_decl || decl_id == outcome_decl;
            self.validate_resource_nominal_contract(
                nominal,
                decl_id,
                inherent_methods,
                is_interceptor,
                decl_id == service_export_decl
                    || decl_id == crate::DefTable::known(crate::KnownDecl::Publication),
            );
        }
    }

    fn validate_resource_nominal_contract(
        &mut self,
        nominal: crate::NominalId,
        decl_id: crate::DefId,
        inherent_methods: &[crate::DefId],
        is_interceptor: bool,
        is_service_export: bool,
    ) {
        let is_resource = self.registry.is_resource(nominal);
        let is_linear = self.registry.is_linear(nominal);
        let is_opaque = self.opaque_type_ids.contains(&nominal);
        let decl_name = self.defs.path(decl_id).to_string();
        let decl_span = self
            .defs
            .site(decl_id)
            .map_or(0..0, crate::DeclarationOccurrence::span);
        let decl_source = self.declaration_diagnostic_source(decl_id);

        let has_type_params = self
            .type_defs
            .get(&nominal)
            .is_some_and(|td| !td.type_params.is_empty());
        if is_resource && is_opaque && !is_service_export && has_type_params {
            let mut error = TypeError::new(
                TypeErrorKind::ResourceGenericUnsupported,
                decl_span.clone(),
                format!(
                    "generic opaque resource type `{decl_name}` is not supported; \
                     generic opaque resource types have no per-instance release ABI"
                ),
            );
            error.source_module.clone_from(&decl_source);
            self.errors.push(error);
        }

        let close_methods: Vec<crate::DefId> = inherent_methods
            .iter()
            .copied()
            .filter(|method_id| {
                self.fn_sigs
                    .get(method_id)
                    .and_then(|sig| sig.impl_method.as_ref())
                    .is_some_and(|origin| origin.name == "close")
            })
            .collect();

        if is_resource {
            if close_methods.is_empty() {
                let mut error = TypeError::new(
                    TypeErrorKind::ResourceMissingClose,
                    decl_span.clone(),
                    format!(
                        "`#[resource]` type `{decl_name}` must declare \
                         `fn close(consume self) {{ ... }}` in an inherent `impl` block"
                    ),
                );
                error.source_module.clone_from(&decl_source);
                self.errors.push(error);
            } else {
                for close_id in close_methods {
                    self.validate_resource_close_method(
                        nominal,
                        close_id,
                        &decl_name,
                        decl_source.as_deref(),
                    );
                }
            }
        } else if is_opaque {
            self.validate_opaque_close_methods(&close_methods, decl_source.as_deref());
        }

        let is_record = self
            .type_defs
            .get(&nominal)
            .is_some_and(|definition| definition.kind == crate::check::TypeDefKind::Struct);
        if is_linear && !is_interceptor && (is_opaque || !is_record) {
            let what = if is_opaque {
                "`#[opaque]` type"
            } else {
                "enum"
            };
            let mut error = TypeError::new(
                TypeErrorKind::LinearNotRecord,
                decl_span,
                format!(
                    "`#[linear]` applies only to record types; {what} `{decl_name}` has no \
                     record whose release can run an abandonment action"
                ),
            );
            error.source_module = decl_source;
            self.errors.push(error);
        } else if is_linear && !is_interceptor {
            self.validate_linear_abandon(
                nominal,
                inherent_methods,
                &decl_name,
                decl_span,
                decl_source,
            );
        }
    }

    /// Index the one inherent `#[on(abandon)]` method of a `#[linear]` type.
    fn validate_linear_abandon(
        &mut self,
        nominal: crate::NominalId,
        inherent_methods: &[crate::DefId],
        decl_name: &str,
        decl_span: Span,
        decl_source: Option<String>,
    ) {
        let marked: Vec<(crate::DefId, Span)> = inherent_methods
            .iter()
            .filter_map(|id| {
                let (kind, span) = self
                    .fn_sigs
                    .get(id)?
                    .impl_method
                    .as_ref()?
                    .on_hook
                    .clone()?;
                (kind == "abandon").then_some((*id, span))
            })
            .collect();
        let Some((abandon_id, _)) = marked.first().cloned() else {
            let mut error = TypeError::new(
                TypeErrorKind::LinearMissingAbandon,
                decl_span,
                format!(
                    "`#[linear]` type `{decl_name}` must mark one inherent \
                     `fn name(consume self)` method `#[on(abandon)]`; it runs when a value \
                     is released without an explicit consuming call"
                ),
            );
            error.source_module = decl_source;
            self.errors.push(error);
            return;
        };
        for (duplicate, span) in marked.iter().skip(1) {
            let mut error = TypeError::new(
                TypeErrorKind::LinearDuplicateAbandon,
                span.clone(),
                format!(
                    "`#[linear]` type `{decl_name}` marks more than one method \
                     `#[on(abandon)]`; keep it on one method"
                ),
            );
            error.source_module = self
                .declaration_diagnostic_source(*duplicate)
                .or_else(|| decl_source.clone());
            self.errors.push(error);
        }
        let Some(sig) = self.fn_sigs.get(&abandon_id).cloned() else {
            return;
        };
        let origin = sig.impl_method.as_ref().expect("inherent provenance");
        let return_ty = self.normalize_for_use(&sig.return_type);
        let shaped = sig.consumes_receiver
            && sig.params.is_empty()
            && !self.method_declares_type_parameters(nominal, &sig)
            && return_ty == Ty::Unit
            && self.resource_close_covers_nominal(nominal, abandon_id, &sig.bounds);
        if shaped {
            self.linear_abandon.insert(nominal, abandon_id);
            return;
        }
        let mut error = TypeError::new(
            TypeErrorKind::AbandonSignature,
            origin.span.clone(),
            format!(
                "`#[on(abandon)]` method `{decl_name}.{}` must be \
                 `fn {}(consume self)`: no other or type parameters, a unit return and no `fails`",
                origin.name, origin.name
            ),
        );
        error.source_module = self
            .declaration_diagnostic_source(abandon_id)
            .or(decl_source);
        self.errors.push(error);
    }

    /// Reject `#[on(..)]` on an impl method that is not the abandonment
    /// action of a `#[linear]` type.
    fn validate_misplaced_abandon_hooks(&mut self) {
        let mut misplaced: Vec<(crate::DefId, String, Span, String)> = Vec::new();
        for (&id, sig) in &self.fn_sigs {
            let Some(origin) = &sig.impl_method else {
                continue;
            };
            let Some((kind, span)) = &origin.on_hook else {
                continue;
            };
            let linear_receiver = origin.receiver.is_some_and(|receiver| {
                self.registry
                    .is_linear(crate::NominalId::of_declaration(receiver))
            });
            let reason = if kind != "abandon" {
                format!(
                    "`#[on({kind})]` on method `{}` is not valid on an impl method; \
                     only `#[on(abandon)]` is, on a `#[linear]` type",
                    origin.name
                )
            } else if !origin.is_inherent {
                format!(
                    "`#[on(abandon)]` on trait method `{}` is not valid; mark an \
                     inherent method of the `#[linear]` type",
                    origin.name
                )
            } else if !linear_receiver {
                let resource_receiver = origin.receiver.is_some_and(|receiver| {
                    self.registry
                        .is_resource(crate::NominalId::of_declaration(receiver))
                });
                let alternative = if resource_receiver {
                    "a `#[resource]` type releases through `close`"
                } else {
                    "a value of any other type needs no abandonment action"
                };
                format!(
                    "`#[on(abandon)]` on method `{}` needs a `#[linear]` receiver type; \
                     {alternative}",
                    origin.name
                )
            } else {
                continue;
            };
            misplaced.push((id, kind.clone(), span.clone(), reason));
        }
        misplaced.sort_by_key(|(id, ..)| *id);
        for (id, _, span, reason) in misplaced {
            let mut error = TypeError::new(TypeErrorKind::AbandonNotLinear, span, reason);
            error.source_module = self.declaration_diagnostic_source(id);
            self.errors.push(error);
        }
    }

    /// Whether a method the compiler calls itself has type parameters beyond
    /// its type's own. No such call can supply them.
    fn method_declares_type_parameters(
        &self,
        nominal: crate::NominalId,
        sig: &crate::check::FnSig,
    ) -> bool {
        let owned = self
            .type_defs
            .get(&nominal)
            .map_or(0, |definition| definition.type_params.len());
        sig.type_params.len() > owned
    }

    fn validate_resource_close_method(
        &mut self,
        nominal: crate::NominalId,
        close_id: crate::DefId,
        decl_name: &str,
        decl_source: Option<&str>,
    ) {
        let Some(sig) = self.fn_sigs.get(&close_id).cloned() else {
            return;
        };
        let origin = sig.impl_method.as_ref().expect("inherent provenance");
        let close_span = origin.span.clone();
        let close_source = self
            .declaration_diagnostic_source(close_id)
            .or_else(|| decl_source.map(str::to_owned));

        if !self.resource_close_covers_nominal(nominal, close_id, &sig.bounds) {
            let mut error = TypeError::new(
                TypeErrorKind::ResourceMissingClose,
                close_span,
                format!(
                    "`#[resource]` type `{decl_name}` requires an inherent `close` \
                     whose receiver covers all of its type parameters and whose bounds \
                     follow from the resource declaration"
                ),
            );
            error.source_module = close_source;
            self.errors.push(error);
            return;
        }

        let mut valid = true;
        if self.method_declares_type_parameters(nominal, &sig) {
            valid = false;
            let mut error = TypeError::new(
                TypeErrorKind::ArityMismatch,
                close_span.clone(),
                format!(
                    "`#[resource]` type `{decl_name}` declares `close` with type \
                     parameters; `close` must take only `consume self`"
                ),
            );
            error.source_module.clone_from(&close_source);
            self.errors.push(error);
        }
        if !sig.consumes_receiver {
            valid = false;
            let mut error = TypeError::new(
                TypeErrorKind::ResourceCloseMustConsume,
                close_span.clone(),
                "`close` on a resource type must consume its receiver; write \
                 `fn close(consume self)`",
            );
            error.source_module.clone_from(&close_source);
            self.errors.push(error);
        }
        let return_ty = self.normalize_for_use(&sig.return_type);
        if return_ty != Ty::Unit {
            valid = false;
            let display = return_ty.to_string();
            let mut error = TypeError::new(
                TypeErrorKind::ResourceCloseMustReturnUnit,
                close_span.clone(),
                format!(
                    "`#[resource]` type `{decl_name}` declares `close` returning \
                     `{display}`; `close` must return unit `()`"
                ),
            );
            error.source_module.clone_from(&close_source);
            self.errors.push(error);
        }
        if !sig.params.is_empty() {
            valid = false;
            let mut error = TypeError::new(
                TypeErrorKind::ArityMismatch,
                close_span,
                format!(
                    "`#[resource]` type `{decl_name}` declares `close` with {} \
                     extra parameter(s); `close` must take only `consume self`",
                    sig.params.len()
                ),
            );
            error.source_module = close_source;
            self.errors.push(error);
        }
        if valid {
            self.resource_close.entry(nominal).or_insert(close_id);
        }
    }

    fn resource_close_covers_nominal(
        &mut self,
        nominal: crate::NominalId,
        close_id: crate::DefId,
        close_bounds: &ParamBounds,
    ) -> bool {
        let Some(type_def) = self.type_defs.get(&nominal) else {
            return close_bounds.is_empty();
        };
        if type_def.type_params.is_empty() && close_bounds.is_empty() {
            return true;
        }

        // Prove applicability to an arbitrary instance of the resource, with
        // its own rigid parameters and the assumptions its declaration grants.
        let receiver = Ty::named_head(
            crate::TypeHead::of_declaration(&self.defs, nominal),
            type_def
                .type_params
                .iter()
                .copied()
                .map(Ty::param)
                .collect(),
        );
        let (Ok(receiver), Some(binders)) = (
            ResolvedTy::from_ty(&receiver),
            self.impl_method_binders.get(&close_id),
        ) else {
            return false;
        };
        let Ok(arguments) = binders.arguments(&self.defs, close_id, &receiver) else {
            return false;
        };
        if close_bounds.is_empty() {
            return true;
        }
        let substitutions = binders
            .impl_params
            .iter()
            .copied()
            .zip(arguments.iter().map(ResolvedTy::to_ty))
            .collect();
        let snapshot = self.subst.snapshot();
        self.current_type_param_bounds.push(type_def.bounds.clone());
        let satisfied = self.impl_bounds_satisfied(close_bounds, &substitutions);
        self.current_type_param_bounds.pop();
        self.subst.restore(snapshot);
        satisfied
    }

    fn validate_opaque_close_methods(
        &mut self,
        close_methods: &[crate::DefId],
        decl_source: Option<&str>,
    ) {
        // An `#[opaque]` type's inherent `close` must also consume its receiver.
        for &close_id in close_methods {
            let Some(sig) = self.fn_sigs.get(&close_id) else {
                continue;
            };
            if !sig.consumes_receiver {
                let origin = sig.impl_method.as_ref().expect("inherent provenance");
                let mut error = TypeError::new(
                    TypeErrorKind::ResourceCloseMustConsume,
                    origin.span.clone(),
                    "`close` on a resource type must consume its receiver; write \
                     `fn close(consume self)`",
                );
                error.source_module = self
                    .declaration_diagnostic_source(close_id)
                    .or_else(|| decl_source.map(str::to_owned));
                self.errors.push(error);
            }
        }
    }

    /// Every member of a `#[wire]` declaration must itself have a wire
    /// encoding; the resolved member types come from its checked definition
    /// and the spans from the source declaration.
    pub(super) fn validate_wire_type_members(&mut self, type_decl: &TypeDecl, type_def: &TypeDef) {
        let identity = self.current_module_identity().map_or_else(
            || type_decl.name.to_string(),
            |module| format!("{module}.{}", type_decl.name),
        );
        let mut members = Vec::new();
        for item in &type_decl.body {
            match item {
                TypeBodyItem::Field { name, ty, .. } => {
                    if let Some(field_ty) = type_def.fields.get(name.name.as_str()) {
                        members.push((format!("field `{name}`"), field_ty.clone(), ty.1.clone()));
                    }
                }
                TypeBodyItem::Variant(variant) => {
                    let payload: Vec<(String, Ty, Span)> = match (
                        &variant.kind,
                        type_def.variants.get(variant.name.name.as_str()),
                    ) {
                        (VariantKind::Tuple(spans), Some(VariantDef::Tuple(tys))) => spans
                            .iter()
                            .zip(tys)
                            .enumerate()
                            .map(|(index, (span, ty))| {
                                (
                                    format!("variant `{}` payload {index}", variant.name),
                                    ty.clone(),
                                    span.1.clone(),
                                )
                            })
                            .collect(),
                        (VariantKind::Struct(spans), Some(VariantDef::Struct(fields))) => spans
                            .iter()
                            .filter_map(|(name, span)| {
                                let (_, ty) = fields
                                    .iter()
                                    .find(|(field, _)| field == name.name.as_str())?;
                                Some((
                                    format!("variant `{}` field `{name}`", variant.name),
                                    ty.clone(),
                                    span.1.clone(),
                                ))
                            })
                            .collect(),
                        _ => Vec::new(),
                    };
                    members.extend(payload);
                }
            }
        }
        self.validate_wire_type_encoding(identity.as_str(), members);
    }

    /// Populate `type_defs` with a full `TypeDef` for a non-root module's
    /// `TypeDecl`, including resolved fields and variant constructors.
    ///
    /// Deliberately skips:
    ///   - `type_def_spans` — the import path handles namespace dedup
    ///   - `TraitRegistry` registration — the import path (or C module
    ///     registry) handles trait derivation for exported types
    ///   - Wire-method registration — only relevant for the import surface
    ///
    /// It still registers enum-constructor `fn_sigs` so non-root module body
    /// checking can construct local values. The import path's later
    /// `register_type_decl` call overwrites those signatures for `pub` types
    /// with the fully side-effected version.
    pub(super) fn pre_register_type_decl(&mut self, td: &TypeDecl) {
        let scope =
            self.enter_primary_sig_scope(&[(td.type_params.as_ref(), td.where_clause.as_ref())]);
        self.pre_register_type_decl_in_scope(td);
        self.exit_primary_sig_scope(scope);
    }

    #[expect(clippy::too_many_lines, reason = "type resolution requires many cases")]
    pub(super) fn pre_register_type_decl_in_scope(&mut self, td: &TypeDecl) {
        let Some(declaration) = self.type_declaration_identity(td) else {
            let name = td.name.name.as_str();
            // A declaration refused for its prelude name has no identity and
            // is already reported.
            if !self
                .protected_prelude_declaration_collisions
                .contains(&(self.current_module.clone(), name.to_string()))
            {
                let span = self.type_def_spans.get(name).cloned().unwrap_or_default();
                self.require_declaration_path(name, &span);
            }
            return;
        };
        let canonical_name = self.defs.path(declaration).to_string();
        let declaration = crate::NominalId::of_declaration(declaration);
        if self.type_defs.contains_key(&declaration) {
            return;
        }
        // Record `#[resource]` types from pre-registered (imported)
        // modules too, so an imported handle type's inherent `close(self)`
        // consumes its receiver at the call site (mirrors `register_type_decl`).
        if td.resource_marker == hew_parser::ast::ResourceMarker::Resource {
            self.registry.register_resource_type(declaration);
        }
        if td.resource_marker == hew_parser::ast::ResourceMarker::Linear {
            self.registry.register_linear_type(declaration);
        }
        if td.repr_c {
            self.c_abi.records.insert(declaration);
        }
        if td.is_open {
            self.open_enums.insert(declaration);
        }
        if td.is_opaque {
            self.register_opaque_handle(declaration);
        }
        let kind = match td.kind {
            TypeDeclKind::Struct => TypeDefKind::Struct,
            TypeDeclKind::Enum => TypeDefKind::Enum,
        };
        let type_param_names = if td.type_params.as_ref().is_none_or(Vec::is_empty) {
            Vec::new()
        } else {
            self.declaration_parameter_heads(td.name)
        };
        let type_param_bounds = self.collect_type_param_bounds(
            td.type_params.as_ref(),
            td.where_clause.as_ref(),
            &mut Vec::new(),
        );

        // Reject duplicate type parameter names — same check as `register_type_decl`.
        {
            let mut seen: std::collections::HashSet<&str> = std::collections::HashSet::new();
            for parameter in td.type_params.as_deref().unwrap_or_default() {
                let name = parameter.name;
                if !seen.insert(name.name.as_str()) {
                    self.errors.push(TypeError::new(
                        TypeErrorKind::DuplicateDefinition,
                        0..0,
                        format!(
                            "type parameter `{name}` is defined more than once in `{}`",
                            td.name
                        ),
                    ));
                }
            }
        }

        let mut fields = HashMap::new();
        let mut field_order: Vec<String> = Vec::new();
        let mut variants = HashMap::new();
        let mut hole_vars = Vec::new();
        let enum_return_args: Vec<Ty> = type_param_names
            .iter()
            .map(|name| Ty::param(*name))
            .collect();

        for item in &td.body {
            match item {
                TypeBodyItem::Field { name, ty, .. } => {
                    let field_ty = self.resolve_registered_annotation_ty(ty, &mut hole_vars);
                    field_order.push(name.to_string());
                    fields.insert(name.to_string(), field_ty);
                }
                TypeBodyItem::Variant(variant) => {
                    let variant_member_kind =
                        if td.origin == hew_parser::ast::DeclarationOrigin::MachineState {
                            crate::DeclarationKind::MachineState
                        } else {
                            crate::DeclarationKind::Variant
                        };
                    let return_type =
                        self.variant_nominal_ty(declaration, enum_return_args.clone());
                    match &variant.kind {
                        VariantKind::Unit => {
                            variants.insert(variant.name.to_string(), VariantDef::Unit);
                            // Register variant constructor so body-checking can construct values
                            self.insert_member_sig(
                                declaration.declaration(),
                                variant.name.name,
                                variant_member_kind,
                                FnSig {
                                    type_params: type_param_names.clone(),
                                    bounds: type_param_bounds.clone(),
                                    return_type,
                                    is_builtin_variant: self.in_stdlib_registration,
                                    ..FnSig::default()
                                },
                            );
                        }
                        VariantKind::Tuple(tfields) => {
                            let variant_tys: Vec<Ty> = tfields
                                .iter()
                                .map(|field| {
                                    self.resolve_registered_annotation_ty(field, &mut hole_vars)
                                })
                                .collect();
                            variants.insert(
                                variant.name.to_string(),
                                VariantDef::Tuple(variant_tys.clone()),
                            );
                            self.insert_member_sig(
                                declaration.declaration(),
                                variant.name.name,
                                variant_member_kind,
                                FnSig {
                                    type_params: type_param_names.clone(),
                                    bounds: type_param_bounds.clone(),
                                    params: variant_tys
                                        .into_iter()
                                        .map(crate::CallableParameter::borrowed)
                                        .collect(),
                                    return_type,
                                    is_builtin_variant: self.in_stdlib_registration,
                                    ..FnSig::default()
                                },
                            );
                        }
                        VariantKind::Struct(sfields) => {
                            let variant_fields: Vec<(String, Ty)> = sfields
                                .iter()
                                .map(|(name, field)| {
                                    (
                                        name.to_string(),
                                        self.resolve_registered_annotation_ty(
                                            field,
                                            &mut hole_vars,
                                        ),
                                    )
                                })
                                .collect();
                            variants.insert(
                                variant.name.to_string(),
                                VariantDef::Struct(variant_fields),
                            );
                        }
                    }
                }
            }
        }

        let type_def = TypeDef {
            kind,
            name: td.name.to_string(),
            type_params: type_param_names,
            bounds: type_param_bounds,
            fields,
            field_order,
            variants,
            implicit_variant_fields: Self::implicit_variant_fields(td),
            methods: HashMap::new(),
            doc_comment: td.doc_comment.clone(),
            is_indirect: td.is_indirect,
        };

        // Seed the trait-registry structural member set for imported module
        // types, mirroring `register_type_decl`. An imported actor whose `ask`
        // replies with one of these types (e.g. a `pub type Result { ... }`)
        // is gated on the reply being `Send` at the dispatch site
        // (`record_actor_method_dispatch`, `E_DUPLEX_NON_SEND`). Send and the
        // sibling structural markers derive from a named type's member set; if
        // the importer's registry has no `type_fields` entry the derivation
        // hits the "unknown type — conservatively fail" branch and rejects a
        // plainly-Send imported record. Seeding it here resolves the marker
        // through the imported record's actual fields. Enums register their
        // variant-payload member set (an empty `fields` map would derive a
        // spurious Copy); the `Serializable` subset follows the same
        // wire/enum condition as the full registration path.
        let field_types: Vec<_> = if kind == TypeDefKind::Enum {
            Self::structural_member_types_for_type(&type_def)
        } else {
            type_def.fields.values().cloned().collect()
        };
        let field_types = self.expand_for_marker_registration(&field_types);
        self.registry
            .register_type(self.head_of_declaration(declaration), field_types);
        self.registry.register_type_params(
            self.head_of_declaration(declaration),
            type_def.type_params.clone(),
        );
        // Mirror the markers under the module-qualified key so a same-bare-name
        // reply from another package cannot clobber this type's Send derivation
        // at the ask-reply gate.

        // Keep the bare row as registration-local assembly state. A non-root
        // declaration is published through the canonical constructor so every
        // durable named-family insertion uses the same full-owner key path.
        if let Some(module_owner) = self.current_module_identity().map(str::to_string) {
            self.register_canonical_type_def(&module_owner, td.name.name.as_str(), &type_def);
        }
        self.file_type_def(declaration, type_def);
        self.record_type_def_inference_holes(&canonical_name, hole_vars);
        self.handle_bearing_dirty = true;
        // Pre-registered declarations may need no later member refresh. Publish
        // their data shape now, including unit enums with no payload to change.
        self.register_serial_layout(td);
    }

    /// Reserve a type-name in the given module's namespace and reject a second
    /// declaration of the same name *within the same module*.
    ///
    /// `module_owner` is the defining module (`None` for the root program and
    /// flat file imports, which share one namespace). Two distinct modules may
    /// each declare a type
    /// of the same bare name — the durable cross-module identity is the qualified
    /// `{module}.{name}` key inserted by `register_canonical_type_def`. The bare
    /// `type_def_spans` entry is still populated for the span-lookup consumers
    /// (cycle / actor-ref diagnostics); it is last-write-wins across modules and
    /// is not the uniqueness authority.
    pub(in crate::check) fn register_type_namespace_name(
        &mut self,
        module_owner: Option<&str>,
        name: hew_parser::ast::Ident,
        span: &Span,
    ) -> bool {
        let ident = name;
        let name = ident.name.as_str();
        if self.reject_protected_prelude_declaration_for_owner(module_owner, name, span) {
            return false;
        }
        if crate::ty::is_reserved_type_name(name) {
            self.errors
                .push(TypeError::reserved_type_name(span.clone(), name));
            return false;
        }
        let owner_key = (module_owner.map(str::to_string), ident);
        if let Some(prev_span) = self.type_namespace_owners.get(&owner_key).cloned() {
            self.report_duplicate_type_namespace_name(name, span, prev_span);
            return false;
        }

        self.type_namespace_owners.insert(owner_key, span.clone());
        self.type_def_spans
            .entry(name.to_string())
            .or_insert_with(|| span.clone());
        true
    }

    pub(in crate::check) fn report_duplicate_type_namespace_name(
        &mut self,
        name: &str,
        span: &Span,
        prev_span: Span,
    ) {
        self.errors.push(TypeError::duplicate_definition(
            span.clone(),
            name,
            prev_span,
        ));
    }

    pub(in crate::check) fn register_machine_type_namespace_names(
        &mut self,
        module_owner: Option<&str>,
        machine_name: &str,
        span: &Span,
    ) -> bool {
        if self.reject_protected_prelude_declaration_for_owner(module_owner, machine_name, span) {
            return false;
        }
        if crate::ty::is_reserved_type_name(machine_name) {
            self.errors
                .push(TypeError::reserved_type_name(span.clone(), machine_name));
            return false;
        }
        let machine_key = (module_owner.map(str::to_string), Ident::new(machine_name));
        if let Some(prev_span) = self.type_namespace_owners.get(&machine_key).cloned() {
            self.report_duplicate_type_namespace_name(machine_name, span, prev_span);
            return false;
        }

        self.type_namespace_owners.insert(machine_key, span.clone());
        self.type_def_spans
            .entry(machine_name.to_string())
            .or_insert_with(|| span.clone());
        true
    }

    pub(in crate::check) fn register_type_decl(&mut self, td: &TypeDecl) {
        let scope =
            self.enter_primary_sig_scope(&[(td.type_params.as_ref(), td.where_clause.as_ref())]);
        self.register_type_decl_in_scope(td);
        self.exit_primary_sig_scope(scope);
    }

    #[expect(clippy::too_many_lines, reason = "type resolution requires many cases")]
    pub(super) fn register_type_decl_in_scope(&mut self, td: &TypeDecl) {
        let Some(declaration) = self.type_declaration_identity(td) else {
            let name = td.name.name.as_str();
            // A declaration refused for its prelude name has no identity and
            // is already reported.
            if !self
                .protected_prelude_declaration_collisions
                .contains(&(self.current_module.clone(), name.to_string()))
            {
                let span = self.type_def_spans.get(name).cloned().unwrap_or_default();
                self.require_declaration_path(name, &span);
            }
            return;
        };
        if td.origin == hew_parser::ast::DeclarationOrigin::MachineReport {
            self.must_use_types.insert(declaration);
        }
        let canonical_name = self.defs.path(declaration).to_string();
        let declaration = crate::NominalId::of_declaration(declaration);
        match td.resource_marker {
            hew_parser::ast::ResourceMarker::Resource => {
                self.registry.register_resource_type(declaration);
            }
            hew_parser::ast::ResourceMarker::Linear => {
                self.registry.register_linear_type(declaration);
            }
            hew_parser::ast::ResourceMarker::None => {}
        }
        if td.repr_c {
            self.c_abi.records.insert(declaration);
        }
        if td.is_open {
            self.open_enums.insert(declaration);
        }
        if td.is_opaque {
            self.register_opaque_handle(declaration);
        }

        let kind = match td.kind {
            TypeDeclKind::Struct => TypeDefKind::Struct,
            TypeDeclKind::Enum => TypeDefKind::Enum,
        };

        let mut fields = HashMap::new();
        let mut field_order: Vec<String> = Vec::new();
        let mut variants = HashMap::new();
        let mut variant_order = Vec::new();
        let mut hole_vars = Vec::new();
        let type_param_names = if td.type_params.as_ref().is_none_or(Vec::is_empty) {
            Vec::new()
        } else {
            self.declaration_parameter_heads(td.name)
        };

        // Reject duplicate type parameter names within the same declaration.
        // The parser cannot catch this because `parse_type_params` has no
        // seen-name accumulator; the checker is the authoritative gatekeeper.
        {
            let mut seen: std::collections::HashSet<&str> = std::collections::HashSet::new();
            for parameter in td.type_params.as_deref().unwrap_or_default() {
                let name = parameter.name;
                if !seen.insert(name.name.as_str()) {
                    self.errors.push(TypeError::new(
                        TypeErrorKind::DuplicateDefinition,
                        0..0,
                        format!(
                            "type parameter `{name}` is defined more than once in `{}`",
                            td.name
                        ),
                    ));
                }
            }
        }

        let type_param_bounds = self.collect_type_param_bounds(
            td.type_params.as_ref(),
            td.where_clause.as_ref(),
            &mut Vec::new(),
        );
        let enum_return_args: Vec<Ty> = type_param_names
            .iter()
            .map(|name| Ty::param(*name))
            .collect();

        for item in &td.body {
            match item {
                TypeBodyItem::Field { name, ty, .. } => {
                    let field_ty = self.resolve_registered_annotation_ty(ty, &mut hole_vars);
                    field_order.push(name.to_string());
                    fields.insert(name.to_string(), field_ty);
                }
                TypeBodyItem::Variant(variant) => {
                    variant_order.push(variant.name.to_string());
                    let variant_member_kind =
                        if td.origin == hew_parser::ast::DeclarationOrigin::MachineState {
                            crate::DeclarationKind::MachineState
                        } else {
                            crate::DeclarationKind::Variant
                        };
                    let return_type =
                        self.variant_nominal_ty(declaration, enum_return_args.clone());
                    match &variant.kind {
                        VariantKind::Unit => {
                            variants.insert(variant.name.to_string(), VariantDef::Unit);
                            self.insert_member_sig(
                                declaration.declaration(),
                                variant.name.name,
                                variant_member_kind,
                                FnSig {
                                    type_params: type_param_names.clone(),
                                    bounds: type_param_bounds.clone(),
                                    return_type,
                                    is_builtin_variant: self.in_stdlib_registration,
                                    ..FnSig::default()
                                },
                            );
                        }
                        VariantKind::Tuple(fields) => {
                            let variant_tys: Vec<Ty> = fields
                                .iter()
                                .map(|field| {
                                    self.resolve_registered_annotation_ty(field, &mut hole_vars)
                                })
                                .collect();
                            variants.insert(
                                variant.name.to_string(),
                                VariantDef::Tuple(variant_tys.clone()),
                            );

                            self.insert_member_sig(
                                declaration.declaration(),
                                variant.name.name,
                                variant_member_kind,
                                FnSig {
                                    type_params: type_param_names.clone(),
                                    bounds: type_param_bounds.clone(),
                                    params: variant_tys
                                        .into_iter()
                                        .map(crate::CallableParameter::borrowed)
                                        .collect(),
                                    return_type,
                                    is_builtin_variant: self.in_stdlib_registration,
                                    ..FnSig::default()
                                },
                            );
                        }
                        VariantKind::Struct(fields) => {
                            let variant_fields: Vec<(String, Ty)> = fields
                                .iter()
                                .map(|(name, field)| {
                                    (
                                        name.to_string(),
                                        self.resolve_registered_annotation_ty(
                                            field,
                                            &mut hole_vars,
                                        ),
                                    )
                                })
                                .collect();
                            variants.insert(
                                variant.name.to_string(),
                                VariantDef::Struct(variant_fields),
                            );
                        }
                    }
                }
            }
        }

        let type_def = TypeDef {
            kind,
            name: td.name.to_string(),
            type_params: type_param_names.clone(),
            bounds: type_param_bounds,
            fields,
            field_order,
            variants,
            implicit_variant_fields: Self::implicit_variant_fields(td),
            methods: HashMap::new(),
            doc_comment: td.doc_comment.clone(),
            is_indirect: td.is_indirect,
        };

        // Register with trait registry for Send/Copy/... derivation.
        //
        // Structural markers (`Copy`, `Send`, `Clone`, …) derive from a Named
        // type's reachable member types. For a struct/record those are its
        // fields; for an ENUM they are the variant PAYLOAD types — an enum with
        // a `string`-payload variant is NOT Copy even though it has no named
        // fields. The marker registry stores member types by name, and its
        // derivation walks them with `all(...)` (vacuously true on an empty
        // list), so an enum registered with only its (empty) `fields` would be
        // spuriously Copy. Register the variant-inclusive member set for
        // enums; a spurious Copy routes owned-payload enum Vecs down the
        // BitCopy path, which panics at run time on the stride.
        let field_types: Vec<_> = if kind == TypeDefKind::Enum {
            Self::structural_member_types_for_type(&type_def)
        } else {
            type_def.fields.values().cloned().collect()
        };
        let field_types = self.expand_for_marker_registration(&field_types);

        self.registry
            .register_type(self.head_of_declaration(declaration), field_types);
        self.registry.register_type_params(
            self.head_of_declaration(declaration),
            type_param_names.clone(),
        );
        // Mirror the markers under the module-qualified key (when this type is
        // declared in a non-root module) so a same-bare-name reply from another
        // package cannot clobber this type's Send derivation at the ask-reply
        // gate. `register_qualified_type_alias` repeats this for the pub import
        // surface; this covers the registration call itself.

        self.file_type_def(declaration, type_def);
        self.record_type_def_inference_holes(&canonical_name, hole_vars);
        self.handle_bearing_dirty = true;

        self.register_serial_layout(td);
        // A wire type registers its qualified alias and has its version constraints checked.
        if let Some(ref wire) = td.wire {
            self.register_wire_methods(td);
            self.validate_wire_version_constraints(td.name.name.as_str(), wire);
        }
    }

    /// Register a `record` declaration into the type table.
    ///
    /// Named-field form: populates `type_defs.fields` so that
    /// `check_struct_init` and `check_field_access` resolve field types by
    /// name.
    ///
    /// Tuple-positional form: registers a constructor `fn_sig` so that
    /// `R(1, 2)` resolves as a function call returning `Ty::Named { name: R
    /// }`.  The `fields` map is left empty — this deliberately prevents
    /// `.0`/`.1` index-style access (A-D2: positional destructuring only).
    ///
    /// In both cases `type_defs` receives a `TypeDef` with
    /// `kind = TypeDefKind::Record` so the field-write rejection in
    /// `statements.rs` can identify record types.
    pub(in crate::check) fn register_record_decl(&mut self, rd: &RecordDecl) {
        let scope =
            self.enter_primary_sig_scope(&[(rd.type_params.as_ref(), rd.where_clause.as_ref())]);
        self.register_record_decl_in_scope(rd);
        self.exit_primary_sig_scope(scope);
    }

    pub(super) fn register_record_decl_in_scope(&mut self, rd: &RecordDecl) {
        let type_param_names = if rd.type_params.as_ref().is_none_or(Vec::is_empty) {
            Vec::new()
        } else {
            self.declaration_parameter_heads(rd.name)
        };
        let type_param_bounds = self.collect_type_param_bounds(
            rd.type_params.as_ref(),
            rd.where_clause.as_ref(),
            &mut Vec::new(),
        );

        // Build the return type for constructors: `R` or `R<T1, T2, …>`
        let enum_return_args: Vec<Ty> = type_param_names
            .iter()
            .map(|name| Ty::param(*name))
            .collect();
        let Some(declaration) = self.named_item_declaration(rd.name) else {
            return;
        };
        let declaration_name = self.defs.path(declaration).to_string();
        let nominal = crate::NominalId::of_declaration(declaration);
        let head = self.head_of_declaration(nominal);
        let return_type = Ty::named_head(head, enum_return_args);

        let mut fields: HashMap<String, Ty> = HashMap::new();
        let mut field_order: Vec<String> = Vec::new();
        let mut hole_vars = Vec::new();
        // Positional field types for tuple records, collected for marker
        // derivation (A-4). Named-record fields come from `type_def.fields`.
        let mut tuple_field_types: Vec<Ty> = Vec::new();

        match &rd.kind {
            RecordKind::Named(record_fields) => {
                for rf in record_fields {
                    let field_ty = self.resolve_registered_annotation_ty(&rf.ty, &mut hole_vars);
                    field_order.push(rf.name.to_string());
                    fields.insert(rf.name.to_string(), field_ty);
                }
            }
            RecordKind::Tuple(positional_types) => {
                // Resolve each positional field type for the constructor signature.
                let param_tys: Vec<Ty> = positional_types
                    .iter()
                    .map(|te| self.resolve_registered_annotation_ty(te, &mut hole_vars))
                    .collect();

                // Capture positional types for marker registration before moving
                // param_tys into fn_sigs. The `fields` map intentionally stays
                // empty — `.0`/`.1` access is not permitted on tuple records (A-D2).
                tuple_field_types.clone_from(&param_tys);

                // Register a constructor function so `R(1, 2)` resolves via
                // `check_call`.  The `fields` map intentionally stays empty —
                // `.0`/`.1` access is not permitted on tuple records (A-D2).
                let signature = FnSig {
                    type_params: type_param_names.clone(),
                    bounds: type_param_bounds.clone(),
                    params: param_tys
                        .into_iter()
                        .map(crate::CallableParameter::borrowed)
                        .collect(),
                    return_type: return_type.clone(),
                    ..FnSig::default()
                };
                self.insert_fn_sig(declaration, signature);
            }
        }

        let type_def = TypeDef {
            kind: TypeDefKind::Record,
            name: rd.name.to_string(),
            type_params: type_param_names.clone(),
            bounds: type_param_bounds,
            fields,
            field_order,
            variants: HashMap::new(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::new(),
            doc_comment: rd.doc_comment.clone(),
            is_indirect: false,
        };

        // Register all field types for marker derivation (Eq/Hash/Send/
        // Clone/Copy). Named-field records use type_def.fields; tuple records
        // use the positional types captured above (type_def.fields is empty for
        // tuple records by design — A-D2).
        let field_types: Vec<Ty> = if tuple_field_types.is_empty() {
            type_def.fields.values().cloned().collect()
        } else {
            tuple_field_types
        };
        let field_types = self.expand_for_marker_registration(&field_types);
        self.registry.register_type(head, field_types);
        self.registry
            .register_type_params(head, type_param_names.clone());
        // Mark this as a record type so implements_marker applies the correct
        // value-type semantics (Resource always false; all other markers field-driven).
        self.registry.register_record_type(head);

        self.register_record_serial_layout(
            &declaration_name,
            matches!(rd.kind, RecordKind::Tuple(_)),
            &type_def,
        );
        self.file_type_def(nominal, type_def);
        self.record_type_def_inference_holes(declaration_name.as_str(), hole_vars);
        self.handle_bearing_dirty = true;
    }

    /// Register a `#[wire]` type's module-qualified alias.
    pub(in crate::check) fn register_wire_methods(&mut self, td: &hew_parser::ast::TypeDecl) {
        if let Some(module_owner) = self.current_module_identity().map(str::to_string) {
            self.register_qualified_type_alias(&module_owner, td.name.name.as_str());
        }
    }

    /// Validate version constraints on a wire type.
    pub(in crate::check) fn validate_wire_version_constraints(
        &mut self,
        type_name: &str,
        wire: &hew_parser::ast::WireMetadata,
    ) {
        use crate::error::Severity;

        let decl_span = self.type_def_spans.get(type_name).cloned().unwrap_or(0..0);
        let version = wire.version;
        let min_version = wire.min_version;

        // min_version cannot exceed version
        if let (Some(min_v), Some(v)) = (min_version, version) {
            if min_v > v {
                self.errors.push(TypeError {
                    fixes: Vec::new(),
                    severity: Severity::Error,
                    kind: TypeErrorKind::InvalidOperation,
                    span: decl_span.clone(),
                    message: format!(
                        "wire `{type_name}`: min_version ({min_v}) cannot exceed version ({v})"
                    ),
                    notes: vec![],
                    suggestions: vec![],
                    source_module: self.current_module.clone(),
                });
            }
        }

        // Per-field `since` constraints
        for fm in &wire.field_meta {
            if let Some(since) = fm.since {
                if version.is_none() {
                    // since has no effect without a schema version
                    self.warnings.push(TypeError {
                        fixes: Vec::new(),
                        severity: Severity::Warning,
                        kind: TypeErrorKind::StyleSuggestion,
                        span: decl_span.clone(),
                        message: format!(
                            "wire `{type_name}.{}`: field has `since {since}` but type \
                             has no #[wire(version = N)] attribute",
                            fm.field_name
                        ),
                        notes: vec![],
                        suggestions: vec![],
                        source_module: self.current_module.clone(),
                    });
                }

                // since cannot exceed version
                if let Some(v) = version {
                    if since > v {
                        self.errors.push(TypeError {
                            fixes: Vec::new(),
                            severity: Severity::Error,
                            kind: TypeErrorKind::InvalidOperation,
                            span: decl_span.clone(),
                            message: format!(
                                "wire `{type_name}.{}`: since ({since}) cannot exceed \
                                 schema version ({v})",
                                fm.field_name
                            ),
                            notes: vec![],
                            suggestions: vec![],
                            source_module: self.current_module.clone(),
                        });
                    }
                }
            }

            // Warn if version > 1 and a non-optional field lacks `since`
            if let Some(v) = version {
                if v > 1 && fm.since.is_none() && !fm.is_optional {
                    self.warnings.push(TypeError {
                        fixes: Vec::new(),
                        severity: Severity::Warning,
                        kind: TypeErrorKind::StyleSuggestion,
                        span: decl_span.clone(),
                        message: format!(
                            "wire `{type_name}.{}`: non-optional field has no `since` annotation \
                             (schema version is {v})",
                            fm.field_name
                        ),
                        notes: vec![],
                        suggestions: vec![],
                        source_module: self.current_module.clone(),
                    });
                }
            }
        }
    }

    /// Register a machine declaration as a type definition with variants and methods.
    #[expect(
        clippy::too_many_lines,
        reason = "machine registration covers states, events, and generated methods"
    )]
    pub(in crate::check) fn register_machine_decl(&mut self, md: &MachineDecl, span: &Span) {
        // Build the machine's self-type: `Machine` or `Machine<T, U, …>`.
        // The declared trait bounds live on the machine's `TypeDef`, consulted
        // at use sites (struct-state brace init), and are mirrored onto
        // unit-state constructor FnSigs for the call path.
        let type_param_names = self.source_parameter_heads(&md.type_params, span);
        // Inline `<T: Trait>` and `where T: Trait` bounds are one set: the
        // bound is satisfied at the instantiation site iff the substituted
        // type implements the trait, wherever it was written.
        let type_param_bounds = self.collect_type_param_bounds(
            Some(&md.type_params),
            md.where_clause.as_ref(),
            &mut Vec::new(),
        );
        // Register const-generic parameter declarations
        // into the side table so instantiation-site validation
        // can recover arity, types, and
        // defaults without re-walking the parser AST. We also enforce
        // here that const-param names do not shadow type-param names.
        if !md.const_params.is_empty() {
            let type_param_names: std::collections::HashSet<&str> = md
                .type_params
                .iter()
                .map(|p| p.name.name.as_str())
                .collect();
            let mut const_param_decls: Vec<super::types::MachineConstParamDecl> =
                Vec::with_capacity(md.const_params.len());
            let mut seen_const_names: std::collections::HashSet<&str> =
                std::collections::HashSet::new();
            for cp in &md.const_params {
                if type_param_names.contains(cp.name.name.as_str()) {
                    self.errors.push(crate::error::TypeError::new(
                        crate::error::TypeErrorKind::DuplicateDefinition,
                        span.clone(),
                        format!(
                            "const parameter `{}` on machine `{}` shadows a type parameter \
                             of the same name",
                            cp.name, md.name
                        ),
                    ));
                    continue;
                }
                if !seen_const_names.insert(cp.name.name.as_str()) {
                    self.errors.push(crate::error::TypeError::new(
                        crate::error::TypeErrorKind::DuplicateDefinition,
                        span.clone(),
                        format!(
                            "duplicate const parameter `{}` on machine `{}`",
                            cp.name, md.name
                        ),
                    ));
                    continue;
                }
                let ty = match cp.ty {
                    hew_parser::ast::ConstParamTy::Usize => {
                        super::types::MachineConstParamTy::Usize
                    }
                };
                const_param_decls.push(super::types::MachineConstParamDecl {
                    name: cp.name.to_string(),
                    ty,
                    default: cp.default,
                });
            }
            if !const_param_decls.is_empty() {
                self.machine_const_params
                    .insert(md.name.to_string(), const_param_decls);
            }
        }
        let machine_generic_args: Vec<Ty> = type_param_names
            .iter()
            .map(|name| Ty::param(*name))
            .collect();
        let Some(machine) = self.named_item_declaration(md.name) else {
            return;
        };
        let machine_identity = self.defs.path(machine).to_string();
        let machine_head = self.head_of_declaration(crate::NominalId::of_declaration(machine));
        let machine_ty = Ty::named_head(machine_head, machine_generic_args.clone());

        let event_type_name = format!("{}.Event", md.name);
        let Some(event) = self.defs.member_of_kind(
            machine,
            hew_parser::ast::sym::EVENT,
            crate::DeclarationKind::MachineEventType,
        ) else {
            return;
        };
        let event_identity = self.defs.path(event).to_string();
        let event = crate::NominalId::of_declaration(event);
        let event_head = self.head_of_declaration(event);
        let event_ty = Ty::named_head(event_head, machine_generic_args.clone());

        let mut variants = HashMap::new();
        let mut machine_hole_vars = Vec::new();
        for state in &md.states {
            if state.fields.is_empty() {
                variants.insert(state.name.to_string(), VariantDef::Unit);
                // Register unit state constructor as a function. For generic
                // machines (e.g. `machine Worker<T>`), the constructor returns
                // `Worker<T>` so callers can instantiate with concrete args.
                self.insert_member_sig(
                    machine,
                    state.name.name,
                    crate::DeclarationKind::MachineState,
                    FnSig {
                        type_params: type_param_names.clone(),
                        bounds: type_param_bounds.clone(),
                        return_type: machine_ty.clone(),
                        ..FnSig::default()
                    },
                );
            } else {
                let variant_fields: Vec<(String, Ty)> = state
                    .fields
                    .iter()
                    .map(|(name, spanned_te)| {
                        (
                            name.to_string(),
                            self.resolve_registered_annotation_ty(
                                spanned_te,
                                &mut machine_hole_vars,
                            ),
                        )
                    })
                    .collect();
                variants.insert(state.name.to_string(), VariantDef::Struct(variant_fields));
            }
        }

        let type_def = TypeDef {
            kind: TypeDefKind::Machine,
            name: md.name.to_string(),
            type_params: type_param_names.clone(),
            bounds: type_param_bounds.clone(),
            fields: HashMap::new(),
            field_order: vec![],
            variants,
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::new(),
            doc_comment: None,
            is_indirect: false,
        };

        // Register field types for Send derivation
        let mut all_field_types = Vec::new();
        for state in &md.states {
            for (_, spanned_te) in &state.fields {
                all_field_types.push(self.resolve_type_expr(spanned_te));
            }
        }
        let all_field_types = self.expand_for_marker_registration(&all_field_types);
        self.registry.register_type(machine_head, all_field_types);
        self.registry
            .register_type_params(machine_head, type_param_names.clone());

        self.file_type_def(crate::NominalId::of_declaration(machine), type_def);
        self.record_type_def_inference_holes(&machine_identity, machine_hole_vars);
        self.known_types.insert(md.name.to_string());
        self.known_types.insert(machine_identity.clone());

        let mut event_variants = HashMap::new();
        let mut event_hole_vars = Vec::new();
        for event in &md.events {
            if event.fields.is_empty() {
                event_variants.insert(event.name.to_string(), VariantDef::Unit);
            } else {
                let variant_fields: Vec<(String, Ty)> = event
                    .fields
                    .iter()
                    .map(|(name, spanned_te)| {
                        (
                            name.to_string(),
                            self.resolve_registered_annotation_ty(spanned_te, &mut event_hole_vars),
                        )
                    })
                    .collect();
                event_variants.insert(event.name.to_string(), VariantDef::Struct(variant_fields));
            }
        }
        let event_type_def = TypeDef {
            kind: TypeDefKind::Enum,
            name: event_type_name.clone(),
            type_params: type_param_names.clone(),
            bounds: type_param_bounds.clone(),
            fields: HashMap::new(),
            field_order: vec![],
            variants: event_variants,
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::new(),
            doc_comment: None,
            is_indirect: false,
        };
        // Register the event companion's variant-payload member types for
        // Send/… derivation — the same call an ordinary `enum`
        // declaration gets in `register_type_decl`. Without this the
        // companion enum has no `type_fields` entry, so `TraitRegistry`
        // treats it as an unknown type and conservatively derives every
        // marker false — including `Send` — even when every event payload
        // is itself Send (the spec's actor example sends the companion enum
        // to a `receive fn`).
        let event_field_types = Self::structural_member_types_for_type(&event_type_def);
        let event_field_types = self.expand_for_marker_registration(&event_field_types);
        self.registry.register_type(event_head, event_field_types);
        self.registry
            .register_type_params(event_head, type_param_names.clone());
        self.file_type_def(event, event_type_def);
        self.handle_bearing_dirty = true;
        self.record_type_def_inference_holes(&event_identity, event_hole_vars);
        self.known_types.insert(event_type_name.clone());
        self.known_types.insert(event_identity);

        // Register the step() method on the machine type
        if let Some(td) = self
            .type_defs
            .get_mut(&crate::NominalId::of_declaration(machine))
        {
            td.methods.insert(
                "step".to_string(),
                FnSig {
                    param_names: vec!["event".to_string()],
                    params: vec![crate::CallableParameter::borrowed(event_ty.clone())],
                    ..FnSig::default()
                },
            );
            // Register state_name() method
            td.methods.insert(
                "state_name".to_string(),
                FnSig {
                    return_type: Ty::String,
                    ..FnSig::default()
                },
            );
            // Register take_emits(event) method: removes every queued emit
            // matching (this machine's type id, the argument's event tag)
            // from the thread-local emit queue and returns the count
            // removed. Sibling of `step`/`state_name` — same event
            // companion enum param.
            td.methods.insert(
                "take_emits".to_string(),
                FnSig {
                    param_names: vec!["event".to_string()],
                    params: vec![crate::CallableParameter::borrowed(event_ty)],
                    return_type: Ty::I64,
                    ..FnSig::default()
                },
            );
        }
    }
}
