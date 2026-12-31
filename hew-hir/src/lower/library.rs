//! An item and the side tables produced while lowering it share a lifetime.
//! The owning module revision supplies the lock and the identity range.
use super::*;
use std::sync::{Mutex, OnceLock};

type Entries<T> =
    Mutex<HashMap<(TargetArch, hew_types::DefId), Arc<OnceLock<(Option<T>, Tables)>>>>;

#[derive(Default)]
pub(super) struct Items {
    functions: Entries<crate::verify::SharedFunction>,
    pub(super) types: Entries<HirTypeDecl>,
    pub(super) records: Entries<HirRecordDecl>,
    pub(super) constants: Entries<crate::node::HirConst>,
    pub(super) actors: Entries<HirActorDecl>,
    pub(super) supervisors: Entries<HirSupervisorDecl>,
    pub(super) externs: Entries<crate::node::HirExternFn>,
}

#[derive(Default)]
pub(super) struct Tables {
    regex_literals: Vec<HirRegexLiteral>,
    regex_literal_index: HashMap<String, u32>,
    pattern_scopes: crate::HirPatternScopes,
    checked_sites: HashMap<SiteId, SpanKey>,
    diagnostics: Vec<HirDiagnostic>,
    indexed_place_operations: HashMap<SiteId, hew_types::WritableIndex>,
    pending_lambda_actors: Vec<HirActorDecl>,
    snapshot_methods: Vec<HirFn>,
    supervisor_child_slots: HashMap<SiteId, ChildSlot>,
    call_site_type_args: HashMap<SiteId, Vec<ResolvedTy>>,
    item_files: HashMap<ItemId, u32>,
    item_receivers: HashMap<ItemId, ResolvedTy>,
}

impl Tables {
    fn swap_tables(&mut self, ctx: &mut LowerCtx<'_>) {
        use std::mem::swap;
        swap(&mut self.snapshot_methods, &mut ctx.snapshot_methods);
        swap(
            &mut self.supervisor_child_slots,
            &mut ctx.supervisor_child_slots,
        );
        swap(&mut self.regex_literals, &mut ctx.regex_literals);
        swap(&mut self.regex_literal_index, &mut ctx.regex_literal_index);
        swap(&mut self.pattern_scopes, &mut ctx.pattern_scopes);
        swap(&mut self.checked_sites, &mut ctx.checked_sites);
        swap(&mut self.diagnostics, &mut ctx.diagnostics);
        swap(
            &mut self.indexed_place_operations,
            &mut ctx.indexed_place_operations,
        );
        swap(
            &mut self.pending_lambda_actors,
            &mut ctx.pending_lambda_actors,
        );
        swap(&mut self.call_site_type_args, &mut ctx.call_site_type_args);
        swap(&mut self.item_files, &mut ctx.item_files);
        swap(&mut self.item_receivers, &mut ctx.item_receivers);
    }

    fn install(&self, ctx: &mut LowerCtx<'_>) {
        ctx.snapshot_methods
            .extend_from_slice(&self.snapshot_methods);
        ctx.supervisor_child_slots
            .extend(self.supervisor_child_slots.clone());
        for literal in &self.regex_literals {
            ctx.alloc_regex_literal(&literal.pattern);
        }
        ctx.pattern_scopes
            .continuations
            .extend(&self.pattern_scopes.continuations);
        ctx.pattern_scopes
            .fallthroughs
            .extend(&self.pattern_scopes.fallthroughs);
        ctx.checked_sites.extend(self.checked_sites.clone());
        ctx.diagnostics.extend_from_slice(&self.diagnostics);
        ctx.indexed_place_operations
            .extend(self.indexed_place_operations.clone());
        ctx.pending_lambda_actors
            .extend_from_slice(&self.pending_lambda_actors);
        ctx.call_site_type_args
            .extend(self.call_site_type_args.clone());
        ctx.item_files.extend(&self.item_files);
        ctx.item_receivers.extend(self.item_receivers.clone());
    }
}

impl LowerCtx<'_> {
    pub(super) fn deferred_body(&self, declaration: hew_types::DefId) -> bool {
        matches!(
            self.defs.std_body(declaration),
            Some(hew_types::def_table::StdBody::Deferred { .. })
        )
    }

    pub(super) fn library_item_id(&self, declaration: hew_types::DefId) -> Option<ItemId> {
        let (owner, _) = declaration.library_row()?;
        self.library.get(&owner)?;
        Some(ItemId(self.defs.library_body_range(declaration)?.start))
    }

    pub(super) fn lower_function_item(
        &mut self,
        func: &FnDecl,
        name: &str,
        id: ItemId,
        span: std::ops::Range<usize>,
        impl_type_params: &[hew_types::ParamHead],
        declaration: hew_types::DefId,
    ) -> Option<Arc<HirFn>> {
        let entry = self.lower_item(
            declaration,
            |items| &items.functions,
            |ctx| {
                let id = ctx.library_item_id(declaration).unwrap_or(id);
                let facts = ctx.display_facts.context();
                let enclosing = facts.enter_selection_body(Some(declaration));
                let lowered =
                    ctx.lower_fn_body_item(func, name, id, span, impl_type_params, declaration);
                let _ = facts.enter_selection_body(enclosing);
                lowered.map(crate::verify::SharedFunction::new)
            },
        )?;
        let function = Arc::clone(&entry.function);
        if declaration
            .library_row()
            .and_then(|(owner, _)| self.library.get(&owner))
            .is_some_and(|slot| slot.retained())
        {
            self.function_proofs.register(entry);
        }
        Some(function)
    }

    pub(super) fn lower_item<T: Clone>(
        &mut self,
        declaration: hew_types::DefId,
        table: impl FnOnce(&Items) -> &Entries<T>,
        lower: impl FnOnce(&mut Self) -> Option<T>,
    ) -> Option<T> {
        let Some(slot) = declaration
            .library_row()
            .and_then(|(owner, _)| self.library.get(&owner))
        else {
            return lower(self);
        };
        // Without a retained client the lowered item and side tables can
        // go directly to the output. Keep the same reserved ID range.
        if !slot.retained() {
            let range = self
                .defs
                .library_body_range(declaration)
                .expect("library body range");
            let prior = std::mem::replace(&mut self.ids, IdGen::body(range));
            let item = lower(self);
            self.ids = prior;
            return item;
        }
        let cell = table(slot.get::<Items>())
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .entry((self.target_arch, declaration))
            .or_default()
            .clone();
        let (item, tables) = cell.get_or_init(|| {
            let range = self
                .defs
                .library_body_range(declaration)
                .expect("library body range");
            let prior = std::mem::replace(&mut self.ids, IdGen::body(range));
            let mut result = Tables::default();
            result.swap_tables(self);
            let item = lower(self);
            result.swap_tables(self);
            self.ids = prior;
            (item, result)
        });
        tables.install(self);
        item.clone()
    }
}
