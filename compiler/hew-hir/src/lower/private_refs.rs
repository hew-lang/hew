//! Private-reference scanning for imported impls and functions.

use super::*;

/// Close imported private helpers over checker-resolved declaration uses.
/// Local bindings with the same spelling never enter this graph. Function
/// values and references inside closures use the same checked resolution table
/// as direct calls.
pub(super) fn collect_imported_private_fn_closure(
    ctx: &LowerCtx,
    module: &hew_parser::module::Module,
    indices: &hew_parser::module::FileSpanIndices,
    test_entries: &[hew_types::TestEntryPlan],
    declaration_uses: &[(&SpanKey, &hew_types::DefId)],
) -> HashSet<usize> {
    let mut private = HashMap::default();
    let mut roots = Vec::new();
    let mut reachable = HashSet::default();
    for (ordinal, (item, span)) in module.items.iter().enumerate() {
        let index = indices.item_index(&module.id, ordinal).unwrap_or_default();
        match item {
            Item::Function(function) if !function.visibility.is_pub() => {
                let owner = ctx.declaration_module_by_file_index.get(&index).copied();
                let occurrence = hew_types::DeclarationOccurrence::new_with_synthetic_ordinal(
                    owner,
                    span,
                    ordinal,
                    hew_types::DeclarationKind::Function,
                    0,
                );
                if let Some(declaration) = ctx.defs.declaration(occurrence) {
                    private.insert(declaration, (ordinal, index, span));
                    if test_entries.iter().any(|entry| entry.entry == declaration) {
                        reachable.insert(ordinal);
                        roots.push((index, span));
                    }
                }
            }
            // Every other item is emitted whatever its visibility: a private
            // actor reached through a public supervisor or spawning function
            // still runs its handlers, so a helper they call is live.
            _ => roots.push((index, span)),
        }
    }
    close_private_fn_uses(ctx, &private, roots, reachable, declaration_uses)
}

/// Embedded source helpers share imported functions' exact declaration-use
/// closure, including function values and references inside closures.
pub(super) fn collect_builtin_private_fn_closure(
    ctx: &mut LowerCtx,
    items: &[hew_parser::ast::Spanned<Item>],
    builtin_item_index: impl Fn(usize) -> u32,
    declaration_uses: &[(&SpanKey, &hew_types::DefId)],
) -> HashSet<usize> {
    let mut private = HashMap::default();
    let mut roots = Vec::new();
    let saved_index = ctx.current_module_idx;
    let saved_ordinal = ctx.current_item_ordinal;
    for (ordinal, (item, span)) in items.iter().enumerate() {
        let index = builtin_item_index(ordinal);
        ctx.current_module_idx = index;
        ctx.current_item_ordinal = ordinal;
        match item {
            Item::Function(function) if !function.visibility.is_pub() => {
                if let Some(declaration) =
                    ctx.source_declaration(span, hew_types::DeclarationKind::Function, 0)
                {
                    private.insert(declaration, (ordinal, index, span));
                }
            }
            _ => roots.push((index, span)),
        }
    }
    ctx.current_module_idx = saved_index;
    ctx.current_item_ordinal = saved_ordinal;
    close_private_fn_uses(ctx, &private, roots, HashSet::default(), declaration_uses)
}

fn close_private_fn_uses<'a>(
    ctx: &LowerCtx,
    private: &HashMap<hew_types::DefId, (usize, u32, &'a Span)>,
    mut roots: Vec<(u32, &'a Span)>,
    mut reachable: HashSet<usize>,
    declaration_uses: &[(&SpanKey, &hew_types::DefId)],
) -> HashSet<usize> {
    if private.is_empty() {
        return reachable;
    }
    // Omitted arguments are checked calls even though their provider does not
    // occur as an identifier in source. Seed the same declaration-use closure
    // from the checker's explicit provider targets.
    let constructor_defaults = ctx
        .spawn_argument_slots
        .values()
        .flatten()
        .filter_map(|slot| match slot {
            hew_types::check::SpawnSlot::ArgumentDefault(default) => Some(default),
            _ => None,
        });
    for default in ctx
        .call_default_arguments
        .values()
        .flatten()
        .chain(constructor_defaults)
    {
        let CallTarget::User(declaration) = default.target else {
            continue;
        };
        if let Some((ordinal, index, span)) = private.get(&declaration) {
            if reachable.insert(*ordinal) {
                roots.push((*index, *span));
            }
        }
    }
    while let Some((index, span)) = roots.pop() {
        let start = declaration_uses
            .partition_point(|(site, _)| (site.module_idx, site.start) < (index, span.start));
        for (site, declaration) in declaration_uses[start..]
            .iter()
            .take_while(|(site, _)| site.module_idx == index && site.start <= span.end)
        {
            if site.end > span.end {
                continue;
            }
            if let Some((ordinal, index, span)) = private.get(declaration) {
                if reachable.insert(*ordinal) {
                    roots.push((*index, *span));
                }
            }
        }
    }
    reachable
}
