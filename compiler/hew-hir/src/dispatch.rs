//! Project checked callable identities onto their emitted symbols.

use rustc_hash::FxHashMap as HashMap;

use crate::node::HirItem;
use hew_types::DefId;

/// Build the exact declaration-ID → emitted-symbol projection for every impl
/// method in a HIR module.  This is a linker-layout projection only: the
/// checker owns the `DefId`, and MIR uses this table to avoid reverse-parsing a
/// `Type::method` presentation string when lowering `CallTarget::ImplMethod`.
#[must_use]
pub fn build_direct_call_symbol_index(items: &[HirItem]) -> HashMap<DefId, String> {
    let mut index = HashMap::default();
    for item in items {
        match item {
            HirItem::Function(function) => {
                index.insert(function.declaration, function.name.clone());
            }
            HirItem::ExternFn(extern_fn) => {
                index.insert(extern_fn.declaration, extern_fn.name.clone());
            }
            _ => {}
        }
    }
    index
}
