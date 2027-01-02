//! Source files and fault sites are present on both targets, even without DWARF.
#[cfg(feature = "llvm")]
use super::build_info::retain;
use hew_debug_abi::{
    FileRecord, SiteEntry, TableWriter, FILE_TABLE_SYMBOL, HAS_DEBUG_INFO_SYMBOL, NO_FILE,
    SITE_TABLE_SYMBOL, SYMTAB_SYMBOL,
};
use hew_mir::{physical::PhysicalDebug, PhysicalModule};
use inkwell::{
    module::{Linkage, Module},
    values::GlobalValue,
};
use std::collections::BTreeMap;

/// The table-local id of each file in the module's file table: the files in
/// span-index order, numbered from zero.
pub(super) fn table_file_ids(debug: &PhysicalDebug) -> BTreeMap<u32, u32> {
    debug
        .files
        .keys()
        .enumerate()
        .map(|(index, file)| (*file, u32::try_from(index).unwrap_or(NO_FILE)))
        .collect()
}

/// How a table is visible to the linker. An executable's tables are global so
/// the runtime's weak references bind to them. A library object (a host
/// export, an embedded Hew component) keeps its tables local: several such
/// objects can share one image, and only the executable's own tables describe
/// the process.
pub(super) fn table_linkage(physical: &PhysicalModule) -> Linkage {
    if physical.entry_callable.is_some() || !physical.test_entries.is_empty() {
        Linkage::External
    } else {
        Linkage::Internal
    }
}

/// A read-only table; `llvm.used` keeps it through optimization.
fn add_table<'ctx>(
    module: &Module<'ctx>,
    name: &str,
    bytes: &[u8],
    linkage: Linkage,
) -> GlobalValue<'ctx> {
    let ctx = module.get_context();
    let data = ctx.const_string(bytes, false);
    let global = module.add_global(data.get_type(), None, name);
    global.set_initializer(&data);
    global.set_constant(true);
    global.set_alignment(4);
    global.set_linkage(linkage);
    #[cfg(feature = "llvm")]
    retain(module, global);
    global
}

/// Emit `__hew_file_table`, `__hew_site_table` and `__hew_has_debug_info`.
/// They are pure data, present in every build.
pub(super) fn emit_source_tables(module: &Module<'_>, physical: &PhysicalModule, has_debug: bool) {
    let debug = &physical.debug;
    let records: Vec<FileRecord<'_>> = debug
        .files
        .values()
        .map(|file| FileRecord {
            name: &file.display,
            line_starts: &file.line_starts,
            md5: file.md5,
        })
        .collect();
    let linkage = table_linkage(physical);
    add_table(
        module,
        FILE_TABLE_SYMBOL,
        &TableWriter::files(&records),
        linkage,
    );
    let file_ids = table_file_ids(debug);
    let sites: Vec<SiteEntry> = debug
        .fault_sites
        .iter()
        .map(|site| SiteEntry {
            file_id: file_ids.get(&site.file).copied().unwrap_or(NO_FILE),
            byte_offset: site.offset,
            column: debug
                .files
                .get(&site.file)
                .and_then(|file| file.column(site.offset))
                .unwrap_or(0),
        })
        .collect();
    add_table(
        module,
        SITE_TABLE_SYMBOL,
        &TableWriter::sites(&sites),
        linkage,
    );
    let ctx = module.get_context();
    // The symbol table is assembled after optimization, but fault sites need
    // its address during lowering. Replace this declaration with the final
    // table once optimized callable boundaries are known.
    if !physical.target.triple.starts_with("wasm") {
        module.add_global(ctx.i8_type(), None, SYMTAB_SYMBOL);
    }
    let flag = module.add_global(ctx.i8_type(), None, HAS_DEBUG_INFO_SYMBOL);
    flag.set_initializer(&ctx.i8_type().const_int(u64::from(has_debug), false));
    flag.set_constant(true);
    flag.set_linkage(linkage);
    #[cfg(feature = "llvm")]
    retain(module, flag);
}
