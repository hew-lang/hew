//! Tables every native Hew image carries, and the gdb auto-load entry.
//!
//! The layout of `__hew_file_table`, `__hew_site_table`, `__hew_symtab` and
//! `__hew_has_debug_info` belongs to `hew-debug-abi`; this module only places
//! the bytes it writes into the object.

use std::collections::BTreeMap;
#[cfg(feature = "llvm")]
use std::path::Path;

#[cfg(feature = "llvm")]
use hew_debug_abi::SymbolRecord;
use hew_debug_abi::{
    FileRecord, SiteEntry, TableWriter, FILE_TABLE_SYMBOL, HAS_DEBUG_INFO_SYMBOL, NO_FILE,
    SITE_TABLE_SYMBOL, SYMTAB_SYMBOL,
};
#[cfg(feature = "llvm")]
use hew_mir::physical::CallableId;
use hew_mir::physical::PhysicalDebug;
use hew_mir::PhysicalModule;
#[cfg(feature = "llvm")]
use inkwell::attributes::AttributeLoc;
use inkwell::module::{Linkage, Module};
use inkwell::values::GlobalValue;
#[cfg(feature = "llvm")]
use inkwell::values::{AsValueRef, BasicValue, FunctionValue, IntValue};

#[cfg(feature = "llvm")]
use super::build_info::retain;
#[cfg(feature = "llvm")]
use super::{CodegenError, CodegenResult};

/// Function attribute naming the callable a body realizes. Coroutine
/// splitting copies it to the resume, destroy and cleanup parts, so the
/// symtab names every part after the source function.
#[cfg(feature = "llvm")]
const CALLABLE_ATTRIBUTE: &str = "hew-callable";

/// Mark `function` as the body of `callable` for the symtab.
#[cfg(feature = "llvm")]
pub(super) fn tag_callable(function: FunctionValue<'_>, callable: CallableId) {
    let ctx = function.get_type().get_context();
    function.add_attribute(
        AttributeLoc::Function,
        ctx.create_string_attribute(CALLABLE_ATTRIBUTE, &callable.0.to_string()),
    );
}

/// The callable a defined function realizes, when a Hew body tags it. A tag
/// is only ever written by [`tag_callable`], so a malformed one is a codegen
/// defect.
#[cfg(feature = "llvm")]
pub(super) fn tagged_callable(function: FunctionValue<'_>) -> Option<CallableId> {
    let attribute = function.get_string_attribute(AttributeLoc::Function, CALLABLE_ATTRIBUTE)?;
    let value = attribute.get_string_value().to_string_lossy();
    match value.parse() {
        Ok(id) => Some(CallableId(id)),
        Err(_) => unreachable!("tag_callable writes a decimal callable id, found {value:?}"),
    }
}

/// The table-local id of each file in the module's file table: the files in
/// span-index order, numbered from zero.
fn table_file_ids(debug: &PhysicalDebug) -> BTreeMap<u32, u32> {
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
fn table_linkage(physical: &PhysicalModule) -> Linkage {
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

/// Capture the optimized function layout before instrumentation adds helper
/// functions that may be deduplicated or discarded by the linker.
#[cfg(feature = "llvm")]
pub(super) fn capture_layout<'ctx>(
    module: &Module<'ctx>,
) -> CodegenResult<Vec<FunctionValue<'ctx>>> {
    let ctx = module.get_context();
    let marker = module.add_function(
        "__hew_shim_text_end",
        ctx.void_type().fn_type(&[], false),
        Some(Linkage::Internal),
    );
    let builder = ctx.create_builder();
    builder.position_at_end(ctx.append_basic_block(marker, "entry"));
    builder
        .build_return(None)
        .map_err(|error| CodegenError::Llvm(format!("symtab end marker: {error}")))?;
    let defined: Vec<_> = module
        .get_functions()
        .filter(|function| function.count_basic_blocks() > 0)
        .collect();
    // Each entry spans from one function to the next, so every definition
    // must stay in module order in one text section. Codegen moves a `cold`
    // function to `.text.unlikely`, and the optimizer infers `cold` for a
    // function whose every path calls a cold runtime export, such as a
    // handler that always panics. Drop it so the layout holds; the runtime
    // declarations keep theirs, which still place fault paths out of line.
    let cold = inkwell::attributes::Attribute::get_named_enum_kind_id("cold");
    for function in &defined {
        function.remove_enum_attribute(AttributeLoc::Function, cold);
    }
    Ok(defined)
}

/// An ELF shared object's exports can be interposed. Debug ranges must
/// always refer to the body in this image. Give those bodies private aliases
/// so a PC-relative fixup never needs a dynamic relocation against an export.
#[cfg(feature = "llvm")]
fn image_address<'ctx>(
    module: &Module<'ctx>,
    function: FunctionValue<'ctx>,
    local_aliases: bool,
) -> IntValue<'ctx> {
    use inkwell::llvm_sys::core::{
        LLVMAddAlias2, LLVMGetPointerAddressSpace, LLVMGlobalGetValueType, LLVMSetLinkage,
        LLVMTypeOf,
    };
    use inkwell::llvm_sys::LLVMLinkage;
    use inkwell::values::PointerValue;

    let address = function.as_global_value().as_pointer_value();
    let address = if local_aliases && function.get_linkage() == Linkage::External {
        let body = function.as_value_ref();
        // SAFETY: the captured definition belongs to this module. The alias
        // uses its exact type and address space and lives with the module.
        unsafe {
            let alias = LLVMAddAlias2(
                module.as_mut_ptr(),
                LLVMGlobalGetValueType(body),
                LLVMGetPointerAddressSpace(LLVMTypeOf(body)),
                body,
                c"__hew_local_body".as_ptr(),
            );
            LLVMSetLinkage(alias, LLVMLinkage::LLVMPrivateLinkage);
            PointerValue::new(alias)
        }
    } else {
        address
    };
    address.const_to_int(module.get_context().i64_type())
}

/// What the symbol table says about the program, from its physical MIR.
/// Everything after LLVM construction reads this instead of the MIR.
#[derive(Debug, Default)]
#[cfg(feature = "llvm")]
pub(super) struct SymtabFacts {
    /// See [`table_linkage`].
    executable: bool,
    /// Whether exported bodies need [`image_address`]'s private aliases.
    local_aliases: bool,
    /// The callables that source declares, with file and line where known.
    callables: BTreeMap<CallableId, (String, u32, u32)>,
}

#[cfg(feature = "llvm")]
impl SymtabFacts {
    pub(super) fn of(physical: &PhysicalModule) -> Self {
        let debug = &physical.debug;
        let file_ids = table_file_ids(debug);
        let executable = table_linkage(physical) == Linkage::External;
        let callables = debug
            .names
            .iter()
            .filter(|(_, name)| !name.artificial)
            .map(|(callable, name)| {
                let (file_id, decl_line) = debug
                    .functions
                    .get(callable)
                    .and_then(|attribution| {
                        let file = debug.files.get(&attribution.file)?;
                        Some((
                            *file_ids.get(&attribution.file)?,
                            file.line(attribution.decl),
                        ))
                    })
                    .unwrap_or((NO_FILE, 0));
                (*callable, (name.text.to_string(), file_id, decl_line))
            })
            .collect();
        Self {
            executable,
            local_aliases: !executable && is_elf(&physical.target.triple),
            callables,
        }
    }

    fn linkage(&self) -> Linkage {
        if self.executable {
            Linkage::External
        } else {
            Linkage::Internal
        }
    }
}

/// One function's extent, from its own start to the next function's.
#[cfg(feature = "llvm")]
pub(super) struct SymtabRow<'ctx> {
    pub(super) start: IntValue<'ctx>,
    pub(super) end: IntValue<'ctx>,
    pub(super) callable: Option<CallableId>,
}

/// The extents of a captured layout. Its trailing marker bounds the last one.
#[cfg(feature = "llvm")]
pub(super) fn layout_rows<'ctx>(
    module: &Module<'ctx>,
    facts: &SymtabFacts,
    defined: &[FunctionValue<'ctx>],
) -> Vec<SymtabRow<'ctx>> {
    let addresses: Vec<_> = defined
        .iter()
        .map(|function| image_address(module, *function, facts.local_aliases))
        .collect();
    defined
        .iter()
        .zip(addresses.windows(2))
        .map(|(function, bounds)| SymtabRow {
            start: bounds[0],
            end: bounds[1],
            callable: tagged_callable(*function),
        })
        .collect()
}

/// Emit `__hew_symtab`. Each row's bounds become PC-relative fixups.
#[cfg(feature = "llvm")]
pub(super) fn emit_symtab<'ctx>(
    module: &Module<'ctx>,
    facts: &SymtabFacts,
    rows: &[SymtabRow<'ctx>],
) -> CodegenResult<()> {
    let ctx = module.get_context();
    let records: Vec<_> = rows
        .iter()
        .map(|row| {
            // Generated code with no source of its own still has an entry,
            // with no name: the runtime tells it from runtime code when a turn
            // parks, and reports and debuggers skip it.
            let (name, file_id, decl_line) = row
                .callable
                .and_then(|callable| facts.callables.get(&callable))
                .map_or(("", NO_FILE, 0), |(name, file, line)| (name, *file, *line));
            SymbolRecord {
                name,
                file_id,
                decl_line,
            }
        })
        .collect();
    let (bytes, slots) = TableWriter::symtab(&records);
    let i32_type = ctx.i32_type();
    let i64_type = ctx.i64_type();
    let word_count = bytes.len() / 4;
    let array_type = i32_type
        .array_type(u32::try_from(word_count).map_err(|_| {
            CodegenError::FailClosed("symtab exceeds the 32-bit table size".into())
        })?);
    let declaration = module.get_global(SYMTAB_SYMBOL);
    if let Some(declaration) = declaration {
        declaration.set_name("__hew_symtab_pending");
    }
    let table = module.add_global(array_type, None, SYMTAB_SYMBOL);
    if let Some(declaration) = declaration {
        declaration
            .as_pointer_value()
            .replace_all_uses_with(table.as_pointer_value());
        // SAFETY: all uses have been redirected to the completed table.
        unsafe { declaration.delete() };
    }
    let base = table.as_pointer_value().const_to_int(i64_type);
    let mut words: Vec<IntValue<'_>> = bytes
        .chunks_exact(4)
        .map(|word| {
            i32_type.const_int(
                u64::from(u32::from_le_bytes([word[0], word[1], word[2], word[3]])),
                false,
            )
        })
        .collect();
    for (slot, row) in slots.iter().zip(rows) {
        words[slot.start / 4] = row.start.const_sub(base).const_truncate(i32_type);
        words[slot.end / 4] = row.end.const_sub(base).const_truncate(i32_type);
    }
    table.set_initializer(&i32_type.const_array(&words).as_basic_value_enum());
    table.set_constant(true);
    table.set_alignment(4);
    table.set_linkage(facts.linkage());
    retain(module, table);
    Ok(())
}

/// gdb's `.debug_gdb_scripts` entry kind for an inline Python script.
#[cfg(feature = "llvm")]
const GDB_SCRIPT_PYTHON_TEXT: u8 = 4;

/// The inline loader gdb runs when it opens an image built with `-g`: it
/// sources the toolchain's `hew-gdb.py` when that file exists.
#[cfg(feature = "llvm")]
fn gdb_loader_script(script_dir: &Path) -> Vec<u8> {
    let script = script_dir.join("hew-gdb.py");
    // A Python string literal: escape what would end it early.
    let mut literal = String::new();
    for ch in script.to_string_lossy().chars() {
        match ch {
            '\\' => literal.push_str("\\\\"),
            '\'' => literal.push_str("\\'"),
            '\n' | '\0' => {}
            other => literal.push(other),
        }
    }
    let mut entry = vec![GDB_SCRIPT_PYTHON_TEXT];
    entry.extend_from_slice(b"hew-gdb-loader\n");
    entry.extend_from_slice(
        format!(
            "import os\nhew_script = '{literal}'\nif os.path.exists(hew_script):\n    gdb.execute('source ' + hew_script)\n"
        )
        .as_bytes(),
    );
    entry.push(0);
    entry
}

#[cfg(feature = "llvm")]
fn is_elf(triple: &str) -> bool {
    !triple.contains("apple") && !triple.contains("windows") && !triple.starts_with("wasm")
}

/// Name the toolchain's gdb extensions in a `.debug_gdb_scripts` section so
/// gdb loads them without a manual `source`. ELF only: gdb reads this section
/// from ELF images, and other formats have their own loaders.
#[cfg(feature = "llvm")]
pub(super) fn emit_gdb_script_section(module: &Module<'_>, script_dir: &Path, triple: &str) {
    if !is_elf(triple) {
        return;
    }
    let ctx = module.get_context();
    let entry = gdb_loader_script(script_dir);
    let bytes = ctx.const_string(&entry, false);
    let global = module.add_global(bytes.get_type(), None, "__hew_gdb_script");
    global.set_initializer(&bytes);
    global.set_constant(true);
    global.set_linkage(Linkage::Internal);
    global.set_alignment(1);
    // SAFETY: the global and the static section string are live for this call.
    unsafe {
        inkwell::llvm_sys::core::LLVMSetSection(
            global.as_value_ref(),
            c".debug_gdb_scripts".as_ptr(),
        );
    }
    retain(module, global);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn gdb_loader_sources_the_script_only_when_it_exists() {
        let entry = gdb_loader_script(Path::new("/opt/hew/share/hew"));
        assert_eq!(entry[0], GDB_SCRIPT_PYTHON_TEXT);
        assert_eq!(entry.last(), Some(&0));
        let text = std::str::from_utf8(&entry[1..entry.len() - 1]).unwrap();
        assert!(text.starts_with("hew-gdb-loader\n"));
        let expected = if cfg!(windows) {
            r"hew_script = '/opt/hew/share/hew\\hew-gdb.py'"
        } else {
            "hew_script = '/opt/hew/share/hew/hew-gdb.py'"
        };
        assert!(text.contains(expected), "{text}");
        assert!(text.contains("if os.path.exists(hew_script):"));
        assert!(!text.contains('\0'));
    }

    #[test]
    fn gdb_loader_escapes_quotes_in_the_script_path() {
        let entry = gdb_loader_script(Path::new("/tmp/it's"));
        let text = std::str::from_utf8(&entry[1..entry.len() - 1]).unwrap();
        let expected = if cfg!(windows) {
            r"hew_script = '/tmp/it\'s\\hew-gdb.py'"
        } else {
            r"hew_script = '/tmp/it\'s/hew-gdb.py'"
        };
        assert!(text.contains(expected), "{text}");
    }
}
