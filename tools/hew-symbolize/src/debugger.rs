//! Inspect a native program before starting the debugger. Read section headers
//! and names without loading and indexing the runtime's entire DWARF.

use std::fs::File;
use std::path::Path;

use object::{BinaryFormat, Object, ObjectSymbol, ReadCache};
use pdb::FallibleIterator;

use crate::dwarf::{image_build_id, sidecar, Sidecar};
use crate::tables::HewTables;
use crate::BuildId;

/// Source information and a named fault breakpoint are independent. A stripped
/// program can still load the shared runtime, which exports the raise function.
#[derive(Debug)]
pub struct DebuggerInfo {
    /// The image or a matching symbol file carries source debug information.
    pub has_debug_info: bool,
    /// The debugger can look up the runtime's raise function by name.
    pub has_fault_raise: bool,
    /// The authored entry file, when available for a rebuild hint.
    pub main_source: Option<String>,
}

impl DebuggerInfo {
    /// Inspect the executable and its local symbol files. An unreadable or
    /// unrecognized image gives no evidence about what the debugger will find.
    #[must_use]
    pub fn inspect(path: &Path) -> Option<Self> {
        let cache = ReadCache::new(File::open(path).ok()?);
        let file = object::File::parse(&cache).ok()?;
        let mut has_debug_info = file.has_debug_symbols();
        let mut has_fault_raise = defines_raise(&file) || uses_shared_runtime(&file);
        if !has_debug_info {
            if let Some((debug, raise)) = sidecar_info(path, &file) {
                has_debug_info = debug;
                has_fault_raise |= raise;
            }
        }
        if !has_debug_info && file.format() == BinaryFormat::MachO {
            // ld may leave a debug map instead of gathering a dSYM. The
            // references alone outlive temporary objects removed after link.
            has_debug_info = file
                .object_map()
                .objects()
                .iter()
                .any(|object| mapped_dwarf(object.path(), object.member()).unwrap_or(false));
        }
        let main_source = if has_debug_info {
            None
        } else {
            HewTables::parse(&file).main_source().map(str::to_owned)
        };
        Some(Self {
            has_debug_info,
            has_fault_raise,
            main_source,
        })
    }
}

fn defines_raise<'data>(file: &object::File<'data, impl object::ReadRef<'data>>) -> bool {
    let name = if file.format() == BinaryFormat::MachO {
        "_hew_fault_raise"
    } else {
        "hew_fault_raise"
    };
    file.symbols()
        .chain(file.dynamic_symbols())
        .any(|symbol| symbol.is_definition() && symbol.name() == Ok(name))
        || (file.format() == BinaryFormat::Pe
            && file.exports().is_ok_and(|exports| {
                exports
                    .flatten()
                    .any(|export| export.name().name() == Some(name.as_bytes()))
            }))
}

fn uses_shared_runtime<'data>(file: &object::File<'data, impl object::ReadRef<'data>>) -> bool {
    file.import_libraries().is_ok_and(|libraries| {
        libraries.flatten().any(|library| {
            let name = library
                .name()
                .rsplit(|byte| *byte == b'/')
                .next()
                .unwrap_or_default();
            name.starts_with(b"libhew.so.")
                || (name.starts_with(b"libhew.") && name.ends_with(b".dylib"))
        })
    })
}

fn mapped_dwarf(path: &[u8], member: Option<&[u8]>) -> Option<bool> {
    let path = Path::new(std::str::from_utf8(path).ok()?);
    if !path.is_file() {
        return None;
    }
    let cache = ReadCache::new(File::open(path).ok()?);
    if let Some(name) = member {
        let archive = object::read::archive::ArchiveFile::parse(&cache).ok()?;
        let member = archive.members().flatten().find(|m| m.name() == name)?;
        return Some(
            object::File::parse(member.data(&cache).ok()?)
                .ok()?
                .has_debug_symbols(),
        );
    }
    Some(object::File::parse(&cache).ok()?.has_debug_symbols())
}

/// A stale dSYM or PDB beside a later release build must not suppress the hint.
fn sidecar_info<'data>(
    path: &Path,
    file: &object::File<'data, impl object::ReadRef<'data>>,
) -> Option<(bool, bool)> {
    let id = image_build_id(file).ok()?;
    match sidecar(path, file)? {
        Sidecar::Object { path, crc } => {
            let cache = ReadCache::new(File::open(&path).ok()?);
            let debug = object::File::parse(&cache).ok()?;
            let matches = if let Some(id) = id {
                image_build_id(&debug).ok()?? == id
            } else {
                crc? == crc32fast::hash(&std::fs::read(path).ok()?)
            };
            matches.then(|| (debug.has_debug_symbols(), defines_raise(&debug)))
        }
        Sidecar::Pdb(path) => pdb_raise(&path, &id?).map(|raise| (true, raise)),
    }
}

/// The runtime's public name survives even if its own compilation units
/// carry no line tables. Look in the PDB's public symbols, not just locals.
fn pdb_raise(path: &Path, id: &BuildId) -> Option<bool> {
    let mut pdb = pdb::PDB::open(File::open(path).ok()?).ok()?;
    let info = pdb.pdb_information().ok()?;
    let age = pdb.debug_information().ok()?.age().unwrap_or(info.age);
    if crate::dwarf::codeview_build_id(info.guid.to_bytes_le(), age) != *id {
        return None;
    }
    let symbols = pdb.global_symbols().ok()?;
    let mut iter = symbols.iter();
    while let Some(symbol) = iter.next().ok()? {
        if let Ok(pdb::SymbolData::Public(public)) = symbol.parse() {
            if public.name.as_bytes() == b"hew_fault_raise" {
                return Some(true);
            }
        }
    }
    Some(false)
}
