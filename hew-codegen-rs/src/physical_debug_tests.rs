//! Debug records written into the emitted object, and the absence of debug
//! metadata without `-g`.
//!
//! The textual IR proves what codegen requests; only the object proves what
//! LLVM's emitter wrote. The shadowed-local case is the one a flat subprogram
//! scope silently gets wrong: both bindings exist as DIEs, and a debugger reads
//! whichever it finds first.
//!
//! The object's format follows the host target. An MSVC-environment target
//! writes CodeView into `.debug$S`/`.debug$T` and no DWARF at all, so the DIE
//! assertions here run where the emitter writes DWARF and a CodeView twin
//! covers the same ground on Windows.

use std::path::Path;
use std::process::Command;

use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_types::{module_registry::ModuleRegistry, Checker};

use super::*;

const SHADOW: &str = "\
fn probe(selector: i32) -> i32 {
    let first = selector + 1;
    {
        let first = selector + 2;
        println(first);
    }
    first
}

fn main() {
    println(probe(41))
}
";

fn verified(source: &str, triple: &str) -> hew_mir::VerifiedPhysicalModule {
    let mut parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:#?}",
        parsed.errors
    );
    hew_compile::attach_prelude_std_modules(&mut parsed.program);
    let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
    let facts = checker.check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "type errors: {:#?}", facts.errors);
    let hir = lower_program_host_target(&parsed.program, &facts, &ResolutionCtx);
    assert!(
        hir.diagnostics.is_empty(),
        "HIR errors: {:#?}",
        hir.diagnostics
    );
    let semantic = hew_sir::lower_module(&hir.module, &facts).module;
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target = physical_target_for_inventory(triple, &inventory).expect("physical target");
    hew_mir::lower_physical_module(&semantic, target).expect("verified physical module")
}

/// A record payload behind a variant: the record's own members must stay named
/// beside the enum's tag. The DWARF shape is covered by `tests/debuginfo_types.rs`.
#[cfg(target_env = "msvc")]
const ENUM: &str = "\
type Payload {
    code: i64;
}

enum Status {
    Idle;
    Packet(Payload);
}

fn main() {
    let status = Status.Packet(Payload { code: 7 });
    println(1);
}
";

fn emit(dir: &Path, debug: bool) -> EmitArtefacts {
    emit_source(dir, "shadow", SHADOW, debug)
}

fn emit_source(dir: &Path, name: &str, text: &str, debug: bool) -> EmitArtefacts {
    emit_for(&native_emission_triple(), dir, name, text, debug)
}

fn emit_for(triple: &str, dir: &Path, name: &str, text: &str, debug: bool) -> EmitArtefacts {
    let source = dir.join(format!("{name}.hew"));
    std::fs::write(&source, text).expect("write fixture source");
    hew_codegen_emit(
        &verified(text, triple),
        triple,
        dir,
        debug.then_some(DebugSource {
            path: &source,
            text,
        }),
    )
}

fn hew_codegen_emit(
    verified: &hew_mir::VerifiedPhysicalModule,
    triple: &str,
    dir: &Path,
    debug_source: Option<DebugSource<'_>>,
) -> EmitArtefacts {
    emit_physical_object(
        verified,
        &PhysicalEmitOptions {
            module_name: "fixture",
            out_dir: dir,
            target_triple: Some(triple),
            opt_level: OptLevel::O0,
            emit_llvm: true,
            sanitizer: None,
            debug_source,
            link_freestanding_wasm: false,
            build_info: None,
            debug_script_dir: None,
        },
    )
    .expect("emit physical object")
}

fn llvm_tool(name: &str) -> std::path::PathBuf {
    Path::new(env!("HEW_LLVM_BINDIR")).join(name)
}

/// One DIE row of an `llvm-dwarfdump --debug-info` listing.
#[cfg(not(target_env = "msvc"))]
struct Die {
    depth: usize,
    tag: String,
    name: Option<String>,
    decl_line: Option<u32>,
}

#[cfg(not(target_env = "msvc"))]
fn dwarf_dies(object: &Path) -> Vec<Die> {
    let dwarfdump = llvm_tool("llvm-dwarfdump");
    let output = Command::new(&dwarfdump)
        .arg("--debug-info")
        .arg(object)
        .output()
        .unwrap_or_else(|error| panic!("run {}: {error}", dwarfdump.display()));
    assert!(
        output.status.success(),
        "llvm-dwarfdump failed: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let text = String::from_utf8_lossy(&output.stdout).into_owned();
    let mut dies: Vec<Die> = Vec::new();
    for line in text.lines() {
        // A DIE row is `0x00000000:   DW_TAG_...`; its indentation is its depth.
        if let Some(rest) = line
            .strip_prefix("0x")
            .and_then(|rest| rest.split_once(": "))
        {
            let body = rest.1;
            let depth = body.len() - body.trim_start().len();
            let tag = body.trim().to_owned();
            if tag.starts_with("DW_TAG_") {
                dies.push(Die {
                    depth,
                    tag,
                    name: None,
                    decl_line: None,
                });
            }
            continue;
        }
        let Some(die) = dies.last_mut() else { continue };
        let trimmed = line.trim();
        if let Some(value) = trimmed.strip_prefix("DW_AT_name\t(\"") {
            die.name = value.strip_suffix("\")").map(ToOwned::to_owned);
        } else if let Some(value) = trimmed.strip_prefix("DW_AT_decl_line\t(") {
            die.decl_line = value.strip_suffix(')').and_then(|line| line.parse().ok());
        }
    }
    dies
}

/// The two shadowed `first` bindings must be distinct DIEs in nested lexical
/// blocks, so a debugger at a PC inside the inner block resolves the inner
/// binding and one outside it resolves the outer.
#[test]
#[cfg(not(target_env = "msvc"))]
fn shadowed_locals_emit_nested_lexical_block_dies() {
    let dir = tempfile::tempdir().expect("temp dir");
    let artefacts = emit(dir.path(), true);
    let object = artefacts.native_obj_path.expect("native object");
    let dies = dwarf_dies(&object);

    let parent_tag = |child: &Die| {
        dies.iter()
            .take_while(|die| !std::ptr::eq(*die, child))
            .filter(|die| die.depth + 2 == child.depth)
            .last()
            .map(|die| die.tag.clone())
    };
    let mut checked = 0;
    for (index, subprogram) in dies.iter().enumerate() {
        if subprogram.tag != "DW_TAG_subprogram" {
            continue;
        }
        let shadowed: Vec<_> = dies[index + 1..]
            .iter()
            .take_while(|die| die.depth > subprogram.depth)
            .filter(|die| die.tag == "DW_TAG_variable" && die.name.as_deref() == Some("first"))
            .collect();
        if shadowed.is_empty() {
            continue;
        }
        assert_eq!(
            shadowed.len(),
            2,
            "both bindings survive in each coroutine part"
        );
        let outer = shadowed[0];
        let inner = shadowed[1];
        assert_eq!(outer.decl_line, Some(2));
        assert_eq!(inner.decl_line, Some(4));
        assert!(
            inner.depth > outer.depth,
            "inner binding has a deeper scope"
        );
        for binding in shadowed {
            assert_eq!(parent_tag(binding).as_deref(), Some("DW_TAG_lexical_block"));
        }
        checked += 1;
    }
    assert!(
        checked > 0,
        "source bindings must survive coroutine splitting"
    );
}

/// Negative control: a build without `-g` carries no debug metadata at all.
#[test]
fn a_build_without_debug_emits_no_debug_metadata() {
    let dir = tempfile::tempdir().expect("temp dir");
    let artefacts = emit(dir.path(), false);
    let ir = std::fs::read_to_string(artefacts.ll_path.expect("textual IR")).expect("read IR");
    assert!(
        !ir.contains("DICompileUnit"),
        "a build without -g must not create a compile unit"
    );
    assert!(
        !ir.contains("#dbg_") && !ir.contains("llvm.dbg."),
        "a build without -g must not record any variable location"
    );

    let debug = tempfile::tempdir().expect("temp dir");
    let with_debug = std::fs::read_to_string(emit(debug.path(), true).ll_path.expect("textual IR"))
        .expect("read IR");
    assert!(
        with_debug.contains("DICompileUnit")
            && (with_debug.contains("#dbg_value") || with_debug.contains("#dbg_declare")),
        "the same build with -g must carry a compile unit and tracked local values"
    );
}

const FIELDS: &str = "\
actor Counter {
    var total: i64 = 0;

    receive fn add(amount: i64) -> i64 {
        total = total + amount;
        total
    }
}

fn main() {
    let counter = spawn Counter;
    let _ = counter.add(3);
}
";

/// Windows debuggers don't know LLVM's record for a value behind an address in
/// a slot, and name a function without symbols after its neighbour.
#[test]
fn a_windows_object_describes_fields_and_dispatch_in_known_records() {
    let dir = tempfile::tempdir().expect("temp dir");
    let object = emit_for("x86_64-pc-windows-msvc", dir.path(), "fields", FIELDS, true)
        .native_obj_path
        .expect("object");
    let output = Command::new(llvm_tool("llvm-readobj"))
        .arg("--codeview")
        .arg(&object)
        .output()
        .expect("run llvm-readobj");
    let records = String::from_utf8_lossy(&output.stdout);
    assert!(output.status.success(), "{records}");
    assert!(!records.contains("REL_INDIR"), "{records}");
    for local in ["total", "counter"] {
        let (before, _) = records
            .split_once(&format!("VarName: {local}\n"))
            .unwrap_or_else(|| panic!("no `{local}` in:\n{records}"));
        let (_, described) = before.rsplit_once("Type: ").expect("the local's type");
        assert!(
            described.lines().next().is_some_and(|ty| ty.contains('&')),
            "`{local}` is a reference:\n{described}"
        );
    }
    assert!(
        records.contains("DisplayName: __hew_actor_0_dispatch"),
        "{records}"
    );
}

const WAITED: &str = "\
actor Counter {
    var total: i64 = 0;

    receive fn add(amount: i64) -> i64 {
        total = total + amount;
        total
    }
}

fn main() {
    let first = spawn Counter;
    let second = first.add(3).expect(\"add\");
    let third = first.add(4).expect(\"add\");
    println(second + third);
}
";

/// `CodeView` can't mark the stores that place a local as belonging to no line,
/// so a breakpoint on the next line must still come after them.
#[test]
fn a_windows_local_is_described_from_the_first_address_of_the_next_line() {
    const RESUMED: &str = "__hew_main_body$resume.resume";

    fn after<'a>(text: &'a str, mark: &str) -> &'a str {
        text.split_once(mark)
            .unwrap_or_else(|| panic!("no `{mark}` in:\n{text}"))
            .1
    }
    fn hex(text: &str) -> u64 {
        let digits = after(text, "0x");
        let end = digits
            .find(|c: char| !c.is_ascii_hexdigit())
            .unwrap_or(digits.len());
        u64::from_str_radix(&digits[..end], 16).expect("a hexadecimal number")
    }

    let dir = tempfile::tempdir().expect("temp dir");
    let object = emit_for("x86_64-pc-windows-msvc", dir.path(), "waited", WAITED, true)
        .native_obj_path
        .expect("object");
    let read = |section: &str| {
        let output = Command::new(llvm_tool("llvm-readobj"))
            .arg(section)
            .arg(&object)
            .output()
            .expect("run llvm-readobj");
        assert!(output.status.success());
        String::from_utf8_lossy(&output.stdout).into_owned()
    };
    let symbols = read("--symbols");
    let start: u64 = after(after(&symbols, &format!("Name: {RESUMED}\n")), "Value: ")
        .lines()
        .next()
        .and_then(|value| value.trim().parse().ok())
        .expect("the function's address");

    let records = read("--codeview");
    let lines = after(
        after(&records, "FunctionLineTable ["),
        &format!("LinkageName: {RESUMED}\n"),
    );
    let lines = lines.split("LinkageName: ").next().expect("one function");
    let first_address = |line: usize| {
        lines
            .split("+0x")
            .filter(|row| row.contains(&format!("LineNumberStart: {line}\n")))
            .map(|row| start + hex(&format!("0x{row}")))
            .min()
            .unwrap_or_else(|| panic!("no line {line} in:\n{lines}"))
    };

    let locals = after(&records, &format!("LinkageName: {RESUMED}\n"));
    let locals = locals.split("ProcEnd").next().expect("one function");
    for (local, next_line) in [("first", 12), ("second", 13), ("third", 14)] {
        let address = first_address(next_line);
        let described = after(locals, &format!("VarName: {local}\n"))
            .split("VarName: ")
            .next()
            .expect("one local");
        let covered = described.split("OffsetStart: ").skip(1).any(|range| {
            let from = hex(range);
            (from..from + hex(after(range, "Range: "))).contains(&address)
        });
        assert!(
            covered,
            "`{local}` has no value at {address:#x}, where line {next_line} starts:\n{described}"
        );
    }
}

/// The CodeView twins of the DIE assertions above.
///
/// An MSVC-environment object carries `.debug$S` symbols and `.debug$T` types
/// and no DWARF, so the same claims are read with `llvm-pdbutil` instead. Each
/// pair is gated so exactly one side runs on a given host and neither platform
/// is left with a test that passes without asserting.
#[cfg(target_env = "msvc")]
mod codeview {
    use super::*;

    /// `llvm-pdbutil dump -<section>` over an object, as text.
    fn pdb_dump(object: &Path, section: &str) -> String {
        let pdbutil = llvm_tool("llvm-pdbutil");
        let output = Command::new(&pdbutil)
            .arg("dump")
            .arg(format!("-{section}"))
            .arg(object)
            .output()
            .unwrap_or_else(|error| panic!("run {}: {error}", pdbutil.display()));
        assert!(
            output.status.success(),
            "llvm-pdbutil failed: {}",
            String::from_utf8_lossy(&output.stderr)
        );
        String::from_utf8_lossy(&output.stdout).into_owned()
    }

    /// A procedure record: `S_GPROC32_ID` for an external body,
    /// `S_LPROC32_ID` for one with internal linkage.
    fn is_procedure(record: &str) -> bool {
        record.contains("S_GPROC32_ID") || record.contains("S_LPROC32_ID")
    }

    /// The nesting claim the DWARF twin makes about lexical blocks: both
    /// shadowed bindings survive as their own `S_LOCAL`, the inner one inside a
    /// block that the outer one is not in.
    ///
    /// CodeView gives a block one address range. The shared fault-exit path is
    /// laid out inside the body, so the body's lexical block has two ranges
    /// (the DWARF twin keeps both) and LLVM's CodeView emitter folds it into the
    /// procedure, keeping its locals there. The nesting a debugger needs to
    /// resolve the shadowing survives either layout.
    #[test]
    fn shadowed_locals_emit_nested_codeview_block_scopes() {
        let dir = tempfile::tempdir().expect("temp dir");
        let artefacts = emit(dir.path(), true);
        let object = artefacts.native_obj_path.expect("native object");
        let symbols = pdb_dump(&object, "symbols");

        let records: Vec<&str> = symbols
            .lines()
            .filter_map(|line| line.split_once('|').map(|(_, record)| record.trim()))
            .collect();
        let probe = records
            .iter()
            .position(|record| is_procedure(record) && record.contains("`probe`"))
            .unwrap_or_else(|| {
                panic!("the probe body is described by its source name:\n{symbols}")
            });
        let body: Vec<&&str> = records[probe..]
            .iter()
            .take_while(|record| !is_procedure(record) || records[probe] == **record)
            .collect();

        let locals: Vec<usize> = body
            .iter()
            .enumerate()
            .filter(|(_, record)| record.contains("S_LOCAL") && record.contains("`first`"))
            .map(|(index, _)| index)
            .collect();
        assert_eq!(
            locals.len(),
            2,
            "both shadowed bindings must survive as their own local:\n{symbols}"
        );
        let (outer, inner) = (locals[0], locals[1]);
        // The innermost scope around the inner binding: the last block opened
        // before it, closed by the first unmatched `S_END` after it.
        let block = body[..inner]
            .iter()
            .rposition(|record| record.contains("S_BLOCK32"))
            .unwrap_or_else(|| panic!("the inner binding must sit in a block:\n{symbols}"));
        let mut depth = 0_usize;
        let end = body[block + 1..]
            .iter()
            .position(|record| {
                if record.contains("S_BLOCK32") {
                    depth += 1;
                } else if record.starts_with("S_END") {
                    if depth == 0 {
                        return true;
                    }
                    depth -= 1;
                }
                false
            })
            .map(|offset| block + 1 + offset)
            .unwrap_or_else(|| panic!("the inner binding's block must close:\n{symbols}"));
        assert!(
            outer < block && block < inner && inner < end,
            "the inner binding must sit in a block that the outer one is not in:\n{symbols}"
        );
    }

    /// The enum is the same tagged struct CodeView consumers read on every
    /// platform: a complete `LF_STRUCTURE` named for the source type whose
    /// field list holds `tag` (an `LF_ENUM` of the variant names) and
    /// `payload` (an `LF_UNION` with one arm per variant).
    #[test]
    fn an_enum_emits_a_complete_codeview_tagged_structure() {
        let dir = tempfile::tempdir().expect("temp dir");
        let artefacts = emit_source(dir.path(), "enum", ENUM, true);
        let object = artefacts.native_obj_path.expect("native object");
        let types = pdb_dump(&object, "types");

        // A record is its `0x....` header line plus the indented lines under
        // it, so the type index of the next record ends this one.
        let records: Vec<String> = types
            .split("\n0x")
            .map(|record| record.trim_end().to_owned())
            .collect();
        let complete = records
            .iter()
            .find(|record| {
                record.contains("LF_STRUCTURE")
                    && record.contains("`Status`")
                    && !record.contains("forward ref")
            })
            .unwrap_or_else(|| panic!("the enum needs a complete record:\n{types}"));
        assert!(
            complete.contains("sizeof 16"),
            "the enum record must be sized to the whole carrier:\n{complete}"
        );
        let field_list = complete
            .lines()
            .find_map(|line| line.split("field list: ").nth(1))
            .and_then(|rest| rest.split_whitespace().next())
            .expect("the complete record names its field list");
        let fields = records
            .iter()
            .find(|record| record.starts_with(field_list.trim_start_matches("0x")))
            .unwrap_or_else(|| panic!("field list {field_list} is in the dump:\n{types}"));
        for member in ["`tag`", "`payload`"] {
            assert!(
                fields.contains("LF_MEMBER") && fields.contains(member),
                "the carrier names its {member} member:\n{fields}"
            );
        }
        assert!(
            records
                .iter()
                .any(|record| record.contains("LF_ENUM") && record.contains("`Status.Tag`")),
            "the tag is an enumeration of the variant names:\n{types}"
        );
        assert!(
            records.iter().any(|record| record.contains("LF_UNION")
                && record.contains("`Status.Payload`")
                && !record.contains("forward ref")),
            "the payload is a union of the variants:\n{types}"
        );
    }

    /// Negative control: a build without `-g` writes no CodeView at all.
    #[test]
    fn a_build_without_debug_emits_no_codeview() {
        let dir = tempfile::tempdir().expect("temp dir");
        let artefacts = emit(dir.path(), false);
        let object = artefacts.native_obj_path.expect("native object");
        let types = pdb_dump(&object, "types");
        assert!(
            !types.contains("LF_FUNC_ID"),
            "a build without -g must not describe any type:\n{types}"
        );
    }
}
