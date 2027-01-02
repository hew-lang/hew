//! DWARF/CodeView metadata for `hew build -g`.
//!
//! Every name, span and lexical scope here is a physical MIR fact projected
//! from SIR ([`hew_mir::physical::PhysicalDebug`]). This module decides only
//! how those facts are spelled as LLVM debug metadata.

#[path = "physical_debug/types.rs"]
mod types;

use super::{CodegenError, CodegenResult, LlvmResultExt, StorageId};
use rustc_hash::FxHashMap as HashMap;
use std::cell::{Cell, RefCell};
use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;
use std::rc::Rc;

use hew_mir::physical::debug_names::DisplayName;
use hew_mir::physical::CallableId;
use hew_mir::physical::SemDebugScope;
use hew_mir::physical::{
    PhysicalCallable, PhysicalDebug, PhysicalDebugChange, PhysicalDebugField,
    PhysicalDebugFunction, PhysicalDebugLocal, PhysicalDebugSite, PhysicalDebugVariant,
    PhysicalTarget, StorageOrigin, TargetScalars,
};
use hew_mir::{PhysicalFunction, PhysicalLayout};
use hew_types::ResolvedTy;
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::debug_info::{
    AsDIScope, DICompileUnit, DIFile, DIFlags, DIFlagsConstants, DILexicalBlock, DILocalVariable,
    DILocation, DIScope, DISubprogram, DIType, DWARFEmissionKind, DWARFSourceLanguage,
    DebugInfoBuilder,
};
use inkwell::module::{FlagBehavior, Module};
use inkwell::values::{AsValueRef, FunctionValue, PointerValue};

/// The source text a `-g` build attributes its metadata to.
#[derive(Debug, Clone, Copy)]
pub struct DebugSource<'a> {
    /// The source path as it should appear in debug information, after any
    /// caller-selected path remapping.
    pub path: &'a Path,
    pub text: &'a str,
}

/// Byte offset → one-based line and column.
struct LineIndex {
    starts: Vec<usize>,
    len: usize,
}

impl LineIndex {
    fn new(text: &str) -> Self {
        let mut starts = vec![0usize];
        starts.extend(
            text.char_indices()
                .filter(|(_, ch)| *ch == '\n')
                .map(|(offset, _)| offset + 1),
        );
        Self {
            starts,
            len: text.len(),
        }
    }

    fn contains(&self, offset: u32) -> bool {
        (offset as usize) < self.len
    }

    /// One-based line of `offset`, or 0 when it falls outside the source.
    fn line(&self, offset: u32) -> u32 {
        if !self.contains(offset) {
            return 0;
        }
        let index = self
            .starts
            .partition_point(|start| *start <= offset as usize);
        u32::try_from(index).unwrap_or(u32::MAX)
    }

    fn column(&self, offset: u32) -> u32 {
        let line = self.line(offset);
        if line == 0 {
            return 0;
        }
        let start = self.starts[line as usize - 1];
        u32::try_from(offset as usize - start + 1).unwrap_or(u32::MAX)
    }
}

/// Per-module debug metadata state.
pub(super) struct DebugEmitter<'ctx> {
    builder: DebugInfoBuilder<'ctx>,
    file: DIFile<'ctx>,
    files: BTreeMap<u32, (DIFile<'ctx>, Rc<LineIndex>)>,
    scopes: HashMap<u32, SemDebugScope>,
    /// Source field names of each concrete record, in declaration order.
    records: HashMap<ResolvedTy, Vec<PhysicalDebugField>>,
    /// Source variant names of each concrete enum, in tag order.
    enums: HashMap<ResolvedTy, Vec<PhysicalDebugVariant>>,
    /// The description of each storage type, built once per type.
    types: RefCell<BTreeMap<ResolvedTy, DIType<'ctx>>>,
    /// Composites created so far, numbering their unique identifiers.
    composites: Cell<u64>,
    /// Display name of every callable, from the display-name authority.
    names: BTreeMap<CallableId, DisplayName>,
    /// The module is compiled with optimization, so locations may be partial.
    optimized: bool,
    codeview: bool,
    target_scalars: TargetScalars,
    _unit: DICompileUnit<'ctx>,
}

/// One body's subprogram and its lexical block tree.
pub(super) struct FunctionDebug<'ctx> {
    subprogram: DISubprogram<'ctx>,
    file: DIFile<'ctx>,
    lines: Option<Rc<LineIndex>>,
    blocks: HashMap<u32, DILexicalBlock<'ctx>>,
    /// Locals of the body, which a debugger sees only while their slot
    /// holds a value; see [`DebugEmitter::locate_locals`].
    locals: RefCell<BTreeMap<StorageId, Vec<LocalSlot<'ctx>>>>,
    /// The storage that holds a value at the point being emitted.
    held: RefCell<BTreeSet<StorageId>>,
}

/// A source local whose location is a value range over its slot.
struct LocalSlot<'ctx> {
    variable: DILocalVariable<'ctx>,
    location: DILocation<'ctx>,
    slot: PointerValue<'ctx>,
    /// `slot` holds the address of the value instead of the value.
    homed: bool,
    /// The position of a parameter, counted from 1.
    parameter: Option<u32>,
    /// The slot is the variable's own place, where assignments go, not a
    /// value on its way there.
    place: bool,
}

impl<'ctx> DebugEmitter<'ctx> {
    /// Create the compile unit and the module flags the backend needs.
    ///
    /// The unit names the source by its file name in its canonical absolute
    /// directory, so a debugger started anywhere finds the text, and records
    /// the text's MD5 so it can tell a stale copy from the one compiled.
    pub(super) fn new(
        ctx: &'ctx Context,
        llvm: &Module<'ctx>,
        triple: &str,
        source: DebugSource<'_>,
        debug: &PhysicalDebug,
        optimized: bool,
    ) -> Self {
        let file_name = source.path.file_name().map_or_else(
            || "module.hew".to_owned(),
            |name| name.to_string_lossy().into_owned(),
        );
        let directory = source_directory(source.path);
        let (builder, unit) = llvm.create_debug_info_builder(
            // Every type is complete when it is created; nothing is left for
            // `finalize` to resolve.
            /* allow_unresolved */
            false,
            // Hew has no registered DWARF language code. Every type here is a
            // C shape (typedefs, tagged structs, unions, enumerations), so a C
            // unit gives gdb, lldb and the Windows debuggers their full C
            // expression evaluator and renders those shapes without a plugin.
            DWARFSourceLanguage::C11,
            &file_name,
            &directory,
            concat!("hew ", env!("CARGO_PKG_VERSION")),
            optimized,
            /* compiler flags */ "",
            /* runtime_ver */ 0,
            /* split_name */ "",
            DWARFEmissionKind::Full,
            /* dwo_id */ 0,
            /* split_debug_inlining */ false,
            /* debug_info_for_profiling */ false,
            /* sysroot */ "",
            /* sdk */ "",
        );
        // The verifier strips all debug info when this flag does not equal the
        // linked LLVM headers' `DEBUG_METADATA_VERSION`.
        llvm.add_basic_value_flag(
            "Debug Info Version",
            FlagBehavior::Warning,
            ctx.i32_type()
                .const_int(u64::from(debug_metadata_version()), false),
        );
        // MSVC-environment targets need this flag for the backend to write
        // CodeView records (`.debug$S`/`.debug$T`) that the linker turns into a
        // PDB. Every other target writes DWARF 5, whose line table carries the
        // source checksum and column.
        let codeview = triple.contains("windows-msvc") || triple.ends_with("-msvc");
        let (format, version) = if codeview {
            ("CodeView", 1)
        } else {
            ("Dwarf Version", 5)
        };
        llvm.add_basic_value_flag(
            format,
            FlagBehavior::Warning,
            ctx.i32_type().const_int(version, false),
        );
        let file = checksummed_file(&builder, unit, &file_name, &directory, source.text);
        let mut files = BTreeMap::new();
        files.insert(
            hew_mir::physical::ROOT_FILE,
            (file, Rc::new(LineIndex::new(source.text))),
        );
        for (&id, source_file) in &debug.files {
            if id == hew_mir::physical::ROOT_FILE {
                continue;
            }
            let path = &source_file.debug_path;
            let name = path.file_name().map_or_else(
                || "module.hew".to_owned(),
                |name| name.to_string_lossy().into_owned(),
            );
            let directory = source_directory(path);
            let imported = imported_checksummed_file(&builder, &name, &directory, &source_file.md5);
            let Some(imported) = imported else { continue };
            files.insert(
                id,
                (
                    imported,
                    Rc::new(LineIndex {
                        starts: source_file
                            .line_starts
                            .iter()
                            .map(|&offset| offset as usize)
                            .collect(),
                        len: source_file.byte_len as usize,
                    }),
                ),
            );
        }
        Self {
            builder,
            file,
            files,
            scopes: debug
                .scopes
                .iter()
                .map(|scope| (scope.id, *scope))
                .collect(),
            records: debug.records.clone().into_iter().collect(),
            enums: debug.enums.clone().into_iter().collect(),
            types: RefCell::new(BTreeMap::new()),
            composites: Cell::new(0),
            names: debug.names.clone(),
            optimized,
            codeview,
            target_scalars: super::target_scalars_from_data(
                ctx,
                &super::runtime_abi::module_target_data(llvm),
                triple,
            )
            .expect("debug info uses the verified emission target"),
            _unit: unit,
        }
    }

    /// Resolve forward references. Must run before module verification.
    pub(super) fn finalize(&self) {
        self.builder.finalize();
    }

    /// Create the subprogram for one body and its lexical block tree.
    ///
    /// The subprogram carries the callable's display name and no linkage
    /// name: lldb indexes a subprogram that has one by that name alone, and a
    /// Hew symbol does not demangle to the name a person types. The
    /// subroutine type lists the source parameters and result, so a debugger
    /// can print a call's arguments.
    pub(super) fn function(
        &self,
        value: FunctionValue<'ctx>,
        callable: &PhysicalCallable,
        attribution: &PhysicalDebugFunction,
        target: &PhysicalTarget,
    ) -> FunctionDebug<'ctx> {
        let display = self.names.get(&callable.id);
        let artificial = display.is_none_or(|name| name.artificial);
        let source = self.files.get(&attribution.file);
        let file = source.map_or(self.file, |(file, _)| *file);
        let line = if artificial {
            0
        } else {
            source.map_or(0, |(_, lines)| lines.line(attribution.decl))
        };
        let params: Vec<DIType<'ctx>> = callable
            .params
            .iter()
            .filter_map(|param| {
                let layout = target.layout(&param.ty)?;
                self.resolve_type(&param.ty, layout, target)
            })
            .collect();
        // No result type: a Hew body returns its fault status in the return
        // register and its value through an out pointer, so a declared result
        // would make `finish` print the status as the value.
        let subroutine =
            self.builder
                .create_subroutine_type(file, None, &params, DIFlags::PROTOTYPED);
        let flags = if artificial {
            DIFlags::PROTOTYPED | DIFlags::ARTIFICIAL
        } else {
            DIFlags::PROTOTYPED
        };
        let subprogram = self.builder.create_function(
            file.as_debug_info_scope(),
            display.map_or(callable.symbol.as_str(), |name| name.text.as_str()),
            Some(""),
            file,
            line,
            subroutine,
            /* is_local_to_unit */ false,
            /* is_definition */ true,
            // The declaration line is the scope line, so the function's first
            // row is its declaration, as in a compiled C function, and the
            // argument spills sit on it. gdb, which analyzes the frame setup
            // itself for a producer it does not know, then skips to the next
            // line row and stops with the parameters stored. LLVM ends the
            // prologue on the first spill, so lldb stops there too.
            line,
            flags,
            self.optimized,
        );
        value.set_subprogram(subprogram);
        let mut function = FunctionDebug {
            subprogram,
            file,
            lines: source.map(|(_, lines)| lines.clone()),
            blocks: HashMap::default(),
            locals: RefCell::new(BTreeMap::new()),
            held: RefCell::new(BTreeSet::new()),
        };
        self.build_lexical_blocks(&mut function, attribution);
        function
    }

    /// Describe a compiler-generated function with no source of its own.
    ///
    /// The subprogram is artificial and every instruction sits on line 0, so a
    /// debugger steps through it without stopping and never resolves a source
    /// name to it. `name` is a spelling from the display-name authority.
    pub(super) fn shim(&self, ctx: &'ctx Context, value: FunctionValue<'ctx>, name: &str) {
        let subroutine =
            self.builder
                .create_subroutine_type(self.file, None, &[], DIFlags::PROTOTYPED);
        let subprogram = self.builder.create_function(
            self.file.as_debug_info_scope(),
            name,
            Some(""),
            self.file,
            0,
            subroutine,
            /* is_local_to_unit */ false,
            /* is_definition */ true,
            0,
            DIFlags::PROTOTYPED | DIFlags::ARTIFICIAL,
            self.optimized,
        );
        value.set_subprogram(subprogram);
        let location =
            self.builder
                .create_debug_location(ctx, 0, 0, subprogram.as_debug_info_scope(), None);
        for block in value.get_basic_blocks() {
            relocate(block, location);
        }
    }

    /// Materialize the ancestry of each referenced scope under this subprogram.
    /// A pattern and its body can have disjoint spans, and desugared arms
    /// can share a span even though they run on different paths.
    fn build_lexical_blocks(
        &self,
        function: &mut FunctionDebug<'ctx>,
        attribution: &PhysicalDebugFunction,
    ) {
        let sites = attribution.sites.values().filter_map(|site| site.scope);
        let locals = attribution
            .locals
            .values()
            .flatten()
            .filter_map(|local| local.scope);
        let mut path = Vec::new();
        for id in sites.chain(locals) {
            let mut next = Some(id);
            while let Some(scope) = next.and_then(|id| self.scopes.get(&id)) {
                if scope.file != attribution.file || function.blocks.contains_key(&scope.id) {
                    break;
                }
                path.push(scope);
                next = scope.parent;
            }
            while let Some(scope) = path.pop() {
                let block = self.builder.create_lexical_block(
                    function.scope_for(scope.parent),
                    function.file,
                    function.line(scope.start),
                    function.column(scope.start),
                );
                function.blocks.insert(scope.id, block);
            }
        }
    }

    pub(super) fn location(
        &self,
        ctx: &'ctx Context,
        function: &FunctionDebug<'ctx>,
        site: PhysicalDebugSite,
    ) -> DILocation<'ctx> {
        self.builder.create_debug_location(
            ctx,
            function.line(site.offset),
            function.column(site.offset),
            function.scope_for(site.scope),
            None,
        )
    }

    /// Whether the module's debug information becomes a Windows PDB.
    pub(super) fn codeview(&self) -> bool {
        self.codeview
    }

    /// Whether the unit describes optimized code.
    pub(super) fn optimized(&self) -> bool {
        self.optimized
    }

    /// A debug location at an exact scope and line.
    fn location_in(&self, ctx: &'ctx Context, scope: DIScope<'ctx>, line: u32) -> DILocation<'ctx> {
        self.builder
            .create_debug_location(ctx, line, 0, scope, None)
    }

    /// Line 0 in the body's own scope: code no source line owns.
    ///
    /// The prologue (frame setup, parameter spills, storage zeroing), cleanup,
    /// and fault exits carry it. A debugger then places `prologue_end` on the
    /// first body statement, after every parameter is stored, and never
    /// attributes compiler-generated code to a source line, so a line keeps
    /// one statement address and `next` stops on it once.
    pub(super) fn unattributed_location(
        &self,
        ctx: &'ctx Context,
        function: &FunctionDebug<'ctx>,
    ) -> DILocation<'ctx> {
        self.builder.create_debug_location(
            ctx,
            0,
            0,
            function.subprogram.as_debug_info_scope(),
            None,
        )
    }

    /// Create the variable DIE for one named local slot.
    ///
    /// Returns `None` when the storage's type has no describable shape; a
    /// missing DIE is honest, a guessed one is not.
    pub(super) fn local_variable(
        &self,
        function: &FunctionDebug<'ctx>,
        local: &PhysicalDebugLocal,
        ty: &ResolvedTy,
        layout: &PhysicalLayout,
        target: &PhysicalTarget,
    ) -> Option<(DILocalVariable<'ctx>, DIScope<'ctx>, u32)> {
        let PhysicalDebugLocal {
            name,
            decl,
            scope,
            parameter,
        } = local;
        let (decl, parameter) = (*decl, *parameter);
        let di_type = self.resolve_type(ty, layout, target)?;
        if let Some(index) = parameter {
            let line = function.line(decl);
            let scope = function.subprogram.as_debug_info_scope();
            let variable = self.builder.create_parameter_variable(
                scope,
                name,
                index,
                function.file,
                line,
                di_type,
                /* always_preserve */ true,
                DIFlags::ZERO,
            );
            return Some((variable, scope, line));
        }
        let scope = function.scope_for(*scope);
        let line = function.line(decl);
        let variable = self.builder.create_auto_variable(
            scope,
            name,
            function.file,
            line,
            di_type,
            /* always_preserve */ true,
            DIFlags::ZERO,
            /* align_in_bits */ 0,
        );
        Some((variable, scope, line))
    }

    /// Say which locals hold a value from the start of a block: every named
    /// local whose storage is in `held`, and no other.
    pub(super) fn restate_locals(
        &self,
        ctx: &'ctx Context,
        function: &FunctionDebug<'ctx>,
        held: &[StorageId],
        block: inkwell::basic_block::BasicBlock<'ctx>,
    ) {
        *function.held.borrow_mut() = held.iter().copied().collect();
        self.locate_locals(ctx, function, function.locals.borrow().keys(), block);
    }

    /// Say which locals gain or lose their value from here.
    pub(super) fn change_locals(
        &self,
        ctx: &'ctx Context,
        function: &FunctionDebug<'ctx>,
        change: &PhysicalDebugChange,
        block: inkwell::basic_block::BasicBlock<'ctx>,
    ) {
        {
            let mut held = function.held.borrow_mut();
            for id in &change.ended {
                held.remove(id);
            }
            held.extend(&change.bound);
        }
        self.locate_locals(
            ctx,
            function,
            change.ended.iter().chain(&change.bound),
            block,
        );
    }

    /// Record where the variables that `storage` realizes are now.
    ///
    /// One variable can have several storages, such as the element a loop
    /// receives and the place the body reads it from, so its location is one
    /// that still holds the value. The record names the slot, not a copy, so
    /// the slot stays the one home of the value. A variable no storage holds
    /// reads as unavailable instead of whatever its slot last held.
    fn locate_locals<'a>(
        &self,
        ctx: &'ctx Context,
        function: &FunctionDebug<'ctx>,
        storage: impl Iterator<Item = &'a StorageId>,
        block: inkwell::basic_block::BasicBlock<'ctx>,
    ) {
        let locals = function.locals.borrow();
        let held = function.held.borrow();
        let mut located = Vec::new();
        for local in storage.filter_map(|id| locals.get(id)).flatten() {
            let variable = local.variable.as_mut_ptr();
            if located.contains(&variable) {
                continue;
            }
            located.push(variable);
            let holder = locals
                .iter()
                .filter(|(id, _)| held.contains(id))
                .flat_map(|(id, slots)| slots.iter().map(move |slot| (id, slot)))
                .filter(|(_, other)| other.variable.as_mut_ptr() == variable)
                .max_by_key(|(id, other)| (other.place, **id));
            if let Some((_, holder)) = holder {
                let mut path = vec![DW_OP_DEREF];
                if holder.homed {
                    path.push(DW_OP_DEREF);
                }
                self.value_record(holder.slot.into(), holder, block, path);
            } else {
                self.value_record(ctx.i8_type().get_undef().into(), local, block, vec![]);
            }
        }
    }

    /// Describe parameter `index`, counted from 1, by its incoming argument from the first
    /// instruction of the body. Until the record that names its slot, after
    /// the store (and, in a coroutine ramp, after the frame is allocated),
    /// the argument itself is the only place the value is.
    pub(super) fn bind_argument(
        &self,
        function: &FunctionDebug<'ctx>,
        index: u32,
        argument: inkwell::values::BasicValueEnum<'ctx>,
        indirect: bool,
        block: inkwell::basic_block::BasicBlock<'ctx>,
    ) {
        use inkwell::llvm_sys::debuginfo::{
            LLVMDIBuilderInsertDbgValueRecordAtEnd, LLVMDIBuilderInsertDbgValueRecordBefore,
        };
        let locals = function.locals.borrow();
        let Some(local) = locals
            .values()
            .flatten()
            .find(|local| local.parameter == Some(index))
        else {
            return;
        };
        let expression =
            self.builder
                .create_expression(if indirect { vec![DW_OP_DEREF] } else { vec![] });
        // SAFETY: the value, metadata and block belong to this live context.
        unsafe {
            if let Some(first) = block.get_first_instruction() {
                LLVMDIBuilderInsertDbgValueRecordBefore(
                    self.builder.as_mut_ptr(),
                    argument.as_value_ref(),
                    local.variable.as_mut_ptr(),
                    expression.as_mut_ptr(),
                    local.location.as_mut_ptr(),
                    first.as_value_ref(),
                );
            } else {
                LLVMDIBuilderInsertDbgValueRecordAtEnd(
                    self.builder.as_mut_ptr(),
                    argument.as_value_ref(),
                    local.variable.as_mut_ptr(),
                    expression.as_mut_ptr(),
                    local.location.as_mut_ptr(),
                    block.as_mut_ptr(),
                );
            }
        }
    }

    fn value_record(
        &self,
        value: inkwell::values::BasicValueEnum<'ctx>,
        local: &LocalSlot<'ctx>,
        block: inkwell::basic_block::BasicBlock<'ctx>,
        path: Vec<i64>,
    ) {
        use inkwell::llvm_sys::debuginfo::{
            LLVMDIBuilderInsertDbgValueRecordAtEnd, LLVMDIBuilderInsertDbgValueRecordBefore,
        };
        let expression = self.builder.create_expression(path);
        // SAFETY: the value, metadata and block belong to this live context.
        unsafe {
            if let Some(terminator) = block.get_terminator() {
                LLVMDIBuilderInsertDbgValueRecordBefore(
                    self.builder.as_mut_ptr(),
                    value.as_value_ref(),
                    local.variable.as_mut_ptr(),
                    expression.as_mut_ptr(),
                    local.location.as_mut_ptr(),
                    terminator.as_value_ref(),
                );
            } else {
                LLVMDIBuilderInsertDbgValueRecordAtEnd(
                    self.builder.as_mut_ptr(),
                    value.as_value_ref(),
                    local.variable.as_mut_ptr(),
                    expression.as_mut_ptr(),
                    local.location.as_mut_ptr(),
                    block.as_mut_ptr(),
                );
            }
        }
    }
}

/// The first source point execution reaches from `block`, following
/// unconditional edges and the normal edges of safepoints and stack checks.
pub(super) fn first_site_from(
    function: &PhysicalFunction,
    attribution: &PhysicalDebugFunction,
    block: hew_mir::physical::BlockId,
) -> Option<PhysicalDebugSite> {
    use hew_mir::physical::PhysicalTerminator;
    let mut target = block;
    let mut seen = std::collections::BTreeSet::new();
    while seen.insert(target) {
        if let Some((_, site)) = attribution
            .sites
            .range((target, 0)..=(target, u32::MAX))
            .next()
        {
            return Some(*site);
        }
        target = match &function
            .blocks
            .iter()
            .find(|candidate| candidate.id == target)?
            .terminator
        {
            PhysicalTerminator::Goto(edge)
            | PhysicalTerminator::Safepoint { normal: edge, .. }
            | PhysicalTerminator::StackCheck { normal: edge, .. } => edge.target,
            _ => return None,
        };
    }
    None
}

/// Whether `machine` generates optimized code, which the compile unit and
/// subprograms state so a debugger expects partial variable locations.
pub(super) fn optimizes(machine: &inkwell::targets::TargetMachine) -> bool {
    unsafe extern "C" {
        fn hewLLVMTargetMachineOptimizes(
            machine: inkwell::llvm_sys::target_machine::LLVMTargetMachineRef,
        ) -> bool;
    }
    // SAFETY: the machine is live for the call, which only reads its level.
    unsafe { hewLLVMTargetMachineOptimizes(machine.as_mut_ptr()) }
}

/// The linked LLVM libraries' `llvm::DEBUG_METADATA_VERSION`.
pub(super) fn debug_metadata_version() -> u32 {
    unsafe extern "C" {
        fn hewLLVMDebugMetadataVersion() -> u32;
    }
    // SAFETY: returns a compile-time constant from the linked LLVM headers.
    unsafe { hewLLVMDebugMetadataVersion() }
}

/// The linked LLVM libraries' `llvm::UWTableKind::Async` attribute value.
pub(super) fn uwtable_kind_async() -> u64 {
    unsafe extern "C" {
        fn hewLLVMUWTableKindAsync() -> u64;
    }
    // SAFETY: returns a compile-time constant from the linked LLVM headers.
    unsafe { hewLLVMUWTableKindAsync() }
}

/// Put every instruction of `block` at `location`.
pub(super) fn relocate<'ctx>(
    block: inkwell::basic_block::BasicBlock<'ctx>,
    location: DILocation<'ctx>,
) {
    for instruction in block.get_instructions() {
        // SAFETY: the instruction and location belong to the same live context;
        // the call only replaces the instruction's `!dbg`.
        unsafe {
            inkwell::llvm_sys::debuginfo::LLVMInstructionSetDebugLoc(
                instruction.as_value_ref(),
                location.as_mut_ptr(),
            );
        }
    }
}

/// Insert a local's debug record without treating it as an LLVM instruction.
#[cfg(test)]
pub(super) fn insert_declare<'ctx>(
    builder: &DebugInfoBuilder<'ctx>,
    slot: PointerValue<'ctx>,
    variable: DILocalVariable<'ctx>,
    location: DILocation<'ctx>,
    block: inkwell::basic_block::BasicBlock<'ctx>,
) {
    let expression = builder.create_expression(vec![]);
    // LLVM 19+ returns a DbgRecord, but inkwell (still in 0.11) casts it to an
    // InstructionValue and can panic. The record API returns the right type.
    use inkwell::llvm_sys::debuginfo::LLVMDIBuilderInsertDeclareRecordAtEnd;
    // SAFETY: all handles belong to this live context, and the returned
    // record is owned by the block.
    unsafe {
        LLVMDIBuilderInsertDeclareRecordAtEnd(
            builder.as_mut_ptr(),
            slot.as_value_ref(),
            variable.as_mut_ptr(),
            expression.as_mut_ptr(),
            location.as_mut_ptr(),
            block.as_mut_ptr(),
        );
    }
}

/// The source directory in the caller's presentation namespace.
fn source_directory(path: &Path) -> String {
    path.parent()
        .filter(|parent| !parent.as_os_str().is_empty())
        .unwrap_or_else(|| Path::new("."))
        .to_string_lossy()
        .into_owned()
}

/// Wrap a live LLVM `DIFile` metadata node created outside `inkwell`.
///
/// `inkwell` 0.11.0 exposes no public `DIFile` constructor from an
/// `LLVMMetadataRef` and does not wrap `LLVMDIBuilderCreateFileWithChecksum`,
/// but defines `DIFile<'ctx>` as `#[repr(transparent)]` over
/// `NonNull<LLVMOpaqueMetadata>` with a `PhantomData<&'ctx Context>` marker
/// (verified by `inkwell::debug_info::DIFile`).
///
/// # Safety
///
/// When non-null, `file` must be a live `llvm::DIFile` node belonging to the
/// LLVM context tied to `'ctx`.
unsafe fn di_file_from_raw<'ctx>(
    file: inkwell::llvm_sys::prelude::LLVMMetadataRef,
) -> Option<DIFile<'ctx>> {
    use inkwell::llvm_sys::LLVMOpaqueMetadata;
    use std::ptr::NonNull;

    const {
        assert!(
            std::mem::size_of::<DIFile<'static>>()
                == std::mem::size_of::<NonNull<LLVMOpaqueMetadata>>()
        );
        assert!(
            std::mem::align_of::<DIFile<'static>>()
                == std::mem::align_of::<NonNull<LLVMOpaqueMetadata>>()
        );
        assert!(
            std::mem::size_of::<Option<DIFile<'static>>>()
                == std::mem::size_of::<Option<NonNull<LLVMOpaqueMetadata>>>()
        );
    }

    let file = NonNull::new(file)?;
    // SAFETY: `DIFile<'ctx>` is `#[repr(transparent)]` over
    // `NonNull<LLVMOpaqueMetadata>` in `inkwell` 0.11.0, and the caller
    // guarantees `file` points to a live `DIFile` node in `'ctx`.
    Some(unsafe { std::mem::transmute::<NonNull<LLVMOpaqueMetadata>, DIFile<'ctx>>(file) })
}

/// The compile unit's file, carrying the MD5 of the text compiled. The shim
/// installs it as the unit's own file; imported files get separate entries.
///
/// LLVM's C API creates a file without a checksum; `physical_debug_shim.cpp`
/// provides that one step.
fn checksummed_file<'ctx>(
    builder: &DebugInfoBuilder<'ctx>,
    unit: DICompileUnit<'ctx>,
    name: &str,
    directory: &str,
    text: &str,
) -> DIFile<'ctx> {
    use inkwell::llvm_sys::prelude::{LLVMDIBuilderRef, LLVMMetadataRef};
    unsafe extern "C" {
        fn hewLLVMDICompileUnitChecksumFile(
            builder: LLVMDIBuilderRef,
            unit: LLVMMetadataRef,
            name: *const std::ffi::c_char,
            name_len: usize,
            directory: *const std::ffi::c_char,
            directory_len: usize,
            text: *const std::ffi::c_char,
            text_len: usize,
        ) -> LLVMMetadataRef;
    }
    // SAFETY: the builder and unit belong to this live context; the shim
    // borrows the strings only for the call.
    let file = unsafe {
        hewLLVMDICompileUnitChecksumFile(
            builder.as_mut_ptr(),
            unit.as_mut_ptr(),
            name.as_ptr().cast(),
            name.len(),
            directory.as_ptr().cast(),
            directory.len(),
            text.as_ptr().cast(),
            text.len(),
        )
    };
    // SAFETY: when non-null, the shim returned a live `DIFile` node in `'ctx`.
    unsafe { di_file_from_raw(file) }.unwrap_or_else(|| unit.get_file())
}

/// An imported file uses the checksum and path recorded when its source was read.
fn imported_checksummed_file<'ctx>(
    builder: &DebugInfoBuilder<'ctx>,
    name: &str,
    directory: &str,
    checksum: &[u8; 16],
) -> Option<DIFile<'ctx>> {
    use inkwell::llvm_sys::prelude::{LLVMDIBuilderRef, LLVMMetadataRef};
    use std::fmt::Write as _;
    unsafe extern "C" {
        fn hewLLVMDIChecksumFile(
            builder: LLVMDIBuilderRef,
            name: *const std::ffi::c_char,
            name_len: usize,
            directory: *const std::ffi::c_char,
            directory_len: usize,
            checksum: *const std::ffi::c_char,
        ) -> LLVMMetadataRef;
    }
    let mut hex = String::with_capacity(32);
    for byte in checksum {
        write!(hex, "{byte:02x}").expect("write to String");
    }
    // SAFETY: the builder belongs to this live context and the shim borrows
    // the strings only for the call; the checksum is exactly 32 hex bytes.
    let file = unsafe {
        hewLLVMDIChecksumFile(
            builder.as_mut_ptr(),
            name.as_ptr().cast(),
            name.len(),
            directory.as_ptr().cast(),
            directory.len(),
            hex.as_ptr().cast(),
        )
    };
    // SAFETY: when non-null, the shim returned a live `DIFile` node in `'ctx`.
    unsafe { di_file_from_raw(file) }
}

impl<'ctx> FunctionDebug<'ctx> {
    fn line(&self, offset: u32) -> u32 {
        self.lines.as_ref().map_or(0, |lines| lines.line(offset))
    }

    fn column(&self, offset: u32) -> u32 {
        self.lines.as_ref().map_or(0, |lines| lines.column(offset))
    }

    fn scope_for(&self, scope: Option<u32>) -> DIScope<'ctx> {
        scope.and_then(|id| self.blocks.get(&id)).map_or_else(
            || self.subprogram.as_debug_info_scope(),
            |block| block.as_debug_info_scope(),
        )
    }
}

/// `DW_OP_deref`: read the value at the address the record names.
const DW_OP_DEREF: i64 = 0x06;

/// The storage of one body whose locals are described.
pub(super) struct BodyLocals<'a, 'ctx> {
    pub attribution: &'a PhysicalDebugFunction,
    pub function: &'a PhysicalFunction,
    pub target: &'a PhysicalTarget,
    /// One slot per storage entry, indexed by local id.
    pub slots: &'a [PointerValue<'ctx>],
    /// The body is a coroutine, whose split parts keep its addresses in the
    /// frame.
    pub resumable: bool,
}

/// Describe every named local of one body by its storage slot.
///
/// A local is honest only after its store: before it, its slot holds
/// whatever the stack or frame last held there. So each gets value records
/// over its slot rather than one whole-scope declaration, bound where the
/// slot is written and ended where it is cleared. A debugger reports it
/// unavailable elsewhere, never a stale value. Coroutine splitting rewrites
/// the records to the frame field the slot moves into, and mem2reg and SROA
/// to value locations under optimization.
///
/// An actor field or a closure capture lives outside the body, at an address
/// the prologue computes. Unoptimized code describes a computed value only in
/// the block that computes it, so the address gets a home of its own there.
pub(super) fn declare_locals<'ctx>(
    ctx: &'ctx Context,
    emitter: &DebugEmitter<'ctx>,
    function_debug: &FunctionDebug<'ctx>,
    body: &BodyLocals<'_, 'ctx>,
    builder: &Builder<'ctx>,
) -> CodegenResult<()> {
    let BodyLocals {
        attribution,
        function,
        target,
        slots,
        resumable,
    } = *body;
    let mut slots_by_id = function_debug.locals.borrow_mut();
    for (id, declarations) in &attribution.locals {
        let (Some(storage), Some(slot)) = (
            function.storage.get(id.0 as usize),
            slots.get(id.0 as usize),
        ) else {
            continue;
        };
        let Some(layout) = target.layout(&storage.ty) else {
            continue;
        };
        let homed = !emitter.optimized()
            && !resumable
            && matches!(
                storage.origin,
                StorageOrigin::ActorState { .. } | StorageOrigin::Capture { .. }
            );
        let slot = if homed {
            let entry = builder
                .get_insert_block()
                .and_then(|block| block.get_parent())
                .and_then(|body| body.get_first_basic_block())
                .ok_or_else(|| CodegenError::FailClosed("debug body has no entry".into()))?;
            let home =
                super::coro::entry_storage(ctx, entry, slot.get_type().into(), "field.address")?;
            builder
                .build_store(home, *slot)
                .llvm_ctx("home a field address for the debugger")?;
            home
        } else {
            *slot
        };
        for local in declarations {
            let Some((variable, scope, line)) =
                emitter.local_variable(function_debug, local, &storage.ty, layout, target)
            else {
                continue;
            };
            let location = emitter.location_in(ctx, scope, line);
            slots_by_id.entry(*id).or_default().push(LocalSlot {
                variable,
                location,
                slot,
                homed,
                parameter: local.parameter,
                place: matches!(
                    storage.origin,
                    StorageOrigin::Local(_)
                        | StorageOrigin::Aggregate(_)
                        | StorageOrigin::ActorState { .. }
                        | StorageOrigin::Capture { .. }
                ),
            });
        }
    }
    Ok(())
}

#[cfg(test)]
mod shim_tests {
    use super::*;

    #[test]
    fn llvm_header_constants_verify_in_a_module() {
        let ctx = Context::create();
        let module = ctx.create_module("shim_constants");
        let version = debug_metadata_version();
        assert!(version > 0);
        module.add_basic_value_flag(
            "Debug Info Version",
            FlagBehavior::Warning,
            ctx.i32_type().const_int(u64::from(version), false),
        );
        let uwtable_async = uwtable_kind_async();
        assert!(uwtable_async > 0);
        let attr = ctx.create_enum_attribute(
            inkwell::attributes::Attribute::get_named_enum_kind_id("uwtable"),
            uwtable_async,
        );
        let function = module.add_function("probe", ctx.void_type().fn_type(&[], false), None);
        function.add_attribute(inkwell::attributes::AttributeLoc::Function, attr);
        let entry = ctx.append_basic_block(function, "entry");
        let builder = ctx.create_builder();
        builder.position_at_end(entry);
        builder.build_return(None).unwrap();
        module
            .verify()
            .expect("LLVM header constants must produce a valid module");
    }

    #[test]
    fn di_file_from_raw_rejects_null_and_roundtrips_live_node() {
        // SAFETY: null is handled by returning `None`.
        assert!(unsafe { di_file_from_raw::<'_>(std::ptr::null_mut()) }.is_none());

        let ctx = Context::create();
        let module = ctx.create_module("di_file_roundtrip");
        let (builder, unit) = module.create_debug_info_builder(
            false,
            DWARFSourceLanguage::C11,
            "probe.hew",
            ".",
            "hew test",
            false,
            "",
            0,
            "",
            DWARFEmissionKind::Full,
            0,
            false,
            false,
            "",
            "",
        );
        let original = unit.get_file();
        // SAFETY: `original.as_mut_ptr()` is a live `DIFile` node belonging to `ctx`.
        let wrapped = unsafe { di_file_from_raw(original.as_mut_ptr()) }
            .expect("non-null live DIFile wraps cleanly");
        assert_eq!(wrapped.as_mut_ptr(), original.as_mut_ptr());
        assert_eq!(wrapped, original);
        builder.finalize();
    }
}
