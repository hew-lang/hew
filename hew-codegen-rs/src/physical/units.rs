//! Optimize and emit a large executable as independent units.
//!
//! The division depends only on the program, never on the machine, so a build
//! is reproducible whatever the number of cores. Each unit is a run of the
//! module's functions with its own copies of the small functions it calls,
//! which LLVM can still inline. The image's symbol table is written last, once
//! every unit's machine functions are known.

use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, PoisonError};

use hew_mir::physical::CallableId;
use hew_types::timing::Phase;
use inkwell::context::Context;
use inkwell::llvm_sys::prelude::{LLVMContextRef, LLVMModuleRef};
use inkwell::module::{Linkage, Module};
use inkwell::targets::FileType;
use inkwell::values::{FunctionValue, IntValue};
use inkwell::GlobalVisibility;

use super::finish::Facts;
use super::symtab::{self, SymtabRow};
use super::transports;
use crate::llvm::{
    run_module_pipeline, target_machine_for_triple_with_opt_level, CodegenError, CodegenResult,
    OptLevel,
};
use crate::store::{self, Store};

/// Unoptimized LLVM instructions per unit. A smaller program stays whole.
const UNIT_INSTRUCTIONS: u64 = 8_000;
const MAX_UNITS: u32 = 128;
/// Unoptimized size of the largest function each calling unit copies.
const COPIED_FUNCTION_INSTRUCTIONS: u32 = 200;

/// The objects of a divided program, removed when the last owner drops.
#[derive(Debug)]
pub struct NativeUnits {
    pub(super) _directory: tempfile::TempDir,
    pub(crate) objects: Vec<PathBuf>,
}

/// A divided program: its bitcode and where each global value belongs.
pub(super) struct Division {
    bitcode: Vec<u8>,
    plan: Vec<u8>,
    units: u32,
    carrier_hook: bool,
}

/// What the symbol table and node support need to know about one unit.
struct Emitted {
    functions: Vec<(String, Option<CallableId>)>,
    starts_node: bool,
}

impl Emitted {
    /// The text kept with a unit's object, where a callable is its place among
    /// the unit's tags.
    fn notes(&self) -> Vec<u8> {
        let mut notes = format!("{}", self.starts_node);
        for (name, callable) in &self.functions {
            let place = callable.map_or_else(|| "-".to_owned(), |place| place.0.to_string());
            notes.push_str(&format!("\n{place} {name}"));
        }
        notes.into_bytes()
    }

    /// Read notes that `notes` wrote for a unit with these `tags`.
    fn from_notes(notes: &[u8], tags: &[CallableId]) -> CodegenResult<Self> {
        let malformed = |what: &str| CodegenError::FailClosed(format!("program unit: {what}"));
        let notes = std::str::from_utf8(notes)
            .map_err(|error| malformed(&format!("its notes are not text: {error}")))?;
        let mut lines = notes.split('\n');
        let starts_node = match lines.next() {
            Some("true") => true,
            Some("false") => false,
            first => return Err(malformed(&format!("its notes start with {first:?}"))),
        };
        let functions = lines
            .map(|line| {
                let (place, name) = line
                    .split_once(' ')
                    .ok_or_else(|| malformed("a function has no name"))?;
                let callable = match place {
                    "-" => None,
                    place => {
                        let place: usize = place.parse().map_err(|error| {
                            malformed(&format!("`{name}` has no place: {error}"))
                        })?;
                        let tag = tags.get(place);
                        Some(*tag.ok_or_else(|| malformed(&format!("`{name}` has no tag")))?)
                    }
                };
                Ok((name.to_owned(), callable))
            })
            .collect::<CodegenResult<_>>()?;
        Ok(Self {
            functions,
            starts_node,
        })
    }
}

unsafe extern "C" {
    fn hewLLVMPartitionModule(
        module: LLVMModuleRef,
        weight: u64,
        max_units: u32,
        copy_limit: u32,
        output: *mut std::ffi::c_void,
        take: unsafe extern "C" fn(*mut std::ffi::c_void, *const u8, usize, *const u8, usize),
    ) -> u32;
    fn hewLLVMLoadPartition(
        context: LLVMContextRef,
        bitcode: *const u8,
        size: usize,
        plan: *const u8,
        plan_size: usize,
        index: u32,
    ) -> LLVMModuleRef;
}

unsafe extern "C" fn copy_division(
    output: *mut std::ffi::c_void,
    bitcode: *const u8,
    size: usize,
    plan: *const u8,
    plan_size: usize,
) {
    // SAFETY: `divide` owns the destination, and LLVM keeps both buffers alive
    // for this synchronous callback.
    unsafe {
        let division = &mut *output.cast::<Division>();
        division.bitcode = std::slice::from_raw_parts(bitcode, size).to_vec();
        division.plan = std::slice::from_raw_parts(plan, plan_size).to_vec();
    }
}

/// Divide `module`, or return `None` when it is small enough to stay whole.
/// `carrier_hook` says that its entry calls the node carrier hook.
pub(super) fn divide(module: &Module<'_>, level: OptLevel, carrier_hook: bool) -> Option<Division> {
    // Unoptimized code inlines nothing, so its units share every function.
    let copy_limit = match level {
        OptLevel::O0 => 0,
        OptLevel::O2 => COPIED_FUNCTION_INSTRUCTIONS,
    };
    partition(module, UNIT_INSTRUCTIONS, copy_limit, carrier_hook)
}

fn partition(
    module: &Module<'_>,
    unit_instructions: u64,
    copy_limit: u32,
    carrier_hook: bool,
) -> Option<Division> {
    let mut division = Division {
        bitcode: Vec::new(),
        plan: Vec::new(),
        units: 0,
        carrier_hook,
    };
    // SAFETY: the module is live, and `copy_division` receives the division
    // this frame owns before the call returns.
    let units = unsafe {
        hewLLVMPartitionModule(
            module.as_mut_ptr(),
            unit_instructions,
            MAX_UNITS,
            copy_limit,
            (&raw mut division).cast(),
            copy_division,
        )
    };
    division.units = units;
    (units > 1).then_some(division)
}

impl Division {
    fn load<'ctx>(&self, context: &'ctx Context, index: u32) -> CodegenResult<Module<'ctx>> {
        // Nobody reads this module, so its local names are not worth keeping.
        // SAFETY: the context is live and owned by this worker.
        unsafe {
            inkwell::llvm_sys::core::LLVMContextSetDiscardValueNames(context.raw(), 1);
        }
        // SAFETY: both buffers outlive the call, which returns an owned module
        // in `context`, or null.
        let module = unsafe {
            hewLLVMLoadPartition(
                context.raw(),
                self.bitcode.as_ptr(),
                self.bitcode.len(),
                self.plan.as_ptr(),
                self.plan.len(),
                index,
            )
        };
        if module.is_null() {
            return Err(CodegenError::FailClosed(format!(
                "program unit {index} could not be loaded"
            )));
        }
        // SAFETY: the pointer is a fresh module this caller now owns.
        Ok(unsafe { Module::new(module) })
    }

    fn emit_unit(
        &self,
        index: u32,
        triple: &str,
        level: OptLevel,
        path: &Path,
        kept: Option<(&Store, &str)>,
    ) -> CodegenResult<Emitted> {
        let context = Context::create();
        let module = self.load(&context, index)?;
        let tags = symtab::take_tags(&module);
        let contents = store::key([
            triple.as_bytes(),
            format!("{level:?}").as_bytes(),
            module.write_bitcode_to_memory().as_slice(),
        ]);
        let (store, maker) = kept.unzip();
        let key = store::key([
            maker.unwrap_or_default().as_bytes(),
            format!("{:?}", inkwell::support::get_llvm_version()).as_bytes(),
            contents.as_bytes(),
        ]);
        if let Some(entry) = store.and_then(|store| store.load(&key)) {
            std::fs::write(path, entry.product())
                .map_err(|error| CodegenError::unwritable(path, error))?;
            return Emitted::from_notes(entry.notes(), &tags);
        }
        let machine = target_machine_for_triple_with_opt_level(triple, level)?;
        run_module_pipeline(&module, &machine, level)?;
        let starts_node = transports::starts_node(&module);
        let functions = symtab::capture_layout(&module)?
            .into_iter()
            .map(|function| {
                (
                    export(function, &contents[..16]),
                    symtab::tagged_callable(function),
                )
            })
            .collect::<Vec<_>>();
        machine
            .write_to_file(&module, FileType::Object, path)
            .map_err(|error| CodegenError::unwritable(path, error))?;
        let emitted = Emitted {
            functions,
            starts_node,
        };
        let notes = emitted.notes();
        if let Some((store, object)) = store.zip(std::fs::read(path).ok()) {
            store.keep(&key, &notes, &object);
        }
        Emitted::from_notes(&notes, &tags)
    }

    /// Emit every unit into a directory of its own, then the object that holds
    /// the symbol table to `path`.
    /// Units come from the store in `kept`, if it holds them.
    pub(super) fn emit(
        self,
        facts: &Facts,
        path: &Path,
        kept: Option<(&Store, &str)>,
    ) -> CodegenResult<Arc<NativeUnits>> {
        let (triple, level) = (facts.triple.as_str(), facts.opt_level);
        let phase = Phase::start("LLVM units");
        let directory = tempfile::Builder::new().prefix("hew-units-").tempdir()?;
        let objects: Vec<_> = (0..self.units)
            .map(|index| directory.path().join(format!("unit-{index}.o")))
            .collect();
        let units = self.emit_units(triple, level, &objects, kept)?;
        drop(phase);

        let _phase = Phase::start("LLVM image tables");
        let machine = target_machine_for_triple_with_opt_level(triple, level)?;
        let context = Context::create();
        let module = context.create_module("hew.image");
        module.set_triple(&machine.get_triple());
        module.set_data_layout(&machine.get_target_data().get_data_layout());
        let mut rows = Vec::new();
        for unit in &units {
            let functions: Vec<_> = unit
                .functions
                .iter()
                .map(|(name, _)| {
                    let function = module.add_function(
                        name,
                        context.void_type().fn_type(&[], false),
                        Some(Linkage::External),
                    );
                    function
                        .as_global_value()
                        .set_visibility(GlobalVisibility::Hidden);
                    function
                })
                .collect();
            // Each unit ends with a marker that bounds its last function.
            rows.extend(functions.windows(2).zip(&unit.functions).map(
                |(bounds, (_, callable))| SymtabRow {
                    start: address(&context, bounds[0]),
                    end: address(&context, bounds[1]),
                    callable: *callable,
                },
            ));
        }
        symtab::emit_symtab(&module, &facts.symtab, &rows)?;
        if self.carrier_hook {
            let starts_node = units.iter().any(|unit| unit.starts_node);
            transports::define_hook(&context, &module, facts.carriers, starts_node)?;
        }
        super::verify_bounded(&module)?;
        machine
            .write_to_file(&module, FileType::Object, path)
            .map_err(|error| CodegenError::unwritable(path, error))?;
        Ok(Arc::new(NativeUnits {
            _directory: directory,
            objects,
        }))
    }

    fn emit_units(
        &self,
        triple: &str,
        level: OptLevel,
        objects: &[PathBuf],
        kept: Option<(&Store, &str)>,
    ) -> CodegenResult<Vec<Emitted>> {
        // SAFETY: this query reads how the linked LLVM library was built.
        let threaded = unsafe { inkwell::llvm_sys::core::LLVMIsMultithreaded() } != 0;
        let helpers = hew_mir::Helpers::claim(if threaded {
            objects.len().saturating_sub(1)
        } else {
            0
        });
        let next = AtomicUsize::new(0);
        let emitted: Mutex<Vec<(usize, CodegenResult<Emitted>)>> = Mutex::new(Vec::new());
        let work = || {
            while let Some((index, path)) = {
                let index = next.fetch_add(1, Ordering::Relaxed);
                objects.get(index).map(|path| (index, path))
            } {
                let unit = u32::try_from(index).expect("unit count fits u32");
                let result = self.emit_unit(unit, triple, level, path, kept);
                emitted
                    .lock()
                    .unwrap_or_else(PoisonError::into_inner)
                    .push((index, result));
            }
        };
        std::thread::scope(|scope| {
            for _ in 0..helpers.count() {
                // This thread works through whatever a refused helper leaves.
                let _ = std::thread::Builder::new().spawn_scoped(scope, work);
            }
            work();
        });
        let mut emitted = emitted.into_inner().unwrap_or_else(PoisonError::into_inner);
        emitted.sort_unstable_by_key(|(index, _)| *index);
        emitted.into_iter().map(|(_, result)| result).collect()
    }
}

fn address<'ctx>(context: &'ctx Context, function: FunctionValue<'ctx>) -> IntValue<'ctx> {
    function
        .as_global_value()
        .as_pointer_value()
        .const_to_int(context.i64_type())
}

/// Give a function the image table refers to a name no other unit uses, and
/// return that name. Copies and coroutine parts are still local here.
fn export(function: FunctionValue<'_>, unit: &str) -> String {
    let global = function.as_global_value();
    if function.get_linkage() != Linkage::External {
        let name = global.get_name().to_string_lossy();
        let name = format!("{name}.{unit}.hew");
        global.set_name(&name);
        function.set_linkage(Linkage::External);
        global.set_visibility(GlobalVisibility::Hidden);
    }
    global.get_name().to_string_lossy().into_owned()
}

#[cfg(test)]
mod tests {
    use super::*;
    use inkwell::memory_buffer::MemoryBuffer;

    const PROGRAM: &str = r"
        @calls = internal global i32 0
        @small = private unnamed_addr constant i32 5
        define i32 @main() {
          %first = call i32 @left(i32 3)
          %second = call i32 @right(i32 3)
          %seen = load i32, ptr @calls
          %same = call i1 @same_identity()
          %left = add i32 %first, %second
          %sum = add i32 %left, %seen
          %status = select i1 %same, i32 %sum, i32 1
          ret i32 %status
        }
        define internal i32 @left(i32 %n) noinline {
          %counted = call i32 @helper(i32 %n)
          %doubled = call i32 @double(i32 %counted)
          %small = load i32, ptr @small
          %result = add i32 %doubled, %small
          ret i32 %result
        }
        define internal i32 @right(i32 %n) noinline {
          %counted = call i32 @helper(i32 %n)
          %doubled = call i32 @double(i32 %counted)
          %small = load i32, ptr @small
          %result = sub i32 %doubled, %small
          ret i32 %result
        }
        define internal i32 @helper(i32 %n) noinline {
          %old = load i32, ptr @calls
          %new = add i32 %old, 1
          store i32 %new, ptr @calls
          ret i32 %n
        }
        define internal i32 @double(i32 %n) {
          %twice = shl i32 %n, 1
          ret i32 %twice
        }
        define internal ptr @first_identity() noinline {
          ret ptr @callback
        }
        define internal ptr @second_identity() noinline {
          ret ptr @callback
        }
        define internal i1 @same_identity() noinline {
          %first = call ptr @first_identity()
          %second = call ptr @second_identity()
          %same = icmp eq ptr %first, %second
          ret i1 %same
        }
        define internal void @callback() {
          ret void
        }
    ";

    fn parse<'ctx>(context: &'ctx Context, triple: &str, ir: &str) -> Module<'ctx> {
        let buffer = MemoryBuffer::create_from_memory_range_copy(ir.as_bytes(), "program");
        let module = context.create_module_from_ir(buffer).unwrap();
        let machine = target_machine_for_triple_with_opt_level(triple, OptLevel::O2).unwrap();
        module.set_triple(&machine.get_triple());
        module.set_data_layout(&machine.get_target_data().get_data_layout());
        module
    }

    #[test]
    fn units_share_state_and_identities_beside_native_code_with_the_same_names() {
        let triple = crate::llvm::native_emission_triple();
        let context = Context::create();
        let program = parse(&context, &triple, PROGRAM);
        let division = partition(&program, 6, 4, false).expect("program divides");
        assert!(division.units > 2, "{} units", division.units);
        let directory = tempfile::tempdir().unwrap();
        let mut objects: Vec<_> = (0..division.units)
            .map(|index| directory.path().join(format!("{index}.o")))
            .collect();
        let emitted = division
            .emit_units(&triple, OptLevel::O2, &objects, None)
            .unwrap();

        let names: Vec<_> = emitted
            .iter()
            .flat_map(|unit| unit.functions.iter().map(|(name, _)| name.as_str()))
            .collect();
        let unique: std::collections::BTreeSet<_> = names.iter().collect();
        assert_eq!(names.len(), unique.len(), "{names:?}");
        assert_eq!(
            names
                .iter()
                .filter(|name| name.contains("callback"))
                .count(),
            1,
            "a function whose address is taken has one body: {names:?}"
        );
        assert!(
            names
                .iter()
                .all(|name| *name == "main" || name.contains(".hew")),
            "{names:?}"
        );
        let foreign = parse(
            &context,
            &triple,
            "define i32 @helper() { ret i32 24 }\ndefine void @callback() { ret void }",
        );
        let native = directory.path().join("native.o");
        target_machine_for_triple_with_opt_level(&triple, OptLevel::O2)
            .unwrap()
            .write_to_file(&foreign, FileType::Object, &native)
            .unwrap();
        objects.push(native);
        if cfg!(unix) {
            let binary = directory.path().join("program");
            let linked = std::process::Command::new("cc")
                .args(&objects)
                .arg("-o")
                .arg(&binary)
                .output()
                .unwrap();
            assert!(
                linked.status.success(),
                "{}",
                String::from_utf8_lossy(&linked.stderr)
            );
            let status = std::process::Command::new(&binary).status().unwrap();
            // left(3) = 11, right(3) = 1, and both counted in one global.
            assert_eq!(status.code(), Some(14));
        }
    }

    #[test]
    fn an_edit_makes_only_the_units_around_it_again() {
        let triple = crate::llvm::native_emission_triple();
        let directory = tempfile::tempdir().unwrap();
        let folder = directory.path().join("store");
        let store = Store::new(folder.clone());
        // Sites are numbered through the whole program, and every table and
        // callable number after an edit moves.
        let program = |edited: bool| {
            let mut ir = String::new();
            let mut callable = 0;
            let mut site = 0;
            let mut body = |name: &str, factor: usize, sites: usize| {
                ir.push_str(&format!(
                    "@\"__hew_body_sites.{name}\" = internal constant i32 {site}\n\
                     define i32 @{name}(i32 %n) noinline \"hew-callable\"=\"{callable}\" {{\n\
                     %first = load i32, ptr @\"__hew_body_sites.{name}\"\n\
                     %site = add i32 %first, 1\n\
                     %table = load i8, ptr @sites\n\
                     %byte = zext i8 %table to i32\n\
                     %scaled = mul i32 %n, {factor}\n\
                     %sum = add i32 %scaled, %site\n\
                     %result = add i32 %sum, %byte\n\
                     ret i32 %result\n}}\n"
                ));
                callable += 1;
                site += sites;
            };
            for index in 0..200 {
                if edited && index == 90 {
                    body("added", 3, 5);
                }
                let factor = if edited && index == 91 { 7 } else { index + 2 };
                body(&format!("function_{index}"), factor, 2);
            }
            ir.push_str(&format!(
                "@sites = constant [{} x i8] zeroinitializer\n",
                site * 12
            ));
            ir
        };
        let emit = |ir: &str, kept: Option<(&Store, &str)>| {
            let context = Context::create();
            let division = partition(&parse(&context, &triple, ir), 40, 4, false).unwrap();
            let out = tempfile::tempdir().unwrap();
            let objects: Vec<_> = (0..division.units)
                .map(|index| out.path().join(format!("{index}.o")))
                .collect();
            let units = division
                .emit_units(&triple, OptLevel::O2, &objects, kept)
                .unwrap();
            let functions: Vec<_> = units.into_iter().flat_map(|unit| unit.functions).collect();
            let objects: Vec<_> = objects
                .iter()
                .map(|object| std::fs::read(object).unwrap())
                .collect();
            (objects, functions)
        };
        let kept = Some((&store, "this compiler"));
        let entries = || std::fs::read_dir(&folder).unwrap().count();

        let first = emit(&program(false), kept);
        let units = first.0.len();
        assert_eq!(entries(), units);
        assert!(units > 20, "{units} units");
        assert!(emit(&program(false), kept) == first);
        assert_eq!(entries(), units);

        let edited = emit(&program(true), kept);
        let made = entries() - units;
        assert!(made <= 4, "an edit made {made} of {units} units again");
        assert!(edited == emit(&program(true), None));

        emit(&program(true), Some((&store, "another compiler")));
        assert_eq!(entries(), units + made + edited.0.len());
    }

    #[test]
    fn a_small_program_stays_whole() {
        let triple = crate::llvm::native_emission_triple();
        let context = Context::create();
        let program = parse(&context, &triple, PROGRAM);
        assert!(divide(&program, OptLevel::O2, false).is_none());
    }
}
