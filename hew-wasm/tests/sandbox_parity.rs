#[cfg(unix)]
#[path = "support/parity_runner.rs"]
mod parity_runner;

#[cfg(unix)]
use std::collections::BTreeMap;
use std::collections::BTreeSet;
use std::path::{Path, PathBuf};
#[cfg(unix)]
use std::process::{Command, Output};
use std::sync::OnceLock;

#[cfg(unix)]
use hew_testutil::compiler_batch::{CompilerBatch, Ended};
use hew_wasm::sandbox::{compile_to_sandbox_bytecode_with_inputs, Diagnostic};

const SANDBOX_PROFILE: &str = "sandbox-vm-export";
#[cfg(unix)]
const HEW_SEED: &str = "42";
#[cfg(unix)]
const COMPILE_TIMEOUT: std::time::Duration = std::time::Duration::from_mins(2);

const PARITY_CASES: &[ParityCase] = &[
    ParityCase {
        test_name: "actor_reference_equality",
        source_rel: "tests/core-acceptance/cases/actor-reference-equality.hew",
    },
    ParityCase {
        // One body per argument list a generic actor method's calls select, on
        // each actor instance's own state.
        test_name: "actor_generic_method",
        source_rel: "tests/core-acceptance/cases/actor-generic-method.hew",
    },
    ParityCase {
        // A value-less `fails` method returns `Ok(())` at the end of its body.
        test_name: "actor_method_fails",
        source_rel: "tests/core-acceptance/cases/actor-method-fails.hew",
    },
    ParityCase {
        // Assertions, rendering and math reach the compiler's callables beside
        // module functions that share their names.
        test_name: "compiler_calls_beside_source_names",
        source_rel: "tests/core-acceptance/cases/compiler-calls-beside-source-names.hew",
    },
    ParityCase {
        test_name: "actor_same_type_completion_chain",
        source_rel: "tests/core-acceptance/cases/actor-same-type-completion-chain.hew",
    },
    ParityCase {
        test_name: "indexed_field_write_in_place",
        source_rel: "tests/core-acceptance/cases/indexed-field-write-in-place.hew",
    },
    ParityCase {
        test_name: "recursive_structural_equality",
        source_rel: "tests/core-acceptance/cases/recursive-structural-equality.hew",
    },
    ParityCase {
        test_name: "lambda_actor_private_capture",
        source_rel: "tests/core-acceptance/cases/lambda-actor-private-capture.hew",
    },
    ParityCase {
        // Closures, tasks, generators and lambda actors snapshot the state
        // fields they name.
        test_name: "actor_field_capture",
        source_rel: "tests/core-acceptance/cases/actor-field-capture.hew",
    },
    ParityCase {
        // A `move` closure empties a state seat that the handler fills again.
        test_name: "actor_field_capture_move",
        source_rel: "tests/core-acceptance/cases/actor-field-capture-move.hew",
    },
    ParityCase {
        test_name: "actor_method_callback",
        source_rel: "tests/core-acceptance/cases/actor-method-callback.hew",
    },
    ParityCase {
        test_name: "actor_turn_callback_effects",
        source_rel: "tests/core-acceptance/cases/actor-turn-callback-effects.hew",
    },
    ParityCase {
        test_name: "actor_callback_bare_names",
        source_rel: "tests/core-acceptance/cases/actor-callback-bare-names.hew",
    },
    ParityCase {
        test_name: "literal_failure_conversions",
        source_rel: "tests/core-acceptance/cases/literal-failure-conversions.hew",
    },
    ParityCase {
        test_name: "literal_inference",
        source_rel: "tests/core-acceptance/cases/literal-inference.hew",
    },
    ParityCase {
        test_name: "literal_operand_widths",
        source_rel: "tests/core-acceptance/cases/literal-operand-widths.hew",
    },
    ParityCase {
        test_name: "literal_num_joins",
        source_rel: "tests/core-acceptance/cases/literal-num-joins.hew",
    },
    ParityCase {
        test_name: "literal_binding_overflow",
        source_rel: "tests/core-acceptance/cases/literal-binding-overflow.hew",
    },
    ParityCase {
        test_name: "task_select",
        source_rel: "examples/sandbox-graduation/task_select.hew",
    },
    ParityCase {
        // A lambda built, passed to a function taking a callable, and called
        // there through the same indirect path both engines use.
        test_name: "closure_values",
        source_rel: "examples/sandbox-graduation/closure_values.hew",
    },
    ParityCase {
        // Named arguments bind by parameter name and evaluate as written, on
        // functions, methods, a trait object and an actor handler.
        test_name: "named_arguments",
        source_rel: "examples/sandbox-graduation/named_arguments.hew",
    },
    ParityCase {
        // Deferred work runs as the scope ends, in reverse registration order.
        test_name: "defer_order",
        source_rel: "examples/sandbox-graduation/defer_order.hew",
    },
    ParityCase {
        // Result is the prelude's own enum: constructing and matching one is a
        // variant, not a host call.
        test_name: "result_constructors",
        source_rel: "examples/sandbox-graduation/result_constructors.hew",
    },
    ParityCase {
        // A present key, a missing key and a membership test.
        test_name: "map_reads",
        source_rel: "examples/sandbox-graduation/map_reads.hew",
    },
    ParityCase {
        // A map literal's storage and lookup, modelled by its own VM value kind.
        test_name: "map_literal",
        source_rel: "examples/sandbox-graduation/map_literal.hew",
    },
    ParityCase {
        // The pure `std.math` intrinsics. Native emits the LLVM intrinsic, so
        // a shim that rounds differently shows up here rather than in a lesson.
        test_name: "math_intrinsics",
        source_rel: "examples/sandbox-graduation/math_intrinsics.hew",
    },
    ParityCase {
        // Selected component predicates preserve lexicographic ordering and
        // IEEE incomparability in both physical and VM value representations.
        test_name: "derived_ordering",
        source_rel: "tests/vertical-slice/accept/derived_ord_lowering.hew",
    },
    ParityCase {
        // The f64 classification and bit methods, and the std.encoding.binary
        // f32 codecs that refuse non-finite input through them.
        test_name: "float_classification",
        source_rel: "examples/sandbox-graduation/float_classification.hew",
    },
    ParityCase {
        // Negation at each signed width, at a width settled after the
        // negation, and at the contextual float width.
        test_name: "signed_negation",
        source_rel: "examples/sandbox-graduation/signed_negation.hew",
    },
    ParityCase {
        // Integer bit methods and wrapping, saturating and checked arithmetic
        // at narrow, signed and unsigned receiver widths.
        test_name: "integer_bit_methods",
        source_rel: "examples/sandbox-graduation/integer_bit_methods.hew",
    },
    ParityCase {
        // Dynamic dispatch through a trait object: the checker picks the slot
        // and the package carries the table, so neither engine resolves the
        // method by name.
        test_name: "trait_objects",
        source_rel: "examples/sandbox-graduation/trait_objects.hew",
    },
    ParityCase {
        // A sleep advances the virtual clock and the program continues, so the
        // sandbox observes what native observes without waiting for it.
        test_name: "virtual_sleep",
        source_rel: "examples/sandbox-graduation/virtual_sleep.hew",
    },
    ParityCase {
        // A seeded generator: the VM runs the runtime's own MT19937, so the
        // same seed yields the same sequence on both engines.
        test_name: "seeded_random",
        source_rel: "examples/sandbox-graduation/seeded_random.hew",
    },
    ParityCase {
        // A closure fails through a declared or inferred edge, exactly as a
        // function does.
        test_name: "closure_edges",
        source_rel: "examples/sandbox-graduation/closure_edges.hew",
    },
    ParityCase {
        // A failure edge wraps an error in the one variant carrying it alone.
        test_name: "variant_edges",
        source_rel: "examples/sandbox-graduation/variant_edges.hew",
    },
    ParityCase {
        // A failing generator yields `Result` items and ends on its error.
        test_name: "failing_generators",
        source_rel: "examples/sandbox-graduation/failing_generators.hew",
    },
    ParityCase {
        // Failure edges: `?` and `return error` keep the same error, apply a
        // declared `From` and erase into `dyn Error`.
        test_name: "error_edges",
        source_rel: "examples/sandbox-graduation/error_edges.hew",
    },
    ParityCase {
        test_name: "hello_world",
        source_rel: "examples/playground/basics/hello_world.hew",
    },
    ParityCase {
        test_name: "fibonacci",
        source_rel: "examples/playground/basics/fibonacci.hew",
    },
    ParityCase {
        // Float add/sub/mul/neg through the type-directed f64.* opcode family.
        test_name: "float_arithmetic",
        source_rel: "examples/playground/basics/float_arithmetic.hew",
    },
    ParityCase {
        // Each f32 operation rounds immediately. Carrying the chain as f64 and
        // rounding only at the final cast would incorrectly print 16777218.
        test_name: "f32_arithmetic_precision",
        source_rel: "examples/sandbox-graduation/f32_arithmetic_precision.hew",
    },
    ParityCase {
        // Every bytes operation, including ranges that share the buffer.
        test_name: "bytes_ops",
        source_rel: "examples/sandbox-graduation/bytes_ops.hew",
    },
    ParityCase {
        // A store past the end faults and unwinds with the buffer intact.
        test_name: "bytes_set_bounds",
        source_rel: "examples/sandbox-graduation/bytes_set_bounds.hew",
    },
    ParityCase {
        // The same fault and unwind for a vector element store.
        test_name: "vec_set_bounds",
        source_rel: "examples/sandbox-graduation/vec_set_bounds.hew",
    },
    ParityCase {
        // A slice past the end faults on both engines instead of clamping.
        test_name: "slice_bounds",
        source_rel: "examples/sandbox-graduation/slice_bounds.hew",
    },
    ParityCase {
        // Float division and remainder (IEEE-754, never trap-on-zero).
        test_name: "float_division",
        source_rel: "examples/playground/basics/float_division.hew",
    },
    ParityCase {
        // Non-finite f64 equality: NaN never equal, ±Infinity compare by sign,
        // -0.0 == 0.0. `==` mirrors native `fcmp OEQ` and `!=` mirrors `fcmp UNE`.
        test_name: "float_nonfinite_compare",
        source_rel: "examples/playground/basics/float_nonfinite_compare.hew",
    },
    ParityCase {
        // Integer (checked i64.*) and float (f64.*) arithmetic in one program:
        // the emitter picks the opcode family per operand type.
        test_name: "mixed_numeric",
        source_rel: "examples/playground/basics/mixed_numeric.hew",
    },
    ParityCase {
        test_name: "function_composition",
        source_rel: "examples/playground/basics/higher_order_functions.hew",
    },
    ParityCase {
        test_name: "pattern_matching",
        source_rel: "examples/playground/types/pattern_matching.hew",
    },
    ParityCase {
        test_name: "collections",
        source_rel: "examples/playground/types/collections.hew",
    },
    ParityCase {
        test_name: "record_types",
        source_rel: "examples/playground/types/record_types.hew",
    },
    ParityCase {
        test_name: "structural_records",
        source_rel: "examples/playground/types/structural_bounds.hew",
    },
    ParityCase {
        test_name: "counter_actor",
        source_rel: "examples/playground/concurrency/counter_actor.hew",
    },
    ParityCase {
        test_name: "actor_pipeline",
        source_rel: "examples/playground/concurrency/actor_pipeline.hew",
    },
    ParityCase {
        test_name: "supervisor",
        source_rel: "examples/playground/concurrency/supervisor.hew",
        // Avoids supervisor_stop, which is native-only.
    },
    ParityCase {
        test_name: "traffic_light",
        source_rel: "examples/playground/machines/traffic_light.hew",
    },
    ParityCase {
        test_name: "stmt_if",
        source_rel: "examples/playground/basics/stmt_if.hew",
    },
    ParityCase {
        test_name: "stmt_match",
        source_rel: "examples/playground/basics/stmt_match.hew",
    },
    ParityCase {
        test_name: "stmt_if_let",
        source_rel: "examples/playground/basics/stmt_if_let.hew",
    },
    ParityCase {
        // Value-position if-let: the matched arm's value is joined on a result
        // local, so the expression yields that value, not unit.
        test_name: "if_let_value",
        source_rel: "examples/playground/basics/if_let_value.hew",
    },
    ParityCase {
        test_name: "arithmetic_operators",
        source_rel: "examples/playground/language/arithmetic_operators.hew",
        // Integer +,-,*,/,%, unary negate, and all six comparisons.
    },
    ParityCase {
        test_name: "array_indexing",
        source_rel: "examples/playground/language/array_indexing.hew",
        // Array literal, index read, `.len()`, and range-for over the length.
    },
    ParityCase {
        test_name: "string_slicing",
        source_rel: "examples/playground/language/string_slicing.hew",
        // String `.len()` and `.slice(start, end)`.
    },
    ParityCase {
        test_name: "while_loop",
        source_rel: "examples/playground/language/while_loop.hew",
        // `while` loop with a mutable accumulator.
    },
    ParityCase {
        test_name: "wildcard_match",
        source_rel: "examples/playground/language/wildcard_match.hew",
        // Enum dispatch with a catch-all `_` arm.
    },
    ParityCase {
        test_name: "match_guard_parity",
        source_rel: "examples/playground/language/match_guard.hew",
    },
    ParityCase {
        test_name: "match_guard_catch_all_fallthrough",
        source_rel: "examples/enums/match_guard_catch_all_fallthrough.hew",
    },
    ParityCase {
        // Fieldless-enum `==`/`!=`. The source lives outside the curated
        // playground set so the playground manifest is unaffected.
        test_name: "fieldless_enum_eq",
        source_rel: "examples/enums/run_colour_eq.hew",
    },
    ParityCase {
        // Structural `==`/`!=` on records and payload enums.
        test_name: "record_equality",
        source_rel: "examples/playground/types/record_equality.hew",
    },
    ParityCase {
        // `clone expr` is a deep copy: pushing to the original does not affect
        // the clone.
        test_name: "clone_value",
        source_rel: "examples/playground/basics/clone_value.hew",
    },
    ParityCase {
        // Compound assignment (`+=`, `-=`, `*=`, `/=`, `%=`) for i64 and f64.
        test_name: "compound_assign",
        source_rel: "examples/playground/language/compound_assign.hew",
    },
    ParityCase {
        // Non-finite f64 values render as the spec's float display rule
        // spells them, lowercase `inf`, `-inf` and `nan`, on both engines:
        // not JavaScript's `String(Infinity)`, which gives `Infinity` and
        // `NaN`.
        test_name: "f64_nonfinite_render",
        source_rel: "examples/playground/language/f64_nonfinite_render.hew",
    },
    ParityCase {
        // Finite f64 values follow the spec's float display rule on both
        // engines: six significant digits rounded with ties to even, trailing
        // zeros dropped, `-0` for negative zero, and exponent form when the
        // rounded exponent is below -4 or at least 6. JavaScript's `String()`
        // gives shortest round-trip digits with other thresholds, so the
        // sandbox VM's `renderF64` implements the rule rather than calling it.
        test_name: "f64_finite_render",
        source_rel: "examples/playground/language/f64_finite_render.hew",
    },
    ParityCase {
        // Tuples are anonymous records with positional fields _0, _1, …
        test_name: "tuple_values",
        source_rel: "examples/playground/types/tuple_values.hew",
    },
    ParityCase {
        // `==` on generic records and aggregates containing Vec<T>, compared
        // structurally after substituting the generic arguments.
        test_name: "generic_aggregate_eq",
        source_rel: "examples/playground/types/generic_aggregate_eq.hew",
    },
    ParityCase {
        // Option/Result predicates and extractors run their std source bodies
        // on both engines.
        test_name: "option_result_methods",
        source_rel: "examples/playground/types/option_result_methods.hew",
    },
    ParityCase {
        // f-string interpolation of i8/i16/i32, u8/u16/u32, u64, isize, usize
        // and char.
        test_name: "display_scalars",
        source_rel: "examples/playground/basics/display_scalars.hew",
    },
    ParityCase {
        // This suite compares against host-native `hew run`, whose supported
        // targets are 64-bit. A wasm32 build would truncate both values to zero.
        test_name: "pointer_width_native64",
        source_rel: "examples/sandbox-graduation/pointer_width_native64.hew",
    },
    ParityCase {
        // A `#[wire] type` with tagged fields runs as a plain record.
        test_name: "wire_types_declaration",
        source_rel: "examples/playground/types/wire_types.hew",
    },
    ParityCase {
        // Vec<T>::contains and the exclusive range slice v[start..end].
        test_name: "vec_operations",
        source_rel: "examples/playground/types/vec_operations.hew",
    },
    ParityCase {
        // The inclusive range slice v[start..=end].
        test_name: "vec_inclusive_slice",
        source_rel: "examples/playground/types/vec_inclusive_slice.hew",
    },
    ParityCase {
        // `rec.clone()` on a user record yields an independent deep copy.
        test_name: "record_clone",
        source_rel: "examples/playground/types/record_clone.hew",
    },
    ParityCase {
        // `(rec.f)(args)` calls the function stored in a record field indirectly.
        test_name: "fn_field_call",
        source_rel: "examples/playground/types/fn_field_call.hew",
    },
    ParityCase {
        // Vec<f64>::contains with NaN and ±Infinity uses f64 equality, so
        // [NaN].contains(NaN) is false.
        test_name: "vec_f64_nonfinite_contains",
        source_rel: "examples/playground/types/vec_f64_nonfinite_contains.hew",
    },
    ParityCase {
        test_name: "bool_not",
        source_rel: "examples/sandbox-graduation/bool_not.hew",
    },
    ParityCase {
        test_name: "scalar_match_int",
        source_rel: "examples/sandbox-graduation/scalar_match_int.hew",
    },
    ParityCase {
        test_name: "scalar_match_string",
        source_rel: "examples/sandbox-graduation/scalar_match_string.hew",
    },
    ParityCase {
        test_name: "bool_match",
        source_rel: "examples/sandbox-graduation/bool_match.hew",
    },
    ParityCase {
        test_name: "struct_functional_update",
        source_rel: "examples/sandbox-graduation/struct_functional_update.hew",
    },
    ParityCase {
        test_name: "struct_pattern_match",
        source_rel: "examples/sandbox-graduation/struct_pattern_match.hew",
    },
    ParityCase {
        test_name: "option_some_none",
        source_rel: "examples/sandbox-graduation/option_some_none.hew",
    },
    ParityCase {
        // A failing `var self` method hands its receiver back, from a local
        // and from a plain field beneath a capture: each defer, including one
        // in the method, sees the value as last written on both engines.
        test_name: "var_self_fault_defer",
        source_rel: "examples/sandbox-graduation/var_self_fault_defer.hew",
    },
    ParityCase {
        // `take()` is a `var self` std method: the value leaves the place and
        // `None` stays behind on both engines.
        test_name: "option_take",
        source_rel: "examples/sandbox-graduation/option_take.hew",
    },
    ParityCase {
        // Option, Result and iterator methods are std source bodies every
        // program sees without an import, chained through closures.
        test_name: "fluent_method_chains",
        source_rel: "examples/sandbox-graduation/fluent_method_chains.hew",
    },
    ParityCase {
        // Pushes, an indexed write and a field assignment on a `#[resource]`
        // record, held in a variable and in a closure's capture, take the
        // record apart around the field and rebuild it in place.
        test_name: "resource_field_collections",
        source_rel: "examples/sandbox-graduation/resource_field_collections.hew",
    },
    ParityCase {
        // Resources declared outside a loop and consumed inside it: whole and
        // field re-initialization each iteration, and a consume that breaks.
        test_name: "loop_consume_reinitialized",
        source_rel: "examples/sandbox-graduation/loop_consume_reinitialized.hew",
    },
    ParityCase {
        // Map and set inserts and removes on a closure's mutable capture
        // update the closure's own collection across calls on both engines.
        test_name: "capture_collections",
        source_rel: "examples/sandbox-graduation/capture_collections.hew",
    },
    ParityCase {
        test_name: "const_reference",
        source_rel: "examples/sandbox-graduation/const_reference.hew",
    },
    ParityCase {
        test_name: "logical_binary_operators",
        source_rel: "examples/sandbox-graduation/logical_binary_operators.hew",
    },
    ParityCase {
        test_name: "bitwise_binary_operators",
        source_rel: "examples/sandbox-graduation/bitwise_binary_operators.hew",
    },
    ParityCase {
        // `&`, `|` and `^` on bool evaluate both operands on both engines.
        test_name: "bool_bitwise",
        source_rel: "examples/sandbox-graduation/bool_bitwise.hew",
    },
    ParityCase {
        test_name: "compound_bitwise_assign",
        source_rel: "examples/sandbox-graduation/compound_bitwise_assign.hew",
    },
    ParityCase {
        test_name: "shift_out_of_range",
        source_rel: "examples/sandbox-graduation/shift_out_of_range.hew",
    },
    ParityCase {
        test_name: "struct_destructure_let",
        source_rel: "examples/sandbox-graduation/struct_destructure_let.hew",
    },
    ParityCase {
        test_name: "record_shorthand_destructure_let",
        source_rel: "examples/sandbox-graduation/record_shorthand_destructure_let.hew",
    },
    ParityCase {
        test_name: "nested_tuple_destructure_let",
        source_rel: "examples/sandbox-graduation/nested_tuple_destructure_let.hew",
    },
    ParityCase {
        // Wrapping ops at the overflow boundary: the VM truncates `&+`/`&-`/`&*`
        // to two's-complement 64 bits to match native.
        test_name: "wrapping_binary_operators",
        source_rel: "examples/sandbox-graduation/wrapping_binary_operators.hew",
    },
    ParityCase {
        // `.clone()` on Vec/String/Array/Slice: mutating the original leaves
        // the copy unaffected.
        test_name: "method_clone",
        source_rel: "examples/playground/types/method_clone.hew",
    },
    ParityCase {
        // `regex.Pattern::clone()`. Kept outside `examples/playground/`: the
        // browser analyzer cannot resolve `std::text::regex` FFI, so a
        // regex-importing fixture there would fail the analyzer smoke test.
        test_name: "regex_clone",
        source_rel: "examples/sandbox-graduation/regex_clone.hew",
    },
    ParityCase {
        // Array repeat evaluates value then count exactly once and clones the
        // value into every slot; casts cover width/sign/saturation/bool/char;
        // postfix-try covers Result and Option success plus early propagation.
        test_name: "trap_residual",
        source_rel: "examples/sandbox-graduation/trap_residual.hew",
    },
    ParityCase {
        test_name: "deferred_locals",
        source_rel: "examples/sandbox-graduation/deferred_locals.hew",
    },
];

const ERROR_PARITY_CASES: &[ParityCase] = &[
    ParityCase {
        test_name: "error_display",
        source_rel: "examples/sandbox-graduation/error_display.hew",
    },
    ParityCase {
        test_name: "failure_edges",
        source_rel: "examples/sandbox-graduation/failure_edges.hew",
    },
];

#[derive(Debug, Clone, Copy)]
struct ParityCase {
    #[cfg_attr(
        not(unix),
        expect(dead_code, reason = "read only by the unix-only VM parity tests")
    )]
    test_name: &'static str,
    source_rel: &'static str,
}

#[cfg(unix)]
#[derive(serde::Deserialize)]
enum BrowserCapability {
    #[serde(rename = "directoryRoots.read")]
    ReadDirectory,
    #[serde(rename = "directoryRoots.write")]
    WriteDirectory,
}

#[cfg(unix)]
#[derive(serde::Deserialize)]
struct CaseEnvironment {
    capability: Option<BrowserCapability>,
    id: String,
    source: PathBuf,
    vm_step_budget: Option<std::num::NonZeroU32>,
    #[serde(default)]
    vm_live: bool,
    #[serde(default = "default_timeout_seconds")]
    timeout_seconds: u64,
    #[serde(default)]
    argv: Vec<String>,
    #[serde(default)]
    env: BTreeMap<String, String>,
    #[serde(default)]
    engines: Vec<String>,
    #[serde(default)]
    workers: Vec<u32>,
    #[serde(default)]
    deterministic: Option<String>,
}

#[cfg(unix)]
fn default_timeout_seconds() -> u64 {
    RunLimits::DEFAULT.native_timeout.as_secs()
}

/// How a parity row runs: the sandbox's step budget and clock, and how long
/// the native program may take. A manifest case gets its own
/// `timeout_seconds`, the allowance every other engine gives it.
#[cfg(unix)]
#[derive(Clone, Copy)]
struct RunLimits {
    step_budget: Option<std::num::NonZeroU32>,
    live: bool,
    native_timeout: std::time::Duration,
}

#[cfg(unix)]
impl RunLimits {
    const DEFAULT: Self = Self {
        step_budget: None,
        live: false,
        native_timeout: std::time::Duration::from_mins(2),
    };
}

/// The environment a case's native run uses beside the sandbox: its
/// `[case.env]` and, for a case that names engines, the scheduler of its
/// driver row or else of its first threads row. The sandbox is deterministic,
/// so the driver is the closest native run.
#[cfg(unix)]
fn native_environment(case: &CaseEnvironment) -> BTreeMap<String, String> {
    let mut env = case.env.clone();
    if case.engines.iter().any(|engine| engine == "driver") {
        env.insert(
            "HEW_DETERMINISTIC".to_string(),
            case.deterministic.clone().unwrap_or_default(),
        );
    } else if let Some(workers) = case.workers.first() {
        env.insert("HEW_WORKERS".to_string(), workers.to_string());
    }
    env
}

#[cfg(unix)]
fn load_case_environments(root: &Path) -> Vec<CaseEnvironment> {
    #[derive(serde::Deserialize)]
    struct Manifest {
        #[serde(rename = "case")]
        cases: Vec<CaseEnvironment>,
    }

    let mut paths: Vec<_> = std::fs::read_dir(root.join("cases"))
        .expect("read core acceptance manifests")
        .map(|entry| entry.expect("core acceptance manifest entry").path())
        .filter(|path| {
            path.extension()
                .is_some_and(|extension| extension == "toml")
        })
        .collect();
    paths.sort();
    let mut environments = Vec::new();
    for path in paths {
        let text = std::fs::read_to_string(&path)
            .unwrap_or_else(|err| panic!("read {}: {err}", path.display()));
        let manifest: Manifest =
            toml::from_str(&text).unwrap_or_else(|err| panic!("parse {}: {err}", path.display()));
        for mut case in manifest.cases {
            case.source = root
                .join(&case.source)
                .canonicalize()
                .unwrap_or_else(|err| panic!("resolve source in {}: {err}", path.display()));
            environments.push(case);
        }
    }
    environments
}

#[cfg(unix)]
fn environment_for_source(
    cases: &[CaseEnvironment],
    source_path: &Path,
) -> BTreeMap<String, String> {
    let source = source_path.canonicalize().expect("resolve parity source");
    let mut matching = cases.iter().filter(|case| case.source == source);
    let Some(first) = matching.next() else {
        return BTreeMap::new();
    };
    let first_env = native_environment(first);
    for other in matching {
        assert_eq!(
            first_env,
            native_environment(other),
            "{} has conflicting core acceptance environments",
            source.display()
        );
    }
    first_env
}

#[cfg(unix)]
fn fixture_environment(source_path: &Path) -> BTreeMap<String, String> {
    static ENVIRONMENTS: OnceLock<Vec<CaseEnvironment>> = OnceLock::new();
    environment_for_source(
        ENVIRONMENTS
            .get_or_init(|| load_case_environments(&repo_root().join("tests/core-acceptance"))),
        source_path,
    )
}

/// Every WASI case must run in the VM or in the real browser harness
/// that supplies file handles. Read the harness inputs so stale entries
/// fail here too, without pinning a count of programs.
#[cfg(unix)]
#[test]
fn wasi_cases_have_a_browser_execution_path() {
    #[derive(serde::Deserialize)]
    struct Directories {
        read: Vec<String>,
        write: Vec<String>,
        failures: BTreeMap<String, String>,
    }

    let root = repo_root();
    let dirs: Directories = serde_json::from_str(
        &std::fs::read_to_string(root.join("hew-sandbox-vm/test/browser/directory-cases.json"))
            .expect("browser directory cases"),
    )
    .expect("browser directory manifest");
    let cases = load_case_environments(&root.join("tests/core-acceptance"));
    for case in &cases {
        let suite = match case.capability {
            Some(BrowserCapability::ReadDirectory) => &dirs.read,
            Some(BrowserCapability::WriteDirectory) => &dirs.write,
            None => continue,
        };
        assert!(
            suite.contains(&case.id),
            "{} requires its declared browser directory grant",
            case.id
        );
    }
    let mut browser = BTreeSet::new();
    for name in dirs
        .read
        .into_iter()
        .chain(dirs.write)
        .chain(dirs.failures.into_keys())
    {
        assert!(
            browser.insert(name.clone()),
            "duplicate browser case {name}"
        );
    }
    let ordinary: BTreeSet<_> = vm_cases()
        .into_iter()
        .map(|case| case.parity.test_name)
        .collect();
    let requires_handles: BTreeSet<_> = cases
        .into_iter()
        .filter(|case| case.engines.iter().any(|engine| engine == "wasi"))
        .map(|case| case.id)
        .filter(|id| !ordinary.contains(id.as_str()))
        .collect();
    assert_eq!(requires_handles, browser);
}

#[cfg(unix)]
#[test]
fn manifest_environment_reaches_native_execution_and_preserves_unconfigured_values() {
    ensure_native_toolchain();
    let root = tempfile::tempdir().expect("environment contract fixture");
    std::fs::create_dir(root.path().join("cases")).unwrap();
    let source = r#"import std.os;
fn main() {
    match os.env("HEW_WORKERS") { .Some(value) => println(value), .None => println("absent"), }
    match os.env("HEW_SEED") { .Some(value) => println(value), .None => println("absent"), }
}
"#;
    for name in ["configured", "unconfigured", "unregistered"] {
        std::fs::write(root.path().join(format!("{name}.hew")), source).unwrap();
    }
    std::fs::write(
        root.path().join("cases/configured.toml"),
        "[[case]]\nid = \"configured\"\nsource = \"configured.hew\"\n[case.env]\nHEW_WORKERS = \"1\"\n",
    )
    .unwrap();
    std::fs::write(
        root.path().join("cases/unconfigured.toml"),
        "[[case]]\nid = \"unconfigured\"\nsource = \"unconfigured.hew\"\n",
    )
    .unwrap();
    let cases = load_case_environments(root.path());
    for name in ["configured", "unconfigured", "unregistered"] {
        let path = root.path().join(format!("{name}.hew"));
        let environment = environment_for_source(&cases, &path);
        let output = run_native(&path, "", &environment, &[]);
        let workers = if name == "configured" {
            "1".to_string()
        } else {
            std::env::var("HEW_WORKERS").unwrap_or_else(|_| "absent".into())
        };
        assert!(output.status.success(), "{}", describe_output(&output));
        assert_eq!(
            String::from_utf8_lossy(&output.stdout),
            format!("{workers}\n{HEW_SEED}\n"),
            "{name}"
        );
        assert!(output.stderr.is_empty(), "{}", describe_output(&output));
    }
}

#[test]
fn sandbox_graduation_corpus_is_fully_covered() {
    let graduation_dir = repo_root().join("examples").join("sandbox-graduation");
    let expected: BTreeSet<PathBuf> = std::fs::read_dir(&graduation_dir)
        .unwrap_or_else(|err| {
            panic!(
                "failed to read sandbox graduation directory {}: {err}",
                graduation_dir.display()
            )
        })
        .map(|entry| {
            entry
                .unwrap_or_else(|err| panic!("failed to read sandbox graduation entry: {err}"))
                .path()
        })
        .filter(|path| path.extension().is_some_and(|extension| extension == "hew"))
        .collect();
    let actual: BTreeSet<PathBuf> = PARITY_CASES
        .iter()
        .chain(ERROR_PARITY_CASES)
        .filter_map(|case| {
            case.source_rel
                .strip_prefix("examples/sandbox-graduation/")
                .map(|source_rel| graduation_dir.join(source_rel))
        })
        .collect();

    assert_eq!(
        actual, expected,
        "every sandbox-graduation Hew source must have a native↔sandbox parity case"
    );
}

#[cfg(unix)]
#[test]
fn language_cohort_semaphore_leases_match_native() {
    set_test_hewpath();
    ensure_native_toolchain();
    assert_case(
        &ParityCase {
            test_name: "semaphore_leases",
            source_rel: "tests/vertical-slice/accept/semaphore_leases.hew",
        },
        "",
    );
}

#[cfg(unix)]
#[test]
fn language_cohort_semaphore_waits_match_native() {
    set_test_hewpath();
    ensure_native_toolchain();
    let case = ParityCase {
        test_name: "semaphore_owned_waits",
        source_rel: "tests/vertical-slice/accept/semaphore_owned_waits.hew",
    };
    let (native, sandbox) =
        case_outputs_with_inputs(&case, "", hew_compile::SourceSet::in_memory());
    for output in [&native, &sandbox] {
        assert!(
            output.status.success() && output.stderr.is_empty(),
            "{}",
            describe_output(output)
        );
    }
    assert_stdout_parity(&case, &native, &sandbox);
    assert_exact_stdout(&case, &native);
}

/// A core-acceptance case that names the `vm` engine.
#[cfg(unix)]
struct VmCase {
    parity: ParityCase,
    limits: RunLimits,
    environment: BTreeMap<String, String>,
    argv: Vec<String>,
    stdout: String,
    exit: i32,
    reports: Option<String>,
}

// Deferred actions, recovered scopes and `var self` receivers settle moved
// values, refill seats and close resources in the same order on both targets.
#[cfg(unix)]
#[test]
fn deferred_ownership_matches_native() {
    set_test_hewpath();
    ensure_native_toolchain();
    for case in [
        ParityCase {
            test_name: "defer-runs-loops-and-var-self-calls",
            source_rel: "tests/core-acceptance/cases/defer-runs-loops-and-var-self-calls.hew",
        },
        ParityCase {
            test_name: "defer-settles-moved-values",
            source_rel: "tests/core-acceptance/cases/defer-settles-moved-values.hew",
        },
        ParityCase {
            test_name: "var-self-defer-writes-receiver",
            source_rel: "tests/core-acceptance/cases/var-self-defer-writes-receiver.hew",
        },
        ParityCase {
            test_name: "var-self-loop-and-match-exits",
            source_rel: "tests/core-acceptance/cases/var-self-loop-and-match-exits.hew",
        },
        ParityCase {
            test_name: "actor-field-moves-and-refills",
            source_rel: "tests/core-acceptance/cases/actor-field-moves-and-refills.hew",
        },
        ParityCase {
            test_name: "actor-field-empty-on-some-paths",
            source_rel: "tests/core-acceptance/cases/actor-field-empty-on-some-paths.hew",
        },
        ParityCase {
            test_name: "actor-field-scrutinee-take",
            source_rel: "tests/core-acceptance/cases/actor-field-scrutinee-take.hew",
        },
        ParityCase {
            test_name: "var-self-field-empty-on-some-paths",
            source_rel: "tests/core-acceptance/cases/var-self-field-empty-on-some-paths.hew",
        },
        ParityCase {
            test_name: "temporaries-end-with-their-statement",
            source_rel: "tests/core-acceptance/cases/temporaries-end-with-their-statement.hew",
        },
        ParityCase {
            test_name: "borrowed-temporary-outlives-its-statement",
            source_rel: "tests/core-acceptance/cases/borrowed-temporary-outlives-its-statement.hew",
        },
        ParityCase {
            test_name: "defer-refill-settles-before-failing-step",
            source_rel: "tests/core-acceptance/cases/defer-refill-settles-before-failing-step.hew",
        },
        ParityCase {
            test_name: "loop-refill-settles-each-iteration",
            source_rel: "tests/core-acceptance/cases/loop-refill-settles-each-iteration.hew",
        },
        ParityCase {
            test_name: "var-self-call-on-collection-element",
            source_rel: "tests/core-acceptance/cases/var-self-call-on-collection-element.hew",
        },
        ParityCase {
            test_name: "var-self-element-handback-on-failure",
            source_rel: "tests/core-acceptance/cases/var-self-element-handback-on-failure.hew",
        },
        ParityCase {
            test_name: "var-self-element-handback-nested-path",
            source_rel: "tests/core-acceptance/cases/var-self-element-handback-nested-path.hew",
        },
        ParityCase {
            test_name: "var-self-element-handback-heap-owning",
            source_rel: "tests/core-acceptance/cases/var-self-element-handback-heap-owning.hew",
        },
        ParityCase {
            test_name: "var-self-element-handback-in-defer-and-loop",
            source_rel:
                "tests/core-acceptance/cases/var-self-element-handback-in-defer-and-loop.hew",
        },
        ParityCase {
            test_name: "var-self-element-handback-writeback-roots",
            source_rel: "tests/core-acceptance/cases/var-self-element-handback-writeback-roots.hew",
        },
        ParityCase {
            test_name: "generic-var-parameter-replaced-or-consumed",
            source_rel:
                "tests/core-acceptance/cases/generic-var-parameter-replaced-or-consumed.hew",
        },
        ParityCase {
            test_name: "actor-state-tuple-element-and-sibling-loans",
            source_rel:
                "tests/core-acceptance/cases/actor-state-tuple-element-and-sibling-loans.hew",
        },
        ParityCase {
            test_name: "for-walk-hold-ends-with-the-loop",
            source_rel: "tests/core-acceptance/cases/for-walk-hold-ends-with-the-loop.hew",
        },
        ParityCase {
            test_name: "actor-method-disjoint-field-arguments",
            source_rel: "tests/core-acceptance/cases/actor-method-disjoint-field-arguments.hew",
        },
    ] {
        assert_case(&case, "");
    }
}

// Temporaries end with their statement or condition in reverse creation
// order, and a conditional path releases its own where the paths meet.
#[cfg(unix)]
#[test]
fn evaluation_temporaries_match_native() {
    set_test_hewpath();
    ensure_native_toolchain();
    for case in [
        ParityCase {
            test_name: "temporaries-reverse-statement-order",
            source_rel: "tests/core-acceptance/cases/temporaries-reverse-statement-order.hew",
        },
        ParityCase {
            test_name: "while-condition-temporaries",
            source_rel: "tests/core-acceptance/cases/while-condition-temporaries.hew",
        },
        ParityCase {
            test_name: "conditional-path-temporaries",
            source_rel: "tests/core-acceptance/cases/conditional-path-temporaries.hew",
        },
        ParityCase {
            test_name: "if-condition-temporaries",
            source_rel: "tests/core-acceptance/cases/if-condition-temporaries.hew",
        },
        ParityCase {
            test_name: "temporaries-close-fault-order",
            source_rel: "tests/core-acceptance/cases/temporaries-close-fault-order.hew",
        },
    ] {
        assert_case(&case, "");
    }
}

// A pattern borrows the enum it tests and an arm that binds a payload by value
// takes it, so both targets close each resource once, where the arm took it or
// where its owner ends.
#[cfg(unix)]
#[test]
fn match_reads_match_native() {
    set_test_hewpath();
    ensure_native_toolchain();
    for case in [
        ParityCase {
            test_name: "match-borrows-scrutinee",
            source_rel: "tests/core-acceptance/cases/match-borrows-scrutinee.hew",
        },
        ParityCase {
            test_name: "generic-match-borrows-scrutinee",
            source_rel: "tests/core-acceptance/cases/generic-match-borrows-scrutinee.hew",
        },
    ] {
        assert_case(&case, "");
    }
}

#[cfg(unix)]
fn vm_cases() -> Vec<VmCase> {
    let root = repo_root().join("tests/core-acceptance");
    let mut cases = Vec::new();
    for id in hew_testutil::core_cases::engine_cases(repo_root(), "vm") {
        let path = root.join("cases").join(id).with_extension("toml");
        let text = std::fs::read_to_string(&path)
            .unwrap_or_else(|err| panic!("read {}: {err}", path.display()));
        let manifest: toml::Value =
            toml::from_str(&text).unwrap_or_else(|err| panic!("parse {}: {err}", path.display()));
        let case = &manifest["case"][0];
        let environment: CaseEnvironment = case
            .clone()
            .try_into()
            .unwrap_or_else(|err| panic!("{}: {err}", path.display()));
        let expected = &case["expected"];
        let leak = |text: &str| -> &'static str { Box::leak(text.to_owned().into_boxed_str()) };
        let source = case["source"].as_str().expect("source path");
        cases.push(VmCase {
            parity: ParityCase {
                test_name: leak(case["id"].as_str().expect("case id")),
                source_rel: leak(&format!("tests/core-acceptance/{source}")),
            },
            environment: native_environment(&environment),
            limits: RunLimits {
                step_budget: environment.vm_step_budget,
                live: environment.vm_live,
                native_timeout: std::time::Duration::from_secs(environment.timeout_seconds),
            },
            argv: environment.argv,
            stdout: match expected.get("stdout_file") {
                Some(file) => {
                    std::fs::read_to_string(root.join(file.as_str().expect("stdout_file path")))
                        .expect("shared expected output")
                }
                None => expected["stdout"]
                    .as_str()
                    .expect("expected stdout")
                    .to_owned(),
            },
            exit: i32::try_from(expected["exit"].as_integer().expect("expected exit"))
                .expect("exit status"),
            reports: expected
                .get("reports")
                .and_then(toml::Value::as_str)
                .map(str::to_owned),
        });
    }
    cases
}

/// Fixture projects ship their sibling modules with the entry point.
/// Single-file cases in the shared cases directory remain isolated.
#[cfg(unix)]
fn vm_case_inputs(case: &ParityCase) -> hew_compile::SourceSet {
    let mut inputs = hew_compile::SourceSet::in_memory();
    let source = Path::new(case.source_rel);
    if source.starts_with("tests/core-acceptance/fixtures") {
        let project = repo_root().join(source.parent().expect("fixture directory"));
        for entry in std::fs::read_dir(project).expect("read fixture project") {
            let entry = entry.expect("fixture module");
            let path = entry.path();
            if path.extension().is_some_and(|ext| ext == "hew")
                && path.file_name() != source.file_name()
                && entry.file_type().expect("fixture type").is_file()
            {
                inputs.insert(
                    entry.file_name(),
                    std::fs::read_to_string(path).expect("read module"),
                );
            }
        }
        return inputs;
    }
    // A case beside others imports only the modules it names.
    let directory = repo_root().join(source.parent().expect("case directory"));
    let text = std::fs::read_to_string(repo_root().join(source)).expect("read case");
    for (item, _) in hew_parser::parse(&text).program.items {
        let hew_parser::ast::Item::Import(import) = item else {
            continue;
        };
        let module = import
            .path
            .segments
            .iter()
            .map(|(name, _)| name.to_string())
            .collect::<PathBuf>()
            .with_extension("hew");
        if let Ok(text) = std::fs::read_to_string(directory.join(&module)) {
            inputs.insert(module, text);
        }
    }
    inputs
}

/// Run every case of one shard natively and in the sandbox VM: the two agree
/// on exit, stdout and stderr, and the native run is what the manifest says.
/// The few cases with a step budget of their own take as long as all the others
/// together, so they have shards of their own, which pull requests leave to
/// main unless they change the VM.
#[cfg(unix)]
fn assert_vm_shard(long: bool, shard: usize, shards: usize) {
    set_test_hewpath();
    ensure_native_toolchain();
    let mut failures = Vec::new();
    let mut ran = 0;
    let cases = vm_cases()
        .into_iter()
        .filter(|case| case.limits.step_budget.is_some() == long);
    for case in cases.skip(shard).step_by(shards) {
        ran += 1;
        let outcome = std::panic::catch_unwind(|| {
            let (native, sandbox) = case_outputs_in(
                &case.parity,
                "",
                vm_case_inputs(&case.parity),
                &case.environment,
                &case.argv,
                case.limits,
            );
            assert_exit_code_parity(&case.parity, &native, &sandbox);
            assert_stdout_parity(&case.parity, &native, &sandbox);
            assert_stderr_parity(&case.parity, &native, &sandbox);
            assert_eq!(
                String::from_utf8_lossy(&native.stdout),
                case.stdout,
                "{} stdout differs from its manifest",
                case.parity.test_name
            );
            assert_eq!(
                native.status.code(),
                Some(case.exit),
                "{} exit differs from its manifest",
                case.parity.test_name
            );
            if let Some(reports) = &case.reports {
                assert_eq!(
                    hew_testutil::program_end_reports(&String::from_utf8_lossy(&sandbox.stderr)),
                    *reports,
                    "{} sandbox reports differ from its manifest",
                    case.parity.test_name
                );
            }
        });
        if outcome.is_err() {
            failures.push(case.parity.test_name);
        }
    }
    assert!(ran > 0, "shard {shard} of {shards} selected no case");
    assert!(
        failures.is_empty(),
        "sandbox rows differ from their manifests: {}",
        failures.join(", ")
    );
}

#[cfg(unix)]
macro_rules! vm_shards {
    ($long:literal, $shards:literal: $($name:ident = $index:literal),* $(,)?) => {
        $(
            #[test]
            fn $name() {
                assert_vm_shard($long, $index, $shards);
            }
        )*
    };
}

// Every core-acceptance case that names the `vm` engine runs in one of these.
#[cfg(unix)]
vm_shards!(
    false, 8:
    vm_manifest_shard_0 = 0,
    vm_manifest_shard_1 = 1,
    vm_manifest_shard_2 = 2,
    vm_manifest_shard_3 = 3,
    vm_manifest_shard_4 = 4,
    vm_manifest_shard_5 = 5,
    vm_manifest_shard_6 = 6,
    vm_manifest_shard_7 = 7,
);

#[cfg(unix)]
vm_shards!(
    true, 6:
    vm_long_shard_0 = 0,
    vm_long_shard_1 = 1,
    vm_long_shard_2 = 2,
    vm_long_shard_3 = 3,
    vm_long_shard_4 = 4,
    vm_long_shard_5 = 5,
);

#[cfg(unix)]
#[test]
fn crash_reports_match_native() {
    assert_crash_reports(&[
        (
            "actor-crash-names-running-handler",
            "tests/core-acceptance/cases/actor-crash-names-running-handler.hew",
            &[
                "hew:   in actor Reader#1 handler Reader.read",
                "hew:   in actor Closer#2",
            ][..],
        ),
        (
            "actor-one-way-failure-text",
            "tests/core-acceptance/cases/actor-one-way-failure-text.hew",
            &[
                "hew:   in actor Finder#2 handler Finder.find",
                "hew:   in actor Locker#3 handler Locker.lock",
                "hew:   in actor Plain#4 handler Plain.run",
            ][..],
        ),
        (
            "crash-report-names-construction",
            "tests/core-acceptance/cases/crash-report-names-construction.hew",
            &[
                "hew:   in actor Plain#1 handler Plain.make",
                "hew:   in actor Rooted#2 handler Rooted.make",
            ][..],
        ),
        (
            "crash-report-names-init",
            "tests/core-acceptance/cases/crash-report-names-init.hew",
            &[
                "hew:   in actor Plain#1 handler Plain.make",
                "hew:   in actor Rooted#3 handler Rooted.make",
            ][..],
        ),
    ]);
}

#[cfg(unix)]
#[test]
fn supervised_crash_reports_match_native() {
    assert_crash_reports(&[
        (
            "crash-report-names-state-close",
            "tests/core-acceptance/cases/crash-report-names-state-close.hew",
            &[
                "hew:   in actor Holder#2",
                "hew:   in actor Holder#3",
                "hew:   supervised as Tree#4/holder",
            ][..],
        ),
        (
            "crash-report-names-supervised-role",
            "tests/core-acceptance/cases/crash-report-names-supervised-role.hew",
            &[
                "hew:   in actor Member#3 handler Member.fail",
                "hew:   supervised as Team#2/members[1]",
                "hew:   in actor Maker#4 handler Maker.make",
                "hew:   supervised as Crew#6/maker",
                "hew:   in actor Closer#5",
                "hew:   supervised as Crew#6/closer",
            ][..],
        ),
        (
            "crash-report-names-replaced-incarnation",
            "tests/core-acceptance/cases/crash-report-names-replaced-incarnation.hew",
            &[
                "hew:   in actor Holder#1 handler Holder.fail",
                "hew:   supervised as Tree#2/holder",
                "hew:   in actor Holder#3",
                "hew:   supervised as Tree#2/holder",
                "hew:   restarted from actor #1",
            ][..],
        ),
        (
            "crash-report-names-replacement",
            "tests/core-acceptance/cases/crash-report-names-replacement.hew",
            &[
                "hew:   in actor Worker#2 handler Worker.fail",
                "hew:   supervised as Root#4/Inner#3/worker",
                "hew:   supervised as Root#4/Inner#3/worker",
                "hew:   in actor Worker#8 handler Worker.fail",
                "hew:   supervised as Root#10/Inner#9/worker",
                "hew:   supervised as Root#10/Inner/worker",
                "hew:   in actor Worker#15 handler Worker.fail",
                "hew:   supervised as Root#17/Inner#16/worker",
                "hew:   supervised as Root#17/Inner#16/worker",
            ][..],
        ),
    ]);
}

/// Check that both engines report each program's crashes in the same words,
/// and name the actors and roles in `expected`.
#[cfg(unix)]
fn assert_crash_reports(cases: &[(&'static str, &'static str, &[&str])]) {
    set_test_hewpath();
    ensure_native_toolchain();
    for &(test_name, source_rel, expected) in cases {
        let case = ParityCase {
            test_name,
            source_rel,
        };
        let (native, sandbox) =
            case_outputs_with_inputs(&case, "", hew_compile::SourceSet::in_memory());
        assert_exit_code_parity(&case, &native, &sandbox);
        assert_stdout_parity(&case, &native, &sandbox);
        assert_stderr_parity(&case, &native, &sandbox);
        let stderr = String::from_utf8_lossy(&native.stderr);
        let contexts: Vec<&str> = stderr
            .lines()
            .filter(|line| {
                ["in actor ", "supervised as ", "restarted from "]
                    .iter()
                    .any(|detail| {
                        line.strip_prefix("hew:   ")
                            .is_some_and(|rest| rest.starts_with(detail))
                    })
            })
            .collect();
        assert_eq!(contexts, expected, "{stderr}");
    }
}

#[cfg(unix)]
#[test]
fn playground_sources_match_native() {
    set_test_hewpath();
    ensure_native_toolchain();

    let mut failures = Vec::new();
    for case in PARITY_CASES {
        if std::panic::catch_unwind(|| assert_case(case, "")).is_err() {
            failures.push(case.test_name);
        }
    }
    assert!(
        failures.is_empty(),
        "playground parity failed: {}",
        failures.join(", ")
    );
}

#[cfg(unix)]
#[test]
fn actor_completion_ring_reports_failure_without_deadlocking() {
    set_test_hewpath();
    ensure_native_toolchain();
    let case = ParityCase {
        test_name: "actor_same_type_completion_ring",
        source_rel: "tests/core-acceptance/cases/actor-same-type-completion-ring.hew",
    };
    let (native, sandbox) =
        case_outputs_with_inputs(&case, "", hew_compile::SourceSet::in_memory());
    // Either handler can close the cycle. Its peer may observe the trap or
    // the actor's subsequent death; the caller must still finish with a fault.
    for output in [&native, &sandbox] {
        assert_eq!(output.status.code(), Some(1), "{}", describe_output(output));
        assert_eq!(
            output.stdout,
            b"trapped\ndone\n",
            "{}",
            describe_output(output)
        );
        assert!(
            String::from_utf8_lossy(&output.stderr).contains("UserPanic (212)"),
            "{}",
            describe_output(output)
        );
    }
}

#[cfg(unix)]
#[test]
fn full_width_supervisor_restart_budgets_match_native() {
    set_test_hewpath();
    ensure_native_toolchain();
    let (native, sandbox) = case_outputs_with_inputs(
        &ParityCase {
            test_name: "full_width_supervisor_restart_budgets",
            source_rel: "hew-wasm/tests/fixtures/supervisor-restart-budget.hew",
        },
        "",
        hew_compile::SourceSet::in_memory(),
    );
    for output in [&native, &sandbox] {
        assert!(output.status.success(), "{}", describe_output(output));
        assert_eq!(output.stdout, b"1\n1\n", "{}", describe_output(output));
    }
}

#[cfg(unix)]
#[test]
fn collection_aliases_match_native() {
    assert_core_acceptance_trace(
        "collection-shared-counts",
        "tests/core-acceptance/cases/collection-shared-counts.hew",
        include_str!("../../tests/core-acceptance/cases/collection-shared-counts.toml"),
    );
    assert_core_acceptance_trace(
        "collection-shared-alias",
        "tests/core-acceptance/cases/collection-shared-alias.hew",
        include_str!("../../tests/core-acceptance/cases/collection-shared-alias.toml"),
    );
}

#[cfg(unix)]
#[test]
fn physical_release_order_matches_native() {
    assert_core_acceptance_trace(
        "physical-release-order",
        "tests/core-acceptance/cases/physical-release-order.hew",
        include_str!("../../tests/core-acceptance/cases/physical-release-order.toml"),
    );
}

#[cfg(unix)]
#[test]
fn aggregate_close_after_suspension_reports_authored_panic() {
    set_test_hewpath();
    ensure_native_toolchain();
    let case = ParityCase {
        test_name: "suspending-close-panic",
        source_rel: "hew-wasm/tests/fixtures/suspending-close-panic.hew",
    };
    let (native, sandbox) =
        case_outputs_with_inputs(&case, "", hew_compile::SourceSet::in_memory());
    for output in [&native, &sandbox] {
        assert_eq!(output.status.code(), Some(1), "{}", describe_output(output));
        assert!(output.stdout.is_empty(), "{}", describe_output(output));
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(stderr.contains("UserPanic (212)"), "{stderr}");
        assert!(stderr.contains("child close panicked"), "{stderr}");
        assert!(
            !stderr.contains("ownership was already transferred"),
            "{stderr}"
        );
    }
    assert_stderr_parity(&case, &native, &sandbox);
}

#[cfg(unix)]
#[test]
fn mailbox_coalesce_key_equality_matches_native() {
    assert_core_acceptance_trace(
        "mailbox-coalesce-key-equality",
        "tests/core-acceptance/cases/mailbox-coalesce-key-equality.hew",
        include_str!("../../tests/core-acceptance/cases/mailbox-coalesce-key-equality.toml"),
    );
}

#[cfg(unix)]
fn assert_core_acceptance_trace(test_name: &'static str, source_rel: &'static str, manifest: &str) {
    set_test_hewpath();
    ensure_native_toolchain();
    let manifest: toml::Value = toml::from_str(manifest).expect("core acceptance manifest");
    let case = ParityCase {
        test_name,
        source_rel,
    };
    let (native, sandbox) =
        case_outputs_with_inputs(&case, "", hew_compile::SourceSet::in_memory());
    let expected = &manifest["case"][0]["expected"];
    let exit = i32::try_from(expected["exit"].as_integer().unwrap()).unwrap();
    let stdout = expected["stdout"].as_str().unwrap().as_bytes();
    for output in [&native, &sandbox] {
        assert_eq!(
            output.status.code(),
            Some(exit),
            "{}",
            describe_output(output)
        );
        assert_eq!(output.stdout, stdout, "{}", describe_output(output));
    }
    assert_stderr_parity(&case, &native, &sandbox);
}

#[cfg(unix)]
#[test]
fn authored_error_sources_match_native() {
    set_test_hewpath();
    ensure_native_toolchain();
    for case in ERROR_PARITY_CASES {
        assert_case(case, "");
    }
}

#[cfg(unix)]
#[test]
fn qualified_record_bindings_match_native() {
    set_test_hewpath();
    ensure_native_toolchain();
    let mut inputs = hew_compile::SourceSet::in_memory();
    inputs.insert(
        "qualified_record_support/models.hew",
        include_str!("../../tests/core-acceptance/cases/qualified_record_support/models.hew"),
    );
    assert_case_with_inputs(
        &ParityCase {
            test_name: "qualified-record-bindings",
            source_rel: "tests/core-acceptance/cases/qualified-record-bindings.hew",
        },
        "",
        inputs,
    );
}

#[cfg(unix)]
#[test]
fn http_codec_identity_and_hardening_match_native() {
    set_test_hewpath();
    ensure_native_toolchain();
    for case in [
        ParityCase {
            test_name: "http_codec_module_identity",
            source_rel: "tests/core-acceptance/cases/std-two-file-module-identity.hew",
        },
        ParityCase {
            test_name: "http_codec_hardening",
            source_rel: "examples/net/await_http_codec_hardening.hew",
        },
    ] {
        assert_case(&case, "");
    }
}

/// Standard input reaches both engines as the same bytes: the VM serves the
/// stdin line read that native suspends on, with line endings, an empty line
/// and the unterminated tail intact.
#[cfg(unix)]
#[test]
fn stdin_reads_match_native() {
    set_test_hewpath();
    ensure_native_toolchain();

    let case = ParityCase {
        test_name: "stdin_lines",
        source_rel: "hew-wasm/tests/fixtures/stdin_lines.hew",
    };
    assert_case(&case, "alpha\r\n\nbeta\r\ngamma");
}

/// Two tasks reading standard input at once each take one line, and a later
/// read to the end takes the rest, in both engines.
#[cfg(unix)]
#[test]
fn concurrent_stdin_reads_match_native() {
    set_test_hewpath();
    ensure_native_toolchain();

    let case = ParityCase {
        test_name: "stdin_concurrent",
        source_rel: "hew-wasm/tests/fixtures/stdin_concurrent.hew",
    };
    assert_case(&case, "one\ntwo\nthree\nfour");
}

/// Signed division and remainder of the minimum by -1 at every width, as an
/// operator and a compound assignment: both engines print the line before it,
/// then report `SignedMinDivNegOne` rather than an overflow or a zero
/// remainder, including from an actor handler and through deferred cleanup.
/// The neighbouring operations stay on the normal path.
#[cfg(unix)]
#[test]
fn signed_min_div_neg_one_matches_native() {
    const TRAPPING: &[ParityCase] = &[
        ParityCase {
            test_name: "div_i8",
            source_rel: "hew-wasm/tests/fixtures/signed_min_div/div_i8.hew",
        },
        ParityCase {
            test_name: "div_i16",
            source_rel: "hew-wasm/tests/fixtures/signed_min_div/div_i16.hew",
        },
        ParityCase {
            test_name: "div_i32",
            source_rel: "hew-wasm/tests/fixtures/signed_min_div/div_i32.hew",
        },
        ParityCase {
            test_name: "div_i64",
            source_rel: "hew-wasm/tests/fixtures/signed_min_div/div_i64.hew",
        },
        ParityCase {
            test_name: "rem_i8",
            source_rel: "hew-wasm/tests/fixtures/signed_min_div/rem_i8.hew",
        },
        ParityCase {
            test_name: "rem_i16",
            source_rel: "hew-wasm/tests/fixtures/signed_min_div/rem_i16.hew",
        },
        ParityCase {
            test_name: "rem_i32",
            source_rel: "hew-wasm/tests/fixtures/signed_min_div/rem_i32.hew",
        },
        ParityCase {
            test_name: "rem_i64",
            source_rel: "hew-wasm/tests/fixtures/signed_min_div/rem_i64.hew",
        },
        ParityCase {
            test_name: "assign_div_i32",
            source_rel: "hew-wasm/tests/fixtures/signed_min_div/assign_div_i32.hew",
        },
        ParityCase {
            test_name: "assign_rem_i16",
            source_rel: "hew-wasm/tests/fixtures/signed_min_div/assign_rem_i16.hew",
        },
    ];
    set_test_hewpath();
    ensure_native_toolchain();

    for case in TRAPPING {
        let name = case.test_name;
        let (native, sandbox) =
            case_outputs_with_inputs(case, "", hew_compile::SourceSet::in_memory());
        assert_eq!(
            comparable_stderr(&String::from_utf8_lossy(&native.stderr)),
            ["hew: failure: SignedMinDivNegOne (203)", ""],
            "{name} native failure"
        );
        assert_eq!(String::from_utf8_lossy(&native.stdout), "start\n", "{name}");
        assert_exit_code_parity(case, &native, &sandbox);
        assert_stdout_parity(case, &native, &sandbox);
        assert_stderr_parity(case, &native, &sandbox);
    }

    // The fault crosses an actor handler, whose caller sees the failure and
    // carries on, and unwinds through deferred cleanup in two frames.
    for case in [
        ParityCase {
            test_name: "signed_min_div_actor_rem_i8",
            source_rel: "hew-wasm/tests/fixtures/signed_min_div/actor_rem_i8.hew",
        },
        ParityCase {
            test_name: "signed_min_div_defer_div_i64",
            source_rel: "hew-wasm/tests/fixtures/signed_min_div/defer_div_i64.hew",
        },
    ] {
        assert_case(&case, "");
    }
    assert_case(
        &ParityCase {
            test_name: "signed_min_div_neighbours",
            source_rel: "hew-wasm/tests/fixtures/signed_min_div/neighbours.hew",
        },
        "",
    );
}

#[cfg(unix)]
#[test]
fn identity_w7_record_resource_does_not_join_runtime_admission() {
    set_test_hewpath();
    ensure_native_toolchain();

    // The root record renders like the runtime admission record, while both
    // programs perform the same actor request and print the same answer.
    for case in [
        ParityCase {
            test_name: "identity_w7_sandbox",
            source_rel: "hew-wasm/tests/fixtures/identity_w7_sandbox.hew",
        },
        ParityCase {
            test_name: "identity_w7_sandbox_control",
            source_rel: "hew-wasm/tests/fixtures/identity_w7_sandbox_control.hew",
        },
    ] {
        assert_case(&case, "");
    }
}

#[cfg(unix)]
fn assert_case(case: &ParityCase, stdin: &str) {
    assert_case_with_inputs(case, stdin, hew_compile::SourceSet::in_memory());
}

#[cfg(unix)]
#[test]
fn selective_self_imports_match_native() {
    set_test_hewpath();
    ensure_native_toolchain();
    let root = repo_root().join("tests/core-acceptance/fixtures/selective-self");
    let mut inputs = hew_compile::SourceSet::in_memory();
    for path in ["pool.hew", "portable.hew"] {
        inputs.insert(path, std::fs::read_to_string(root.join(path)).unwrap());
    }
    assert_case_with_inputs(
        &ParityCase {
            test_name: "selective_self",
            source_rel: "tests/core-acceptance/fixtures/selective-self/main.hew",
        },
        "",
        inputs,
    );
}

#[cfg(unix)]
#[test]
fn quoted_file_import_aliases_match_native() {
    set_test_hewpath();
    ensure_native_toolchain();
    let mut inputs = hew_compile::SourceSet::in_memory();
    inputs.insert(
        "codecs/rle.hew",
        include_str!("../../tests/core-acceptance/fixtures/file-import-alias/codecs/rle.hew"),
    );
    assert_case_with_inputs(
        &ParityCase {
            test_name: "file_import_alias_same_source",
            source_rel: "tests/core-acceptance/fixtures/file-import-alias/same_source.hew",
        },
        "",
        inputs,
    );
}

#[cfg(unix)]
#[test]
fn contextual_macros_native_and_vm() {
    let source = "macro add { ($x:expr) => expr { $x + 1 } } fn main() { println(add!(2)); }";
    let expanded = hew_wasm::expand_macro(source, Some(source.find("add!(2)").unwrap()))
        .expect("browser macro expansion");
    assert!(expanded.contains("2 + 1"), "{expanded}");
    let whole = hew_wasm::expand_macro(source, None).expect("browser whole-document expansion");
    assert!(whole.contains("fn main()"), "{whole}");
    assert!(whole.contains("2 + 1"), "{whole}");
    assert!(!whole.contains("add!"), "{whole}");
    set_test_hewpath();
    ensure_native_toolchain();
    let mut inputs = hew_compile::SourceSet::in_memory();
    inputs.insert(
        "contextual_macros_support.hew",
        include_str!("../../tests/core-acceptance/cases/contextual_macros_support.hew"),
    );
    inputs.insert(
        "contextual_macros_library.hew",
        include_str!("../../tests/core-acceptance/cases/contextual_macros_library.hew"),
    );
    assert_case_with_inputs(
        &ParityCase {
            test_name: "contextual_macros",
            source_rel: "tests/core-acceptance/cases/contextual-macros.hew",
        },
        "",
        inputs,
    );
}

#[cfg(unix)]
#[test]
fn attribute_macros_native_and_vm() {
    set_test_hewpath();
    ensure_native_toolchain();
    let mut inputs = hew_compile::SourceSet::in_memory();
    inputs.insert(
        "attribute_macros_library.hew",
        include_str!("../../tests/core-acceptance/cases/attribute_macros_library.hew"),
    );
    assert_case_with_inputs(
        &ParityCase {
            test_name: "attribute_macros",
            source_rel: "tests/core-acceptance/cases/attribute-macros.hew",
        },
        "",
        inputs,
    );
    for (source, expected) in [
        ("#[missing(1 + call(2), [3, 4])] fn f() {} fn main() {}", "E_UNKNOWN_ATTRIBUTE"),
        ("#[missing] type T {} fn main() {}", "E_UNKNOWN_ATTRIBUTE"),
        ("macro m { #[()] $f:fn => expr { 1 } } fn main() {}", "E_MACRO_BAD_CATEGORY"),
        ("macro m { #[()] $f:fn => items { fn other() {} } } fn main() {}", "E_MACRO_NAME_CARRIER"),
        ("macro m { #[()] $f:fn => items { fn $f.name() { loop { $f.body; break; } } } } fn main() {}", "E_MACRO_BODY_PLACEMENT"),
        ("macro m { #[()] $f:fn fails => items { $f } } #[m] fn f() {} fn main() {}", "expected a fallible function"),
        ("macro test { () => expr { 1 } } fn main() {}", "E_MACRO_RESERVED_NAME"),
        ("macro m { #[()] $f:fn => items { $f } } actor A { #[m] receive fn f() {} } fn main() {}", "E_ATTRIBUTE_MACRO_POSITION"),
    ] {
        let analysis = hew_wasm::analyze(source).expect("browser diagnostic output");
        assert!(analysis.contains(expected), "{expected}: {analysis}");
        let result = compile_to_sandbox_bytecode_with_inputs(source, Some(SANDBOX_PROFILE), hew_compile::SourceSet::in_memory()).expect("frontend diagnostic output");
        assert!(result.diagnostics.iter().any(|diagnostic| diagnostic.message.contains(expected)), "{expected}: {:?}", result.diagnostics);
    }
}

#[cfg(unix)]
#[test]
fn compile_time_inputs_native_and_vm() {
    set_test_hewpath();
    ensure_native_toolchain();
    let mut inputs = hew_compile::SourceSet::in_memory();
    inputs.insert_bytes(
        "compile-time-inputs-data/message.txt",
        b"Hew caf\xc3\xa9\n".to_vec(),
    );
    assert_case_with_inputs(
        &ParityCase {
            test_name: "compile_time_inputs",
            source_rel: "tests/core-acceptance/cases/compile-time-inputs.hew",
        },
        "",
        inputs,
    );
    assert_case(
        &ParityCase {
            test_name: "source_location",
            source_rel: "tests/core-acceptance/cases/source-location.hew",
        },
        "",
    );
    let mut inputs = hew_compile::SourceSet::in_memory();
    inputs.insert(
        "hew.toml",
        "[package]\nname = \"future\"\nhew = \">=999.0.0\"\n",
    );
    let refused =
        compile_to_sandbox_bytecode_with_inputs("fn main() {}", Some(SANDBOX_PROFILE), inputs)
            .expect("frontend diagnostic output");
    assert!(
        refused
            .diagnostics
            .iter()
            .any(|diagnostic| diagnostic.message.contains("requires Hew >=999.0.0")),
        "{:?}",
        refused.diagnostics
    );
    let mut inputs = hew_compile::SourceSet::in_memory();
    inputs.insert("README.md", "outside the standalone source");
    let escaped = compile_to_sandbox_bytecode_with_inputs(
        "fn main() { println(include_str!(\"../README.md\")); }",
        Some(SANDBOX_PROFILE),
        inputs,
    )
    .expect("frontend diagnostic output");
    assert!(
        escaped
            .diagnostics
            .iter()
            .any(|diagnostic| diagnostic.kind == "E_INCLUDE_OUTSIDE_PACKAGE"),
        "{:?}",
        escaped.diagnostics
    );
}

#[cfg(unix)]
#[test]
fn typed_embedding_native_and_vm() {
    set_test_hewpath();
    ensure_native_toolchain();
    let mut inputs = hew_compile::SourceSet::in_memory();
    for (name, text) in [
        (
            "config.json",
            include_str!("../../tests/core-acceptance/cases/typed-embed-data/config.json"),
        ),
        (
            "config.yaml",
            include_str!("../../tests/core-acceptance/cases/typed-embed-data/config.yaml"),
        ),
        (
            "config.toml",
            include_str!("../../tests/core-acceptance/cases/typed-embed-data/config.toml"),
        ),
    ] {
        inputs.insert(format!("typed-embed-data/{name}"), text);
    }
    assert_case_with_inputs(
        &ParityCase {
            test_name: "typed_embed",
            source_rel: "tests/core-acceptance/cases/typed-embed.hew",
        },
        "",
        inputs,
    );
    let mut inputs = hew_compile::SourceSet::in_memory();
    inputs.insert_bytes("broken.json", vec![0xff]);
    let invalid_data = compile_to_sandbox_bytecode_with_inputs(
        "fn main() { let text: string = embed!(\"broken.json\"); println(text); }",
        Some(SANDBOX_PROFILE),
        inputs,
    )
    .expect("frontend diagnostic output");
    assert!(
        invalid_data.diagnostics.iter().any(|diagnostic| {
            diagnostic.kind == "E_EMBED_DECODE"
                && diagnostic
                    .source_module
                    .as_deref()
                    .is_some_and(|source| source.ends_with("broken.json"))
        }),
        "{:?}",
        invalid_data.diagnostics
    );
}

#[cfg(unix)]
#[test]
fn aggregate_constants_native_and_vm() {
    set_test_hewpath();
    ensure_native_toolchain();
    assert_case_with_inputs(
        &ParityCase {
            test_name: "aggregate_constants",
            source_rel: "tests/core-acceptance/cases/aggregate-constants.hew",
        },
        "",
        hew_compile::SourceSet::in_memory(),
    );
}

#[cfg(unix)]
#[test]
fn package_coherence_native_and_vm() {
    set_test_hewpath();
    ensure_native_toolchain();
    let root = repo_root().join("tests/core-acceptance/cases/package-coherence");
    let mut inputs = hew_compile::SourceSet::in_memory();
    for path in [
        "hew.toml",
        "protocol/hew.toml",
        "protocol/traits.hew",
        "data/hew.toml",
        "data/model.hew",
        "data/roles/format.hew",
    ] {
        inputs.insert(
            path,
            std::fs::read_to_string(root.join(path)).expect("read package fixture"),
        );
    }
    assert_case_with_inputs(
        &ParityCase {
            test_name: "package_coherence",
            source_rel: "tests/core-acceptance/cases/package-coherence/main.hew",
        },
        "",
        inputs.clone(),
    );
    let orphan = compile_to_sandbox_bytecode_with_inputs(
        "import \"protocol/traits.hew\"; import \"data/model.hew\"; impl Render for Widget { fn render(self) -> string { \"foreign\" } } fn main() {}",
        Some(SANDBOX_PROFILE),
        inputs,
    ).expect("compile virtual orphan fixture");
    assert!(
        orphan
            .diagnostics
            .iter()
            .any(|diagnostic| diagnostic.kind == "E_ORPHAN_IMPL"),
        "{:?}",
        orphan.diagnostics
    );
    assert!(orphan.bytecode.is_none());
}

#[cfg(unix)]
fn assert_case_with_inputs(case: &ParityCase, stdin: &str, inputs: hew_compile::SourceSet) {
    let (native, sandbox) = case_outputs_with_inputs(case, stdin, inputs);
    assert_exit_code_parity(case, &native, &sandbox);
    assert_stdout_parity(case, &native, &sandbox);
    assert_stderr_parity(case, &native, &sandbox);
    assert_exact_stdout(case, &native);
}

#[cfg(unix)]
fn case_outputs_with_inputs(
    case: &ParityCase,
    stdin: &str,
    inputs: hew_compile::SourceSet,
) -> (Output, Output) {
    let environment = fixture_environment(&repo_root().join(case.source_rel));
    case_outputs_in(case, stdin, inputs, &environment, &[], RunLimits::DEFAULT)
}

#[cfg(unix)]
fn case_outputs_in(
    case: &ParityCase,
    stdin: &str,
    inputs: hew_compile::SourceSet,
    environment: &BTreeMap<String, String>,
    arguments: &[String],
    limits: RunLimits,
) -> (Output, Output) {
    let repo_root = repo_root();
    let source_path = repo_root.join(case.source_rel);
    let native = run_native_within(
        &source_path,
        stdin,
        environment,
        arguments,
        limits.native_timeout,
    );
    let source = std::fs::read_to_string(&source_path).unwrap_or_else(|err| {
        panic!(
            "failed to read parity source {} for {}: {err}",
            source_path.display(),
            case.test_name
        )
    });
    let sandbox_compile =
        compile_to_sandbox_bytecode_with_inputs(&source, Some(SANDBOX_PROFILE), inputs)
            .unwrap_or_else(|err| panic!("sandbox compile threw for {}: {err}", case.test_name));

    assert_no_error_diagnostics(case, &sandbox_compile.diagnostics);
    let bytecode = sandbox_compile.bytecode.unwrap_or_else(|| {
        panic!(
            "sandbox compile emitted no bytecode for {}; diagnostics:\n{}",
            case.test_name,
            diagnostics_dump(&sandbox_compile.diagnostics)
        )
    });
    let bytecode_json = serde_json::to_string_pretty(&bytecode)
        .unwrap_or_else(|err| panic!("failed to serialize bytecode for {}: {err}", case.test_name));
    let tempdir = tempfile::tempdir()
        .unwrap_or_else(|err| panic!("failed to create tempdir for {}: {err}", case.test_name));
    let bytecode_path = tempdir.path().join("bytecode.json");
    std::fs::write(&bytecode_path, bytecode_json)
        .unwrap_or_else(|err| panic!("failed to write bytecode for {}: {err}", case.test_name));

    let stdin_path = tempdir.path().join("stdin.txt");
    std::fs::write(&stdin_path, stdin)
        .unwrap_or_else(|err| panic!("failed to write stdin for {}: {err}", case.test_name));
    let sandbox = run_sandbox(
        &bytecode_path,
        &stdin_path,
        environment,
        arguments,
        limits.step_budget,
        limits.live,
    );
    (native, sandbox)
}

#[cfg(unix)]
fn assert_stderr_parity(case: &ParityCase, native: &Output, sandbox: &Output) {
    if case.test_name == "supervisor-wired-nested-prerequisite" {
        let stderr = String::from_utf8_lossy(&native.stderr);
        assert!(
            stderr.lines().any(|line| line.starts_with("hew: supervisor ")
                && line.contains(" giving up on child worker: restart intensity 0 in 60s")
                && line.ends_with(" exceeded; escalating")),
            "native supervisor escalation must identify the child and its exhausted policy: {stderr}"
        );
    }
    assert_eq!(
        comparable_stderr(&String::from_utf8_lossy(&sandbox.stderr)),
        comparable_stderr(&String::from_utf8_lossy(&native.stderr)),
        "{} stderr mismatch\nnative:\n{}\nsandbox:\n{}",
        case.test_name,
        describe_output(native),
        describe_output(sandbox)
    );
}

/// Compare stderr line for line, the actor and supervised role a failure
/// names included. Source paths differ between disk and the in-memory
/// project. Native threads also report the worker and a closing count of
/// unrecovered crashes.
#[cfg(unix)]
fn comparable_stderr(stderr: &str) -> Vec<String> {
    stderr
        .split('\n')
        .filter_map(|line| {
            if line.starts_with("hew: exiting 1: ")
                && (line.ends_with(" unrecovered actor crash")
                    || line.ends_with(" unrecovered actor crashes"))
            {
                return None;
            }
            if line.starts_with("hew:   in actor ") {
                // The deterministic driver and the sandbox run every turn on
                // one thread, which they do not name.
                let actor = line.split_once(" (thread ").map_or(line, |part| part.0);
                return Some(actor.to_string());
            }
            if line.starts_with("hew: failure: ") || line.starts_with("hew: secondary failure: ") {
                if let Some((failure, location)) = line.split_once(") at ") {
                    // A message can contain colons, so locate the first numeric
                    // line/column pair following the source path instead.
                    for (index, _) in location.match_indices(':') {
                        let Some((source_line, column_and_message)) =
                            location[index + 1..].split_once(':')
                        else {
                            continue;
                        };
                        if source_line.is_empty()
                            || !source_line.bytes().all(|byte| byte.is_ascii_digit())
                        {
                            continue;
                        }
                        let column_end = column_and_message
                            .bytes()
                            .take_while(u8::is_ascii_digit)
                            .count();
                        if column_end > 0 {
                            let suffix = &column_and_message[column_end..];
                            if suffix.is_empty() || suffix.starts_with(": ") {
                                return Some(format!("{failure}){suffix}"));
                            }
                        }
                    }
                }
            }
            Some(line.to_string())
        })
        .collect()
}

#[cfg(unix)]
#[test]
fn stderr_comparison_preserves_fault_identity_and_user_output() {
    let native = "hew: failure: UserPanic (212) at /src/demo.hew:7:9: bad: value\n\
hew:   in actor Worker#2 handler Worker.run (thread hew-worker-1)\n\
hew:   supervised as supervisor#3/worker\n\
hew: supervisor supervisor#3 [one_for_one] giving up on child worker: restart intensity 0 in 60s exceeded; escalating\n\
user stderr\nhew: exiting 1: 1 unrecovered actor crashes\n";
    let sandbox = "hew: failure: UserPanic (212): bad: value\n\
hew:   in actor Worker#2 handler Worker.run\n\
hew:   supervised as supervisor#3/worker\n\
hew: supervisor supervisor#3 [one_for_one] giving up on child worker: restart intensity 0 in 60s exceeded; escalating\n\
user stderr\n";
    assert_eq!(comparable_stderr(native), comparable_stderr(sandbox));
    assert_eq!(
        comparable_stderr(&native.replace(" (thread hew-worker-1)", "")),
        comparable_stderr(sandbox)
    );
    assert_ne!(
        comparable_stderr(native),
        comparable_stderr(&sandbox.replace("bad: value", "different"))
    );
    assert_ne!(
        comparable_stderr(native),
        comparable_stderr(&sandbox.replace("Worker.run", "Worker.other"))
    );
    assert_ne!(
        comparable_stderr(native),
        comparable_stderr(&sandbox.replace("Worker#2", "Worker#3"))
    );
    assert_ne!(
        comparable_stderr(native),
        comparable_stderr(&sandbox.replace(" handler Worker.run", ""))
    );
    assert_ne!(
        comparable_stderr(native),
        comparable_stderr(&sandbox.replace("supervisor#3/worker", "supervisor#3/other"))
    );
    assert_ne!(
        comparable_stderr(native),
        comparable_stderr(&sandbox.replace("hew:   supervised as supervisor#3/worker\n", ""))
    );
    assert_ne!(
        comparable_stderr(native),
        comparable_stderr(&sandbox.replace("user stderr", "other stderr"))
    );
    assert_ne!(
        comparable_stderr(native),
        comparable_stderr(&format!("{sandbox}hew: supervisor unexpected failure\n"))
    );
    assert_ne!(
        comparable_stderr(native),
        comparable_stderr(&sandbox.replace("; escalating", "; stopping"))
    );
    assert_ne!(
        comparable_stderr(native),
        comparable_stderr(sandbox.trim_end())
    );
}

#[cfg(unix)]
fn assert_exact_stdout(case: &ParityCase, native: &Output) {
    let manifest = match case.test_name {
        "semaphore_owned_waits" => Some(include_str!(
            "../../tests/core-acceptance/cases/semaphore-owned-waits.toml"
        )),
        "actor_method_callback" => Some(include_str!(
            "../../tests/core-acceptance/cases/actor-method-callback.toml"
        )),
        "literal_failure_conversions" => Some(include_str!(
            "../../tests/core-acceptance/cases/literal-failure-conversions.toml"
        )),
        "literal_inference" => Some(include_str!(
            "../../tests/core-acceptance/cases/literal-inference.toml"
        )),
        "literal_operand_widths" => Some(include_str!(
            "../../tests/core-acceptance/cases/literal-operand-widths.toml"
        )),
        "literal_num_joins" => Some(include_str!(
            "../../tests/core-acceptance/cases/literal-num-joins.toml"
        )),
        "actor_turn_callback_effects" => Some(include_str!(
            "../../tests/core-acceptance/cases/actor-turn-callback-effects.toml"
        )),
        "actor_callback_bare_names" => Some(include_str!(
            "../../tests/core-acceptance/cases/actor-callback-bare-names.toml"
        )),
        "literal_binding_overflow" => Some(include_str!(
            "../../tests/core-acceptance/cases/literal-binding-overflow.toml"
        )),
        "error_display" => Some(include_str!(
            "../../tests/core-acceptance/cases/error-display.toml"
        )),
        "failure_edges" => Some(include_str!(
            "../../tests/core-acceptance/cases/failure-edges.toml"
        )),
        "signed_negation" => Some(include_str!(
            "../../tests/core-acceptance/cases/signed-negation.toml"
        )),
        _ => None,
    }
    .map(|text| toml::from_str::<toml::Value>(text).expect("core acceptance manifest"));
    let expected = manifest
        .as_ref()
        .map(|manifest| manifest["case"][0]["expected"]["stdout"].as_str().expect("authored stdout"))
        .or(match case.test_name {
        "package_coherence" => Some("blue\nwidget: blue\nnumbers: 2\nwords: 1\n1\none\ninteger: 42\ntext: hello\nyes\nno\nflag: yes\n"),
        "trap_residual" => Some(
            "repeat-value\nrepeat-count\n3\n7\n7\n7\n65535\n18446744073709551615\n-1\n255\n1\ntrue\n65\n42\nboom\n6\nnone\n",
        ),
        "f32_arithmetic_precision" => Some("16777216\n"),
        "integer_bit_methods" => Some(
            "3\n5\n0\n3\n4\n0\n13330\n19\n3\n3221225472\n57\n1\n44\n255\n56\n-128\n-128\n-2\nchecked 255\noverflow\noverflow\n",
        ),
        "float_classification" => Some(
            "nan=false finite=true infinite=false\nnan=false finite=false infinite=true\nnan=false finite=false infinite=true\nnan=true finite=false infinite=false\n4609434218613702656\n13835058055282163712\nfalse\nfalse\ntrue\ntrue\n1.5\n-0.25\nrefused infinity: NonFinite\n",
        ),
        "pointer_width_native64" => Some("4294967296\n4294967296\n9223372036854775807 18446744073709551615\n"),
        "signed_min_div_actor_rem_i8" => Some("handler failed\nafter\n"),
        "signed_min_div_defer_div_i64" => Some("quotient cleanup\nmain cleanup\n"),
        "signed_min_div_neighbours" => Some(
            "-128 0 127 0 -64 0\n-32768 0 32767 0 -16384 0\n-2147483648 0 2147483647 0 -1073741824 0\n-9223372036854775808 0 9223372036854775807 0 -4611686018427387904 0\n",
        ),
        "sort_values" => Some("sort-authority=0\n"),
        "identity_w7_sandbox" | "identity_w7_sandbox_control" => Some("7\n8\n"),
        "http_codec_module_identity" => Some("0\n400\ntrue\ntrue\n"),
        "http_codec_hardening" => Some("codec-hardening-ok\n"),
        "stdin_concurrent" => Some("one line each\nrest=[three\nfour]\n"),
        "stdin_lines" => Some("literal io.read_line()\nfirst=[alpha] second=[]\nrest=[beta\r\ngamma]\nafter end\n"),
        "closure_edges" => Some(
            "Err(empty) Ok(6) Err(not a number: x)\nOk(4) Err(not a number: x)\nprinted\nErr(nothing to print) Ok(())\nOk(7) Ok(3) Err(not a number: x)\nOk([6, 6])\nErr(not a number: x)\nErr(blank entry)\n[Some(2), None]\nSome(9) None\n",
        ),
        "variant_edges" => Some(
            "port: 8080\nhost: not a number: localhost\nuser: no setting named user\nlock: Store: Locked\nErr(Code: -2) Ok(3)\nErr(Note: noted: busy)\n",
        ),
        "failing_generators" => Some(
            "Ok(line 0)\nOk(line 1)\nvalue 0\nvalue 10\nvalue 20\nvalue 30\nskipped: four is unlucky\nvalue -1\nline 0\nline 1\ncounted 2\nline 0\nline 1\nline 2\nstopped: Corrupt: 3\n",
        ),
        "error_edges" => Some(
            "ok 8080\nparse arm: Empty\nparse arm: NotANumber: abc\nmissing arm: port\nrange arm: 8080\nload failed: port 8080 is reserved\nreport: NotANumber: xyz\nhandled: NotANumber: xyz\nzero 0\nload failed: loading config: Parse: NotANumber: abc\n",
        ),
        _ => None,
    });
    if let Some(expected) = expected {
        assert_eq!(
            String::from_utf8_lossy(&native.stdout),
            expected,
            "{} native stdout changed from its exact-value contract",
            case.test_name
        );
    }
}

#[cfg(unix)]
fn assert_no_error_diagnostics(case: &ParityCase, diagnostics: &[Diagnostic]) {
    assert!(
        diagnostics
            .iter()
            .all(|diagnostic| diagnostic.severity != "error"),
        "{} produced sandbox compile errors:\n{}",
        case.test_name,
        diagnostics_dump(diagnostics)
    );
}

#[cfg(unix)]
fn assert_exit_code_parity(case: &ParityCase, native: &Output, sandbox: &Output) {
    assert_eq!(
        sandbox.status.code(),
        native.status.code(),
        "{} exit-code mismatch\nnative:\n{}\nsandbox:\n{}",
        case.test_name,
        describe_output(native),
        describe_output(sandbox)
    );
}

#[cfg(unix)]
fn assert_stdout_parity(case: &ParityCase, native: &Output, sandbox: &Output) {
    assert_eq!(
        String::from_utf8_lossy(&sandbox.stdout),
        String::from_utf8_lossy(&native.stdout),
        "{} stdout mismatch\nnative:\n{}\nsandbox:\n{}",
        case.test_name,
        describe_output(native),
        describe_output(sandbox)
    );
}

#[cfg(unix)]
fn run_native(
    source_path: &Path,
    stdin: &str,
    environment: &BTreeMap<String, String>,
    arguments: &[String],
) -> Output {
    run_native_within(
        source_path,
        stdin,
        environment,
        arguments,
        RunLimits::DEFAULT.native_timeout,
    )
}

/// Compile in one process for all the programs of a test, which saves starting
/// a compiler for each.
#[cfg(unix)]
fn compile(build: &Command) -> Output {
    thread_local! {
        static BATCH: CompilerBatch = CompilerBatch::start(&hew_binary(), repo_root(), 1)
            .expect("start the compiler");
    }
    match BATCH
        .with(|batch| batch.run(build, COMPILE_TIMEOUT))
        .unwrap_or_else(|err| panic!("failed to compile native parity source: {err}"))
    {
        Ended::Completed(output) => output,
        Ended::TimedOut { stderr, .. } => panic!("native compilation timed out\n{stderr}"),
    }
}

#[cfg(unix)]
fn run_native_within(
    source_path: &Path,
    stdin: &str,
    environment: &BTreeMap<String, String>,
    arguments: &[String],
    timeout: std::time::Duration,
) -> Output {
    let output_dir = tempfile::tempdir().expect("native parity output directory");
    // Compare execution output on both paths. The sandbox API returns frontend
    // warnings as diagnostics, so native compiler warnings are separate too.
    let binary = output_dir.path().join("program");
    let mut build = Command::new(hew_binary());
    build
        .args(["build", "--link=dynamic", "--opt-level", "0"])
        .arg("-o")
        .arg(&binary)
        .arg(source_path);
    let compiled = compile(&build);
    assert!(
        compiled.status.success(),
        "native compilation failed for {}: {}",
        source_path.display(),
        describe_output(&compiled),
    );
    hew_testutil::run_command_bounded_with_stdin(
        Command::new(binary)
            .args(arguments)
            .current_dir(repo_root())
            .env("HEW_STD", repo_root().join("std"))
            .env("HEW_SEED", HEW_SEED)
            .env("NO_COLOR", "1")
            .envs(environment),
        "native parity program",
        timeout,
        stdin.as_bytes(),
    )
    .unwrap_or_else(|err| panic!("failed to execute native parity program: {err}"))
}

#[cfg(unix)]
fn run_sandbox(
    bytecode_path: &Path,
    stdin_path: &Path,
    environment: &BTreeMap<String, String>,
    arguments: &[String],
    step_budget: Option<std::num::NonZeroU32>,
    live: bool,
) -> Output {
    let context = bytecode_path.with_file_name("context.json");
    let argv = std::iter::once("program")
        .chain(arguments.iter().map(String::as_str))
        .collect::<Vec<_>>();
    std::fs::write(
        &context,
        serde_json::json!({ "argv": argv, "env": environment }).to_string(),
    )
    .expect("write guest inputs");
    let mut runner = parity_runner::command();
    if live {
        runner.arg("--live");
    }
    if let Some(steps) = step_budget {
        runner.arg("--step-budget").arg(steps.to_string());
    }
    runner
        .arg(bytecode_path)
        .arg("--seed")
        .arg(HEW_SEED)
        .arg("--stdin")
        .arg(stdin_path)
        .current_dir(repo_root())
        .env("NO_COLOR", "1")
        .arg("--context")
        .arg(context)
        .output()
        .unwrap_or_else(|err| panic!("failed to spawn sandbox parity runner: {err}"))
}

#[cfg(unix)]
fn ensure_native_toolchain() {
    static NATIVE_TOOLCHAIN: OnceLock<()> = OnceLock::new();
    NATIVE_TOOLCHAIN.get_or_init(|| {
        // A `OnceLock` serializes nothing across nextest's per-test processes;
        // both artifacts must go through the cross-process build authority.
        hew_testutil::ensure_hew_bin_built().expect("build the hew binary");
        hew_testutil::ensure_hew_lib_built().expect("build libhew.a");
    });
}

#[cfg(unix)]
fn hew_binary() -> PathBuf {
    if let Ok(path) = std::env::var("CARGO_BIN_EXE_hew") {
        return PathBuf::from(path);
    }

    target_debug_dir().join(format!("hew{}", std::env::consts::EXE_SUFFIX))
}

#[cfg(unix)]
fn target_debug_dir() -> PathBuf {
    if let Ok(target_dir) = std::env::var("CARGO_TARGET_DIR") {
        return PathBuf::from(target_dir).join("debug");
    }
    repo_root().join("target").join("debug")
}

fn repo_root() -> &'static Path {
    static REPO_ROOT: OnceLock<PathBuf> = OnceLock::new();
    REPO_ROOT
        .get_or_init(|| {
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .parent()
                .expect("hew-wasm crate should have a workspace parent")
                .to_path_buf()
        })
        .as_path()
}

#[cfg(unix)]
fn set_test_hewpath() {
    std::env::set_var("HEW_STD", repo_root().join("std"));
}

#[cfg(unix)]
fn diagnostics_dump(diagnostics: &[Diagnostic]) -> String {
    serde_json::to_string_pretty(diagnostics).expect("diagnostics should serialize")
}

#[cfg(unix)]
fn describe_output(output: &Output) -> String {
    format!(
        "status: {:?}\nstdout:\n{}\nstderr:\n{}",
        output.status.code(),
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    )
}

#[cfg(unix)]
#[test]
fn doc_fence_imports_its_package_outside_the_working_directory() {
    ensure_native_toolchain();
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir(dir.path().join("greet")).unwrap();
    std::fs::write(
        dir.path().join("greet/hew.toml"),
        "[package]\nname = \"acme.greet\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("greet/greet.hew"),
        "//! ```hew\n\
         //! import acme.greet;\n\
         //! fn main() {\n\
         //!     println(greet.hello(\"Hew\"));\n\
         //! }\n\
         //! // Output:\n\
         //! // hello, Hew\n\
         //! ```\n\
         pub fn hello(name: string) -> string { f\"hello, {name}\" }\n",
    )
    .unwrap();
    for engine in ["native", "vm"] {
        let output = hew_testutil::run_command_bounded(
            Command::new(hew_binary()).current_dir(dir.path()).args([
                "test",
                "--doc",
                "greet/greet.hew",
                "--engine",
                engine,
                "--format",
                "json",
            ]),
            format!("test package documentation on {engine}"),
            std::time::Duration::from_secs(30),
        )
        .unwrap();
        assert!(
            output.status.success(),
            "{engine}: stdout: {}\nstderr: {}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        let events = String::from_utf8_lossy(&output.stdout);
        assert!(events.contains("\"passed\":1"), "{engine}: {events}");
        assert!(events.contains("hello, Hew\\n"), "{engine}: {events}");
    }
}

#[cfg(unix)]
#[test]
fn language_cohort_default_arguments() {
    set_test_hewpath();
    ensure_native_toolchain();
    for case in [
        ParityCase {
            test_name: "default-argument-constructors",
            source_rel: "tests/core-acceptance/cases/default-argument-constructors.hew",
        },
        ParityCase {
            test_name: "default-argument-actor",
            source_rel: "tests/core-acceptance/cases/default-argument-actor.hew",
        },
        ParityCase {
            test_name: "default-argument-values",
            source_rel: "tests/core-acceptance/cases/default-argument-values.hew",
        },
        ParityCase {
            test_name: "default-argument-imports",
            source_rel: "tests/core-acceptance/cases/default-argument-imports.hew",
        },
        ParityCase {
            test_name: "default-argument-effects",
            source_rel: "tests/core-acceptance/cases/default-argument-effects.hew",
        },
        ParityCase {
            test_name: "machine-generic-step-limits",
            source_rel: "tests/core-acceptance/cases/machine-generic-step-limits.hew",
        },
        ParityCase {
            test_name: "machine-internal-default-limit",
            source_rel: "tests/core-acceptance/cases/machine-internal-default-limit.hew",
        },
        ParityCase {
            test_name: "machine-internal-reactions",
            source_rel: "tests/core-acceptance/cases/machine-internal-reactions.hew",
        },
    ] {
        let mut inputs = hew_compile::SourceSet::in_memory();
        inputs.insert(
            "default_argument_support/provider.hew",
            include_str!("../../tests/core-acceptance/cases/default_argument_support/provider.hew"),
        );
        assert_case_with_inputs(&case, "", inputs);
    }
}

#[cfg(unix)]
#[test]
fn language_cohort_default_argument_authority() {
    set_test_hewpath();
    ensure_native_toolchain();
    let mut inputs = hew_compile::SourceSet::in_memory();
    inputs.insert(
        "default_argument_support/authority.hew",
        include_str!("../../tests/core-acceptance/cases/default_argument_support/authority.hew"),
    );
    assert_case_with_inputs(
        &ParityCase {
            test_name: "default-argument-authority",
            source_rel: "tests/core-acceptance/cases/default-argument-authority.hew",
        },
        "",
        inputs.clone(),
    );
    let refused = compile_to_sandbox_bytecode_with_inputs(
        include_str!("../../tests/core-acceptance/cases/default-argument-authority-refused.hew"),
        Some(SANDBOX_PROFILE),
        inputs,
    )
    .expect("confinement diagnostics");
    for boundary in [
        "omitted",
        "omitted_actor",
        "omitted_receive",
        "omitted_supervisor",
        "omitted_child",
        "omitted_callable",
    ] {
        assert!(
            refused
                .diagnostics
                .iter()
                .any(|diagnostic| diagnostic.message.contains(&format!(
                    "confined `{boundary}` reaches `fs.open_read`: ambient authority acquisition"
                ))),
            "{:?}",
            refused.diagnostics
        );
    }
    assert!(
        refused.bytecode.is_none(),
        "refused defaults must not produce executable bytecode"
    );
}

#[cfg(unix)]
fn assert_inline_source_parity(test_name: &str, source: &str) {
    let tempdir = tempfile::tempdir().expect("inline parity tempdir");
    let source_path = tempdir.path().join("main.hew");
    std::fs::write(&source_path, source).expect("write inline parity source");
    let env = BTreeMap::new();
    let native = run_native(&source_path, "", &env, &[]);
    let sandbox_compile = compile_to_sandbox_bytecode_with_inputs(
        source,
        Some(SANDBOX_PROFILE),
        hew_compile::SourceSet::in_memory(),
    )
    .expect("compile inline parity source");
    let case = ParityCase {
        test_name: "inline_wasm_bridge_parity",
        source_rel: "inline",
    };
    assert!(
        sandbox_compile
            .diagnostics
            .iter()
            .all(|diagnostic| diagnostic.severity != "error"),
        "{test_name} sandbox diagnostics: {:?}",
        sandbox_compile.diagnostics
    );
    let bytecode = sandbox_compile.bytecode.expect("sandbox bytecode");
    let bytecode_path = tempdir.path().join("bytecode.json");
    let stdin_path = tempdir.path().join("stdin.txt");
    std::fs::write(
        &bytecode_path,
        serde_json::to_string_pretty(&bytecode).expect("serialize bytecode"),
    )
    .expect("write bytecode");
    std::fs::write(&stdin_path, "").expect("write stdin");
    let sandbox = run_sandbox(&bytecode_path, &stdin_path, &env, &[], None, false);
    assert_exit_code_parity(&case, &native, &sandbox);
    assert_stdout_parity(&case, &native, &sandbox);
    assert_stderr_parity(&case, &native, &sandbox);
    assert_eq!(
        native.status.code(),
        Some(0),
        "{test_name}: {}",
        describe_output(&native)
    );
}

#[cfg(unix)]
#[test]
fn regex_and_hash_table_runtime_policy_matches_native() {
    set_test_hewpath();
    ensure_native_toolchain();
    for (test_name, source_rel, expected) in [
        (
            "regex_runtime_policy",
            "hew-wasm/tests/fixtures/regex_runtime_policy.hew",
            "invalid\naccepted true\né4\né\n🦀é:4 é: é:27\né4\né\né27\n",
        ),
        (
            "hash_table_history",
            "hew-wasm/tests/fixtures/hash_table_history.hew",
            "3 20 11 7\ncallback 1 failed\ncallback 2 failed\nresize committed\n1: 53957\n7: 52347\n42: 50746\n111: 16422\n",
        ),
    ] {
        let case = ParityCase { test_name, source_rel };
        let (native, sandbox) = case_outputs_with_inputs(
            &case,
            "",
            hew_compile::SourceSet::in_memory(),
        );
        assert_exit_code_parity(&case, &native, &sandbox);
        assert_stdout_parity(&case, &native, &sandbox);
        assert_stderr_parity(&case, &native, &sandbox);
        assert_eq!(native.status.code(), Some(0), "{}", describe_output(&native));
        assert_eq!(native.stdout, expected.as_bytes());
    }
}

#[cfg(unix)]
#[test]
fn restart_window_boundary_matches_native_deterministic_clock() {
    set_test_hewpath();
    ensure_native_toolchain();
    let case = ParityCase {
        test_name: "restart_window_boundary",
        source_rel: "hew-wasm/tests/fixtures/restart_window_boundary.hew",
    };
    let env = BTreeMap::from([("HEW_DETERMINISTIC".into(), "schedule=fifo".into())]);
    for (input, status, expected) in [
        ("inside\n", 1, "1000\nspent at crash\nintensity exceeded\n"),
        ("outside\n", 0, "1001\npending restart\nrestarted\n"),
    ] {
        let (native, sandbox) = case_outputs_in(
            &case,
            input,
            hew_compile::SourceSet::in_memory(),
            &env,
            &[],
            RunLimits::DEFAULT,
        );
        assert_exit_code_parity(&case, &native, &sandbox);
        assert_stdout_parity(&case, &native, &sandbox);
        assert_stderr_parity(&case, &native, &sandbox);
        assert_eq!(
            native.status.code(),
            Some(status),
            "{}",
            describe_output(&native)
        );
        assert_eq!(native.stdout, expected.as_bytes());
        for output in [&native, &sandbox] {
            assert_eq!(
                String::from_utf8_lossy(&output.stderr)
                    .contains("restart intensity 1 in 1s exceeded"),
                status == 1,
            );
        }
    }
}

#[cfg(unix)]
#[test]
fn wasm_bridges_match_native_unicode_crypto_and_url() {
    set_test_hewpath();
    ensure_native_toolchain();

    assert_case(
        &ParityCase {
            test_name: "string_indexed_unicode",
            source_rel: "tests/core-acceptance/cases/string-indexed-unicode.hew",
        },
        "",
    );

    assert_inline_source_parity(
        "unicode_edge_scalars",
        r#"
fn show_char(ch: char) {
    println(f"{ch.is_digit()}:{ch.is_letter()}:{ch.is_alphanumeric()}:{ch.is_whitespace()}:{ch.is_upper()}:{ch.is_lower()}:{ch.is_punctuation()}:{ch.is_control()}:{ch.is_ascii()}:{ch.to_upper() == ch}:{ch.to_lower() == ch}:{ch.to_title()}");
}
fn main() {
    show_char('5');
    show_char('٥');
    show_char('A');
    show_char('é');
    show_char('—');
    show_char('\t');
    show_char('ǆ');
    show_char('ß');
    show_char('İ');
    show_char('ᾀ');
    show_char('ა');
}
"#,
    );

    assert_inline_source_parity(
        "crypto_hash_bridge",
        r#"
import std.crypto.hash;
fn dump(xs: bytes) {
    println(xs.len());
    for i in 0..xs.len() {
        println(xs[i]);
    }
}
fn main() {
    let empty: bytes = bytes [];
    dump(hash.sha256(empty));
    dump(hash.sha384("abc".to_bytes()));
    dump(hash.sha512("hew-wasm-bridge".to_bytes()));
    dump(hash.hmac_sha256("secret-key".to_bytes(), "Hi There".to_bytes()));
    println(hash.constant_time_eq("abc".to_bytes(), "abc".to_bytes()));
    println(hash.constant_time_eq("abc".to_bytes(), "abd".to_bytes()));
    println(hash.constant_time_eq("abc".to_bytes(), "abcd".to_bytes()));
    println(hash.constant_time_eq(empty, empty));
}
"#,
    );

    assert_inline_source_parity(
        "net_url_bridge",
        r#"
import std.net.url;
fn show_port(u: url.Url) -> i64 {
    match u.port() {
        .Some(p) => p,
        .None => -1,
    }
}
fn main() {
    let parsed = url.parse("https://user@example.com:8443/v1/items?page=2&q=a#top").expect("valid");
    println(parsed.scheme());
    println(parsed.host());
    println(show_port(parsed));
    println(parsed.path());
    println(parsed.query());
    println(parsed.fragment());
    println(parsed.to_string());
    let joined = parsed.resolve("../next?x=1").expect("joined");
    println(joined.to_string());
    joined.close();
    parsed.close();

    let default_port = url.parse("https://example.com:443").expect("default port");
    println(show_port(default_port));
    println(default_port.path());
    println(default_port.query());
    println(default_port.fragment());
    default_port.close();

    let mailto = url.parse("mailto:user@example.com").expect("mailto");
    println(mailto.scheme());
    println(mailto.host());
    println(show_port(mailto));
    println(mailto.path());
    mailto.close();

    match url.parse("not a valid url") {
        .Ok(_) => println("unexpected"),
        .Err(_) => println("invalid-url"),
    }
}
"#,
    );
}

/// The sandbox refuses the programs native refuses with the
/// same number of errors and no bytecode, rather than reaching SIR
/// verification or printing a wrong answer.
#[test]
fn sandbox_refuses_invalid_programs_before_bytecode_emission() {
    for (source, source_text, kind, count) in [
        (
            "check-interceptor-waits.hew",
            include_str!("../../tests/core-acceptance/cases/check-interceptor-waits.hew"),
            "E_INTERCEPT_WAIT",
            10,
        ),
        (
            "range-bound-settled-late.hew",
            include_str!("../../tests/core-acceptance/cases/range-bound-settled-late.hew"),
            "E_RANGE_BOUND_TYPES",
            4,
        ),
        (
            "lexical-refusals.hew",
            include_str!("../../tests/core-acceptance/cases/lexical-refusals.hew"),
            "",
            3,
        ),
        (
            "operator-refusals.hew",
            include_str!("../../tests/core-acceptance/cases/operator-refusals.hew"),
            "",
            11,
        ),
    ] {
        let refused = compile_to_sandbox_bytecode_with_inputs(
            source_text,
            Some(SANDBOX_PROFILE),
            hew_compile::SourceSet::in_memory(),
        )
        .expect("frontend diagnostic output");
        let errors: Vec<&Diagnostic> = refused
            .diagnostics
            .iter()
            .filter(|diagnostic| diagnostic.severity == "error")
            .collect();
        assert_eq!(errors.len(), count, "{source}: {errors:?}");
        assert!(
            kind.is_empty() || errors.iter().all(|diagnostic| diagnostic.kind == kind),
            "{source}: {errors:?}"
        );
        assert!(
            refused.bytecode.is_none(),
            "{source}: a refused program must not produce bytecode"
        );
    }
}

#[cfg(unix)]
#[test]
fn open_wire_enum_matches_native() {
    set_test_hewpath();
    ensure_native_toolchain();
    assert_inline_source_parity(
        "wire_cbor_open_enum",
        include_str!("../../tests/vertical-slice/accept/wire_cbor_open_enum.hew"),
    );
}

#[cfg(unix)]
#[test]
fn json_duplicate_key_order_matches_native() {
    set_test_hewpath();
    ensure_native_toolchain();
    assert_inline_source_parity(
        "json_duplicate_key_order",
        r#"
import std.encoding.json;

#[wire]
type Entry {
    a: i64 @1;
    b: i64 @2;
}

fn show(doc: string) -> string {
    match json.decode<Entry>(doc) {
        .Ok(_) => "ok",
        .Err(error) => f"{error}",
    }
}

fn main() {
    // Below the 16-entry threshold: "b" duplicates first, "a" is smallest.
    let small_err = show("{\"b\":1,\"b\":2,\"a\":3,\"a\":4}");
    assert(small_err == "Syntax: line 1, column 20: duplicate key \"a\"");
    println(small_err);
    // Above the 16-entry threshold: same smallest-key + second-offset rule.
    var large = "{\"b\":1,\"b\":2";
    for i in 0..16 {
        large = large + f",\"m{i}\":{i}";
    }
    large = large + ",\"a\":3,\"a\":4}";
    let large_err = show(large);
    assert(large_err == "Syntax: line 1, column 144: duplicate key \"a\"");
    println(large_err);
}
"#,
    );
}

#[cfg(unix)]
#[test]
fn http_router_matches_native() {
    set_test_hewpath();
    ensure_native_toolchain();
    assert_inline_source_parity(
        "http_router",
        include_str!("../../tests/core-acceptance/cases/http-router.hew"),
    );
    assert_inline_source_parity(
        "http_router_edge_cases",
        r#"
import std.net.http.router;

fn show(r: router.Router<string>, method: string, target: string) -> string {
    match r.resolve(method, target) {
        .Ok(m) => {
            var out = "ok:" + m.value + "[";
            for i in 0..m.parameters.len() {
                if i > 0 {
                    out = out + ",";
                }
                out = out + m.parameters[i].0 + "=" + m.parameters[i].1;
            }
            out + "]"
        }
        .Err(error) => "err:" + f"{error}",
    }
}

fn main() {
    var r: router.Router<string> = router.new();
    r.add("POST", "/items/{id}", "post_item").expect("1");
    r.add("GET", "/items/{id}", "get_item").expect("2");
    r.add("DELETE", "/items/featured", "del_featured").expect("3");
    r.add("GET", "/items/featured", "get_featured").expect("4");
    r.add("GET", "/", "root").expect("5");
    r.add("GET", "//", "double").expect("6");
    r.add("GET", "/a//b", "empty_mid").expect("7");
    r.add("GET", "/trail/", "trail").expect("8");
    r.add("GET", "/caf%C3%A9", "cafe").expect("9");
    r.add("GET", "/a%2Fb", "enc_slash").expect("10");
    r.add("GET", "/users/admin/settings", "admin_settings").expect("11");
    r.add("GET", "/users/{id}/profile", "user_profile").expect("12");
    r.add("GET", "/tie/{x}/lit", "tie_param").expect("13");
    r.add("GET", "/tie/lit/{y}", "tie_lit").expect("14");
    r.add("GET", "/multi/{a}/{b}", "multi").expect("15");

    for pair in [
        ("GET", "/"),
        ("GET", "/?q=1%ZZ"),
        ("GET", "//"),
        ("GET", "///"),
        ("GET", "/a//b"),
        ("GET", "/trail/"),
        ("GET", "?a=1"),
        ("GET", "/#frag"),
        ("GET", "/items/42?a=1#frag"),
        ("GET", "/a b#frag"),
        ("GET", "/%ZZ#frag"),
        ("GET", "/a%2Fb"),
        ("GET", "/a/b"),
        ("GET", "/items/a%2Fb"),
        ("GET", "/items/a%00b"),
        ("GET", "/%ZZ/a b"),
        ("GET", "/a b/%ZZ"),
        ("GET", "/a%ZZ b"),
        ("GET", "/items/%FF"),
        ("GET", "/items/%C3%28"),
        ("GET", "/items/%E2%82%AC"),
        ("GET", "/café"),
        ("GET", "/caf%C3%A9"),
        ("GET", "/items/日本語?q=1"),
        ("GET", "/multi/a%2Db/c%2Dd"),
        ("GET", "/no/such/%ZZ"),
        ("PUT", "/items/featured"),
        ("PUT", "/items/42"),
        ("GET", "/users/admin/profile"),
        ("GET", "/tie/lit/lit"),
    ] {
        println(show(r, pair.0, pair.1));
    }

    var big: router.Router<i64> = router.new();
    for i in 0..25 {
        big.add("GET", f"/api/v2/svc-{i}" + "/{id}", i).expect("big");
    }
    println(f"{big.resolve("GET", "/api/v2/svc-24/ok%20go?x=1").expect("last").value}");
}
"#,
    );
}

#[cfg(unix)]
#[test]
fn package_library_tests_run_from_their_own_source_on_both_engines() {
    ensure_native_toolchain();
    let dir = tempfile::tempdir().unwrap();
    let package = dir.path().join("port rates");
    std::fs::create_dir(&package).unwrap();
    std::fs::write(
        package.join("hew.toml"),
        "[package]\nname = \"rates\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
    )
    .unwrap();
    std::fs::write(package.join("rates.hew"), "pub fn toll(n: i64) -> i64 { n * 5 }\n#[test]\nfn crossing() { assert(toll(2) == 10); }\n#[test]\nfn empty() { assert(toll(0) == 0); }\n").unwrap();
    for engine in ["native", "vm"] {
        let run = hew_testutil::run_command_bounded(
            Command::new(hew_binary()).current_dir(dir.path()).args([
                "test",
                "port rates/rates.hew",
                "--engine",
                engine,
            ]),
            format!("test library on {engine}"),
            std::time::Duration::from_mins(2),
        )
        .unwrap();
        assert!(run.status.success(), "{}", describe_output(&run));
        let text = String::from_utf8_lossy(&run.stdout);
        for name in ["crossing", "empty"] {
            assert!(
                text.lines()
                    .any(|line| line.starts_with("ok ") && line.contains(&format!("::{name}"))),
                "{text}"
            );
        }
    }
}
