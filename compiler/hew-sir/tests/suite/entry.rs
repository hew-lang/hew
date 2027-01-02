//! Entry selection is a join on the checker-authored plan's declaration.
//!
//! These tests move the fact away from the declaration spelled `main` and
//! prove SIR follows the fact, then remove the fact entirely and prove SIR
//! does not fall back to a name.

use hew_codec::property::Node;
use hew_hir::{lower_program_host_target, HirItem, HirModule, ResolutionCtx, TargetArch};
use hew_sir::{lower_module, lower_module_with_roots, verify_module};
use hew_types::{
    module_registry::ModuleRegistry, Checker, DeclarationKind, DeclarationOccurrence, DefId,
    EntryExitAction, EntryExitPlan, EntryIntegerType, PointerWidth,
};

fn lower_hir(source: &str) -> (HirModule, hew_types::TypeCheckOutput) {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "source must parse before the SIR entry test: {:#?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
    let type_check_output = checker.check_program(&parsed.program);
    let hir = lower_program_host_target(&parsed.program, &type_check_output, &ResolutionCtx);
    assert!(
        hir.diagnostics.is_empty(),
        "source must lower to HIR before the SIR entry test: {:#?}",
        hir.diagnostics
    );
    (hir.module, type_check_output)
}

fn declaration_of(module: &HirModule, name: &str) -> DefId {
    module
        .items
        .iter()
        .find_map(|item| match item {
            HirItem::Function(function) if function.name == name => Some(function.declaration),
            _ => None,
        })
        .unwrap_or_else(|| panic!("source must define `{name}`"))
}

fn integer_entry(entry: DefId) -> EntryExitPlan {
    EntryExitPlan {
        entry,
        action: EntryExitAction::Integer(EntryIntegerType::I64),
    }
}

#[test]
fn property_test_inputs_use_the_checked_pointer_width() {
    let parsed = hew_parser::parse("fn property(_unsigned: usize, _signed: isize) {}");
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let selection = DeclarationOccurrence::new(
        None,
        &parsed.program.items[0].1,
        DeclarationKind::Function,
        0,
    );

    for (arch, width, unsigned_max, signed_min, signed_max) in [
        (
            TargetArch::Wasm32,
            PointerWidth::Bits32,
            u64::from(u32::MAX),
            i64::from(i32::MIN),
            i64::from(i32::MAX),
        ),
        (
            TargetArch::X86_64,
            PointerWidth::Bits64,
            u64::MAX,
            i64::MIN,
            i64::MAX,
        ),
    ] {
        let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
        checker.set_pointer_width(width);
        if arch == TargetArch::Wasm32 {
            checker.enable_wasm_target();
        }
        checker.set_test_entry_selections(vec![selection]);
        let facts = checker.check_program(&parsed.program);
        assert!(facts.errors.is_empty(), "{:?}", facts.errors);
        let mut hir = hew_hir::lower_program(&parsed.program, &facts, &ResolutionCtx, arch);
        assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
        hew_hir::test_entry::install_test_entry_plans(&mut hir.module, &facts.test_entry_plans)
            .expect("install checked test entry");
        let lowered = lower_module(&hir.module, &facts);
        let diagnostics = verify_module(&lowered.module);
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        let [entry] = lowered.module.test_entries.as_slice() else {
            panic!("expected one property test entry for {arch:?}");
        };
        let [unsigned, signed] = entry.properties.as_slice() else {
            panic!("expected usize and isize input shapes for {arch:?}");
        };
        assert_eq!(
            unsigned.nodes[unsigned.root],
            Node::Unsigned { max: unsigned_max },
            "{arch:?}"
        );
        assert_eq!(
            signed.nodes[signed.root],
            Node::Signed {
                min: signed_min,
                max: signed_max,
            },
            "{arch:?}"
        );
    }
}

const TWO_ROOT_FUNCTIONS: &str = r"
    fn start() -> i64 {
        7
    }

    fn main() -> i64 {
        0
    }
    ";

#[test]
fn hir_carries_the_checker_entry_plan_once() {
    let (hir, _type_facts) = lower_hir(TWO_ROOT_FUNCTIONS);
    assert_eq!(
        hir.entry_exit_plan.as_ref().map(|plan| &plan.entry),
        Some(&declaration_of(&hir, "main")),
        "HIR applies the language entry rule and publishes the resolved declaration"
    );
}

#[test]
fn an_entry_fact_naming_a_non_main_declaration_selects_and_lowers_that_callable() {
    let (mut hir, type_facts) = lower_hir(TWO_ROOT_FUNCTIONS);
    hir.entry_exit_plan = Some(integer_entry(declaration_of(&hir, "start")));

    let lowered = lower_module(&hir, &type_facts);
    let entry = lowered
        .module
        .entry_callable
        .expect("the published entry declaration must select a callable");
    assert_eq!(
        lowered
            .module
            .callable(entry)
            .map(|callable| callable.symbol.as_str()),
        Some("__hew_fn_start"),
        "entry selection must follow the HIR fact, not the `main` spelling"
    );
    assert!(
        lowered.module.function_index().function(entry).is_some(),
        "the selected entry must reach a lowered SIR body"
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "an entry that is not spelled `main` must still verify: {:#?}",
        verify_module(&lowered.module)
    );
}

/// Negative control for the test above: with the fact left where HIR put it,
/// the very same source selects `main`. The selection therefore tracks the
/// fact and nothing else.
#[test]
fn the_unmodified_entry_fact_still_selects_main() {
    let lowered = {
        let (hir, type_facts) = lower_hir(TWO_ROOT_FUNCTIONS);
        lower_module(&hir, &type_facts)
    };
    let entry = lowered
        .module
        .entry_callable
        .expect("the root `main` declaration must select a callable");
    assert_eq!(
        lowered
            .module
            .callable(entry)
            .map(|callable| callable.symbol.as_str()),
        Some("__hew_fn_main")
    );
}

/// Fail-closed control: a module with no entry fact has no entry callable even
/// though a root declaration spelled `main` is right there in the table.
///
/// `main` is selected as a root so the table genuinely holds it — without the
/// entry fact nothing demands it, and the control would otherwise pass on an
/// empty table.
#[test]
fn removing_the_entry_fact_leaves_no_entry_callable_to_rediscover_by_name() {
    let (mut hir, type_facts) = lower_hir(TWO_ROOT_FUNCTIONS);
    let main = declaration_of(&hir, "main");
    hir.entry_exit_plan = None;

    let lowered = lower_module_with_roots(&hir, &type_facts, &[main])
        .expect("an exact monomorphic declaration is selectable as a root");
    assert!(
        lowered.module.callables.iter().any(|callable| lowered
            .module
            .defs
            .path(callable.declaration)
            == "main"),
        "the fixture must still contain a callable whose declaration is `main`"
    );
    assert_eq!(
        lowered.module.entry_callable, None,
        "without the HIR fact SIR must not rediscover an entry by symbol"
    );
}

/// A fact that points outside the root unit is admitted by lowering and
/// rejected by the verifier, rather than being silently dropped into `None`.
#[test]
fn an_entry_fact_naming_a_non_root_declaration_is_rejected_by_the_verifier() {
    let (mut hir, type_facts) = lower_hir(TWO_ROOT_FUNCTIONS);
    let start = declaration_of(&hir, "start");
    let start_item = hir
        .items
        .iter()
        .find_map(|item| match item {
            HirItem::Function(function) if function.declaration == start => Some(function.id),
            _ => None,
        })
        .expect("source must define `start`");
    hir.root_item_ids.remove(&start_item);
    hir.entry_exit_plan = Some(integer_entry(start));

    let lowered = lower_module(&hir, &type_facts);
    assert!(
        lowered.module.entry_callable.is_some(),
        "a non-root entry fact must reach the verifier, not vanish"
    );
    let diagnostics = verify_module(&lowered.module);
    assert!(
        diagnostics.iter().any(|diagnostic| matches!(
            &diagnostic.kind,
            hew_sir::SirDiagnosticKind::InvalidEntryCallable { .. }
        )),
        "a non-root entry callable must be rejected: {diagnostics:#?}"
    );
}

const RESULT_ENTRY: &str = r#"enum AppError {
    Failed(string);
}

impl Display for AppError {
    fn fmt(self) -> string {
        match self {
            AppError.Failed(message) => message,
        }
    }
}

impl Error for AppError {
}

fn main() -> Result<(), AppError> {
    let held = "held";
    println(held);
    .Err(AppError.Failed("displayed failure"))
}
"#;

/// A `Result` entry exits through a synthesized adapter: the adapter is the
/// module's entry, the checker's action is consumed and the physical-facing
/// plan is the integer status the adapter returns.
#[test]
fn a_result_entry_exits_through_the_sir_entry_adapter() {
    let (hir, type_facts) = lower_hir(RESULT_ENTRY);
    assert!(
        matches!(
            hir.entry_exit_plan.as_ref().map(|plan| &plan.action),
            Some(EntryExitAction::Result { .. })
        ),
        "the checker selects a Result exit action for this entry"
    );
    let lowered = lower_module(&hir, &type_facts);
    let entry = lowered
        .module
        .entry_callable
        .expect("the Result entry selects an adapter callable");
    let adapter = lowered.module.callable(entry).expect("adapter header");
    assert_eq!(adapter.symbol, "__hew_entry");
    assert_eq!(adapter.instance, hew_sir::CallableInstance::EntryAdapter);
    assert_eq!(adapter.declaration, declaration_of(&hir, "main"));
    assert_eq!(
        lowered
            .module
            .entry_exit_plan
            .as_ref()
            .map(|plan| &plan.action),
        Some(&EntryExitAction::Integer(EntryIntegerType::I64))
    );
    let index = lowered.module.function_index();
    assert!(index.function(entry).is_some(), "the adapter has a body");
    let main = lowered
        .module
        .callable_for_declaration(&declaration_of(&hir, "main"))
        .expect("the source entry keeps its own callable");
    assert!(
        index.function(main.id).is_some(),
        "the source entry body is demanded by the adapter"
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "the adapter must verify: {:#?}",
        verify_module(&lowered.module)
    );
}

/// Negative control: a `Result` action that reaches the verifier was never
/// realized, so the module is refused instead of leaving the exit to codegen.
#[test]
fn a_result_action_reaching_the_verifier_is_rejected() {
    let (hir, type_facts) = lower_hir(RESULT_ENTRY);
    let checker_action = hir
        .entry_exit_plan
        .as_ref()
        .map(|plan| plan.action.clone())
        .expect("checker plan");
    let mut module = lower_module(&hir, &type_facts).module;
    module
        .entry_exit_plan
        .as_mut()
        .expect("lowered plan")
        .action = checker_action;
    let diagnostics = verify_module(&module);
    assert!(
        diagnostics.iter().any(|diagnostic| matches!(
            &diagnostic.kind,
            hew_sir::SirDiagnosticKind::InvalidEntryCallable { reason, .. }
                if reason.contains("entry adapter")
        )),
        "an unrealized Result action must be rejected: {diagnostics:#?}"
    );
}

#[test]
fn generic_entry_display_is_demanded_without_a_source_call() {
    let (hir, facts) = lower_hir(include_str!(
        "../../../../tests/core-acceptance/cases/entry-generic-display.hew"
    ));
    assert!(facts.errors.is_empty(), "{:?}", facts.errors);
    let Some(EntryExitAction::Result {
        display:
            hew_types::EntryDisplayTarget::Declared {
                declaration,
                instance: hew_types::EntryCallableInstance::Generic { type_args },
            },
        ..
    }) = hir.entry_exit_plan.as_ref().map(|plan| &plan.action)
    else {
        panic!("entry must select the generic Display implementation");
    };
    let lowered = lower_module(&hir, &facts);
    assert!(
        verify_module(&lowered.module).is_empty(),
        "{:?}",
        lowered.statuses
    );
    let display = lowered
        .module
        .callables
        .iter()
        .find(|callable| callable.declaration == *declaration)
        .expect("entry adapter demands its Display callable");
    assert!(
        matches!(&display.instance, hew_sir::CallableInstance::Generic(key) if key.type_args == *type_args)
    );
    assert!(
        lowered
            .module
            .function_index()
            .function(display.id)
            .is_some(),
        "the selected Display instance requires a body"
    );
}
