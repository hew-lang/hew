#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;
use crate::compile_time::ConstantValue;
use proptest::prelude::*;
use std::fmt::Write as _;

#[test]
fn const_overflow_across_dependency_is_checker_diagnostic() {
    let output = check_source(
        "const B: i8 = 127;\n\
         const A: i8 = B + 1;\n\
         fn main() { println(A); }",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::ConstInitializer
                && error.message.contains("overflows declared type")),
        "{:#?}",
        output.errors
    );
}

#[test]
fn const_dependency_cycle_is_checker_diagnostic() {
    let output = check_source(
        "const A: i64 = B + 1;\n\
         const B: i64 = A + 1;\n\
         fn main() { println(A); }",
    );
    let cycle_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|error| {
            error.kind == TypeErrorKind::ConstInitializer
                && error.message.contains("cyclic constant initializer")
        })
        .collect();
    assert_eq!(cycle_errors.len(), 1, "{:#?}", output.errors);
    assert!(
        output.typed_constants.is_empty(),
        "cyclic constants must not publish evaluated values: {:#?}",
        output.typed_constants
    );
}

#[test]
fn const_lasso_into_cycle_reports_cycle_once_without_spurious_unknown_const() {
    let output = check_source(
        "const C: i64 = B + 1;\n\
         const B: i64 = A + 1;\n\
         const A: i64 = B + 1;\n\
         fn main() { println(C); }",
    );
    assert_eq!(output.errors.len(), 1, "{:#?}", output.errors);
    assert_eq!(output.errors[0].kind, TypeErrorKind::ConstInitializer);
    assert!(
        output.errors[0]
            .message
            .contains("cyclic constant initializer"),
        "{:#?}",
        output.errors
    );
}

#[test]
fn const_computed_default_width_adapts_to_narrower_use() {
    let output = check_source(
        "const N: i64 = 2 + 1;\n\
         fn main() { let x: u8 = N; println(x); }",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let n_id = output
        .defs
        .lookup_path("N")
        .or_else(|| {
            output
                .typed_constants
                .keys()
                .find(|id| output.defs.name(**id).as_str() == "N")
                .copied()
        })
        .expect("N DefId");
    let constant = output
        .typed_constants
        .get(&n_id)
        .expect("N must be evaluated into typed_constants");
    assert_eq!(constant.ty, ResolvedTy::I64);
    assert_eq!(constant.value, ConstantValue::Integer(3));
    assert!(
        output
            .numeric_operand_coercions
            .values()
            .any(|ty| *ty == Ty::U8),
        "use site `N` must coerce to u8: {:#?}",
        output.numeric_operand_coercions
    );
}

#[test]
fn const_reverse_declaration_order_default_width_adapts() {
    let output = check_source(
        "const M: u8 = N;\n\
         const N: i64 = 2 + 1;\n\
         fn main() { println(M); }",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let m_id = output
        .typed_constants
        .keys()
        .find(|id| output.defs.name(**id).as_str() == "M")
        .copied()
        .expect("M evaluated");
    assert_eq!(output.typed_constants[&m_id].ty, ResolvedTy::U8);
    assert_eq!(
        output.typed_constants[&m_id].value,
        ConstantValue::Integer(3)
    );
}

#[test]
fn const_explicit_width_computed_expression_does_not_adapt() {
    let output = check_source(
        "const N: i32 = 2 + 1;\n\
         fn main() { let x: u8 = N; println(x); }",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("cannot implicitly convert")),
        "{:#?}",
        output.errors
    );
}

#[test]
fn const_aggregate_field_overflow_is_checker_diagnostic() {
    let output = check_source(
        "type Small { x: i8; y: i64; }\n\
         const P: Small = Small { x: 127 + 1, y: 0 };\n\
         fn main() { println(P.y); }",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::ConstInitializer
                && error.message.contains("overflows declared type")),
        "{:#?}",
        output.errors
    );
}

#[test]
fn const_computed_repeat_count_works_in_array_repeat() {
    let output = check_source(
        "const N: i64 = 2 + 1;\n\
         fn main() { let a: [i64; 3] = [0; N]; println(a[0]); }",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn const_integer_failures_emit_checker_diagnostics() {
    for source in [
        "const BAD: u8 = 0 - 1; fn main() {}",
        "const BAD: i8 = 127 + 1; fn main() {}",
        "const BAD: i64 = 1 / 0; fn main() {}",
        "const BAD: u8 = 256; fn main() {}",
    ] {
        let output = check_source(source);
        assert!(
            !output.errors.is_empty(),
            "expected checker error for {source}"
        );
    }
}

#[test]
fn const_cross_module_dependency_and_adaptation() {
    let dep_source = "pub const BASE: i64 = 1 + 2;";
    let dep_parsed = hew_parser::parse(dep_source);
    assert!(dep_parsed.errors.is_empty(), "{:?}", dep_parsed.errors);

    let root_source = "import dep;\n\
         const DERIVED: u8 = dep.BASE;\n\
         fn main() { let x: u8 = dep.BASE; println(x); println(DERIVED); }";
    let mut root_parsed = hew_parser::parse(root_source);
    assert!(root_parsed.errors.is_empty(), "{:?}", root_parsed.errors);
    for (item, _) in &mut root_parsed.program.items {
        if let Item::Import(imp) = item {
            imp.resolved_items = Some(dep_parsed.program.items.clone().into());
        }
    }

    let mut mg = ModuleGraph::new(ModulePath::root());
    let dep_path = ModulePath::new(["dep"]);
    mg.add_module(Module {
        id: dep_path.clone(),
        items: dep_parsed.program.items.into(),
        imports: Vec::new(),
        source_paths: Vec::new(),
        doc: None,
    })
    .expect("add dep module");
    mg.add_module(Module {
        id: ModulePath::root(),
        items: Vec::new().into(),
        imports: vec![hew_parser::module::ModuleImport {
            target: dep_path.clone(),
            spec: None,
            span: 0..0,
        }],
        source_paths: Vec::new(),
        doc: None,
    })
    .expect("add root module");
    mg.topo_order = vec![dep_path, ModulePath::root()];

    let mut program = root_parsed.program;
    program.module_graph = Some(mg);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&program);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let derived_id = output
        .typed_constants
        .keys()
        .find(|id| output.defs.name(**id).as_str() == "DERIVED")
        .copied()
        .expect("DERIVED evaluated");
    assert_eq!(output.typed_constants[&derived_id].ty, ResolvedTy::U8);
    assert_eq!(
        output.typed_constants[&derived_id].value,
        ConstantValue::Integer(3)
    );
}

#[derive(Clone, Copy, Debug)]
enum DagOp {
    Add,
    Sub,
    Mul,
}

#[derive(Clone, Debug)]
enum DagNode {
    Literal(i64),
    BinOp {
        op: DagOp,
        left: usize,
        right: usize,
    },
}

fn eval_dag_ground_truth(nodes: &[DagNode]) -> Vec<i128> {
    let mut values = Vec::with_capacity(nodes.len());
    for node in nodes {
        let val = match *node {
            DagNode::Literal(v) => i128::from(v),
            DagNode::BinOp { op, left, right } => {
                let l = values[left];
                let r = values[right];
                match op {
                    DagOp::Add => l + r,
                    DagOp::Sub => l - r,
                    DagOp::Mul => l * r,
                }
            }
        };
        values.push(val);
    }
    values
}

fn format_dag_node(node: &DagNode) -> String {
    match *node {
        DagNode::Literal(v) => {
            if v < 0 {
                format!("({v})")
            } else {
                format!("{v}")
            }
        }
        DagNode::BinOp { op, left, right } => {
            let op_str = match op {
                DagOp::Add => "+",
                DagOp::Sub => "-",
                DagOp::Mul => "*",
            };
            format!("C{left} {op_str} C{right}")
        }
    }
}

fn acyclic_const_dag_strategy() -> impl Strategy<Value = (Vec<DagNode>, Vec<usize>)> {
    (2usize..=8).prop_flat_map(|n| {
        let mut nodes_strat: Vec<BoxedStrategy<DagNode>> = Vec::with_capacity(n);
        for i in 0..n {
            if i == 0 {
                nodes_strat.push((-5i64..=5).prop_map(DagNode::Literal).boxed());
            } else {
                let op_strat = prop_oneof![Just(DagOp::Add), Just(DagOp::Sub), Just(DagOp::Mul)];
                let bin_strat = (op_strat, 0..i, 0..i)
                    .prop_map(|(op, left, right)| DagNode::BinOp { op, left, right });
                let lit_strat = (-5i64..=5).prop_map(DagNode::Literal);
                nodes_strat.push(prop_oneof![1 => lit_strat, 3 => bin_strat].boxed());
            }
        }
        let perm_strat = Just((0..n).collect::<Vec<_>>()).prop_shuffle();
        (nodes_strat, perm_strat)
    })
}

fn cyclic_const_graph_strategy() -> impl Strategy<Value = (Vec<Vec<usize>>, Vec<usize>)> {
    (1usize..=7).prop_flat_map(|n| {
        let cycle_len_strat = 1..=n;
        let nodes_perm = Just((0..n).collect::<Vec<_>>()).prop_shuffle();
        (
            cycle_len_strat,
            nodes_perm,
            prop::collection::vec((0..n, 0..n), 0..=n),
        )
            .prop_map(move |(cycle_len, perm, extra_edges)| {
                let mut adj = vec![Vec::new(); n];
                // Plant a guaranteed cycle over the first `cycle_len` indices of `perm`.
                for pos in 0..cycle_len {
                    let from = perm[pos];
                    let to = perm[(pos + 1) % cycle_len];
                    adj[from].push(to);
                }
                for (u, v) in extra_edges {
                    if !adj[u].contains(&v) {
                        adj[u].push(v);
                    }
                }
                (adj, perm)
            })
    })
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(64))]

    #[test]
    fn prop_acyclic_const_dag_evaluates_equivalently_in_any_declaration_order(
        (nodes, decl_order) in acyclic_const_dag_strategy()
    ) {
        let expected = eval_dag_ground_truth(&nodes);
        let mut source = String::new();
        for &idx in &decl_order {
            let _ = writeln!(source, "const C{idx}: i64 = {};", format_dag_node(&nodes[idx]));
        }
        let last = nodes.len() - 1;
        if (0..=255).contains(&expected[last]) {
            let _ = writeln!(source, "fn main() {{ let x: u8 = C{last}; println(x); }}");
        } else {
            let _ = writeln!(source, "fn main() {{ println(C{last}); }}");
        }

        let output = check_source(&source);
        prop_assert!(
            output.errors.is_empty(),
            "unexpected errors for source:\n{source}\nerrors: {:#?}",
            output.errors
        );

        for (idx, &exp) in expected.iter().enumerate() {
            let name = format!("C{idx}");
            let def_id = output
                .typed_constants
                .keys()
                .find(|id| output.defs.name(**id).as_str() == name)
                .copied();
            prop_assert!(def_id.is_some(), "missing {name} in typed_constants");
            let constant = &output.typed_constants[&def_id.unwrap()];
            prop_assert_eq!(&constant.ty, &ResolvedTy::I64);
            prop_assert_eq!(&constant.value, &ConstantValue::Integer(exp));
        }
    }

    #[test]
    fn prop_cyclic_const_graph_always_emits_cycle_diagnostic(
        (adj, decl_order) in cyclic_const_graph_strategy()
    ) {
        let mut source = String::new();
        for &idx in &decl_order {
            if adj[idx].is_empty() {
                let _ = writeln!(source, "const C{idx}: i64 = 1;");
            } else {
                let expr = adj[idx]
                    .iter()
                    .map(|dep| format!("C{dep}"))
                    .collect::<Vec<_>>()
                    .join(" + ");
                let _ = writeln!(source, "const C{idx}: i64 = {expr};");
            }
        }
        source.push_str("fn main() {}\n");

        let output = check_source(&source);
        prop_assert!(
            output.errors.iter().any(|error| {
                error.kind == TypeErrorKind::ConstInitializer
                    && error.message.contains("cyclic constant initializer")
            }),
            "expected cycle diagnostic for source:\n{source}\nerrors: {:#?}",
            output.errors
        );
    }
}
