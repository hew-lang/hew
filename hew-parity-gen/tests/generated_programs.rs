use arbitrary::Unstructured;
use hew_compile::{run_source_frontend, FrontendOptions};

#[test]
fn a_generated_program_with_iterator_methods_checks() {
    let program = hew_parity_gen::generate(&mut Unstructured::new(&[0x60, 0x21, 0xfa]), None)
        .expect("generate iterator adapter regression");
    assert!(program.source.contains(".filter("), "{}", program.source);
    let state = run_source_frontend(
        &program.source,
        "generated.hew",
        &FrontendOptions::default(),
    );
    let checked = state
        .typecheck_result
        .as_ref()
        .and_then(|result| result.tco.as_ref())
        .expect("the program reaches the checker");
    assert!(checked.errors.is_empty(), "{:?}", checked.errors);
}
