#![no_main]

//! Grows and minimizes the parity oracle's corpus. Each input renders through
//! the parity generator, which must always produce a program the frontend
//! accepts; compile and execution stay in `scripts/fuzz/run-parity.py`.

mod support;

use arbitrary::Unstructured;
use hew_parity_gen as parity;
use hew_parser::Severity;
use libfuzzer_sys::fuzz_target;

fuzz_target!(|data: &[u8]| {
    let program =
        parity::generate(&mut Unstructured::new(data), None).expect("generation never fails");
    let parsed = hew_parser::parse(&program.source);
    let errors: Vec<_> = parsed
        .errors
        .iter()
        .filter(|error| error.severity == Severity::Error)
        .collect();
    assert!(
        errors.is_empty(),
        "generated program does not parse: {errors:?}\n{}",
        program.source
    );
    let mut options = hew_compile::FrontendOptions {
        module_search_paths: Some(support::module_search_paths()),
        ..hew_compile::FrontendOptions::default()
    };
    options.share_std();
    let state = hew_compile::run_source_frontend(&program.source, "generated.hew", &options);
    let checked = state
        .typecheck_result
        .as_ref()
        .and_then(|result| result.tco.as_ref());
    assert!(
        checked.is_some_and(|checked| checked.errors.is_empty()),
        "generated program does not check: {:?} {:?}\n{}",
        state.stopped,
        checked.map(|checked| &checked.errors),
        program.source
    );
});
