//! Arbitrary Hew source through the front end with the host check of
//! `hew build` and of `hew generate`. A refusal is ordinary; panics, timeouts
//! and runaway memory are findings.
#![no_main]

use hew_compile::HostAdmission;
use hew_types::module_registry::stdlib_search_paths;
use libfuzzer_sys::fuzz_target;

fn run(source: &str, host_admission: HostAdmission) {
    let source = source.to_owned();
    std::thread::Builder::new()
        .stack_size(hew_compile::COMPILER_STACK_SIZE)
        .spawn(move || {
            let paths = stdlib_search_paths();
            assert!(!paths.is_empty(), "no std root; set HEW_STD");
            let options = hew_compile::FrontendOptions {
                module_search_paths: Some(paths),
                host_admission,
                ..hew_compile::FrontendOptions::default()
            };
            let _ = hew_compile::run_source_frontend(&source, "hew-fuzz-input.hew", &options);
        })
        .expect("spawn compiler thread")
        .join()
        .unwrap_or_else(|panic| std::panic::resume_unwind(panic));
}

fuzz_target!(|data: &[u8]| {
    if let Ok(source) = std::str::from_utf8(data) {
        run(source, HostAdmission::ProcessEntry);
        run(source, HostAdmission::Generate);
    }
});
