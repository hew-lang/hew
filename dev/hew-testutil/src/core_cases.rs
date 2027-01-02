//! The core-acceptance cases that an engine runs, and how they are dealt out.

use std::path::Path;

/// How many shards the cases run in under a WASI engine.
pub const WASI_SHARDS: usize = 64;

/// The engines that run a case as a wasm program: `wasi` everywhere, `module`
/// only as a side module under the wasm host.
pub const WASM_ENGINES: &[&str] = &["wasi", "module"];

/// The ids of the cases below `root` that name one of `engines`, in order.
///
/// # Panics
///
/// Panics if the case manifests cannot be read.
#[must_use]
pub fn engine_cases(root: &Path, engines: &[&str]) -> Vec<String> {
    let mut ids: Vec<_> = std::fs::read_dir(root.join("tests/core-acceptance/cases"))
        .expect("read the core-acceptance cases")
        .map(|entry| entry.expect("read a case entry").path())
        .filter(|path| {
            path.extension()
                .is_some_and(|extension| extension == "toml")
        })
        .filter(|path| {
            std::fs::read_to_string(path)
                .expect("read a case manifest")
                .lines()
                .filter_map(|line| line.strip_prefix("engines = "))
                .any(|line| {
                    engines
                        .iter()
                        .any(|engine| line.contains(&format!("\"{engine}\"")))
                })
        })
        .map(|path| {
            let id = path.file_stem().expect("a case has a name");
            id.to_str().expect("UTF-8 case id").to_owned()
        })
        .collect();
    ids.sort();
    ids
}

/// The WASI shard that runs the case `id` below `root`.
#[must_use]
pub fn wasi_shard(root: &Path, id: &str) -> Option<usize> {
    let position = engine_cases(root, WASM_ENGINES)
        .iter()
        .position(|case| case == id)?;
    Some(position % WASI_SHARDS)
}
