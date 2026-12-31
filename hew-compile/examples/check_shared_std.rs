//! Compare a fresh compiler with retained libraries across orders and threads.
//! Run from the workspace root with `cargo run --config .github/ci-compiler.toml
//! -p hew-compile --example check_shared_std`. Without file arguments the
//! inputs are all acceptance cases and examples. Pass paths for a focused run.
//! The process keeps only digests after each compile.
use std::collections::BTreeMap;
use std::fmt::Debug;
use std::path::Path;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering::Relaxed};
use std::sync::Arc;
use std::thread;
use std::time::{Duration, Instant};

use hew_compile::{CheckedStd, FrontendOptions, Session};
use sha2::{Digest, Sha256};

type Fingerprint = BTreeMap<&'static str, [u8; 32]>;

fn digest(text: impl AsRef<[u8]>) -> [u8; 32] {
    Sha256::digest(text).into()
}

fn rows<T: Debug>(values: impl IntoIterator<Item = T>) -> [u8; 32] {
    let mut sorted: Vec<_> = values.into_iter().map(|row| format!("{row:?}")).collect();
    sorted.sort_unstable();
    digest(sorted.join("\n"))
}

fn compile(path: &str, options: &FrontendOptions) -> Fingerprint {
    std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| fingerprint(path, options)))
        .unwrap_or_else(|_| BTreeMap::from([("panic", digest(path))]))
}

fn fingerprint(path: &str, options: &FrontendOptions) -> Fingerprint {
    let _variables = hew_types::ty::TypeVarScope::enter();
    let state = hew_compile::run_document_frontend(path, options);
    let mut out = BTreeMap::from([(
        "diagnostics",
        digest(format!(
            "{:?} {:?}",
            state.diagnostics,
            state.stopped.as_ref().map(|e| &e.message)
        )),
    )]);
    let Some(tco) = state.typecheck_result.and_then(|result| result.tco) else {
        return out;
    };
    out.insert(
        "declarations",
        digest(hew_types::dump::dump_defs(&tco.defs)),
    );
    let effects = &tco.suspension_effects;
    macro_rules! compare_effects {
        ($($name:ident),*) => {$(out.insert(stringify!($name),rows(&effects.$name));)*}
    }
    compare_effects!(
        actor_method_inputs,
        send_obligations,
        bodies,
        calls,
        construct_calls,
        fork_transfers,
        call_owners,
        receivers,
        value_operations,
        rendering_operations,
        iteration_operations,
        nonwaiting_generators,
        unresolved_calls,
        confined,
        releases,
        actor_fields,
        constructed_bodies
    );
    if state.stopped.is_none() {
        match Session::from_frontend_options(options).lower_hir_program(&state.program, &tco) {
            Ok(hir) => {
                out.insert("HIR", digest(hew_hir::dump_hir(&hir)));
                let sir = hew_sir::lower_module(&hir, &tco);
                out.insert("SIR", digest(hew_sir::dump_lowering(&sir)));
            }
            Err(e) => {
                out.insert("HIR errors", digest(format!("{e:?}")));
            }
        }
    }
    out
}

fn retained(options: &FrontendOptions) -> FrontendOptions {
    let mut shared = options.clone();
    shared.use_std(|key| Arc::new(CheckedStd::build(key)));
    shared
}

fn difference(a: &Fingerprint, b: &Fingerprint) -> Option<&'static str> {
    a.keys()
        .chain(b.keys())
        .copied()
        .find(|k| a.get(k) != b.get(k))
}

fn diagnose(
    paths: &[String],
    order: &[usize],
    failing: usize,
    expected: &Fingerprint,
    options: &FrontendOptions,
) {
    let last = &paths[failing];
    let replay = |prefix: &[usize]| {
        let shared = retained(options);
        for &id in prefix {
            let _ = compile(&paths[id], &shared);
        }
        difference(expected, &compile(last, &shared))
    };
    if let Some(field) = replay(&[]) {
        eprintln!("unstable alone: {last} ({field})");
        return;
    }
    // Try each single predecessor first, including concurrent requests.
    // For longer histories, minimize by deleting chunks and then single files.
    let mut prefix: Vec<_> = order.iter().copied().filter(|&n| n != failing).collect();
    for &id in prefix.iter().rev() {
        if let Some(field) = replay(&[id]) {
            eprintln!("shortest failing pair: {} -> {last} ({field})", paths[id]);
            return;
        }
    }
    if replay(&prefix).is_none() {
        eprintln!("no serial reproduction for {last}");
        return;
    }
    let mut width = prefix.len() / 2;
    while width > 0 {
        let mut start = 0;
        while start < prefix.len() {
            let mut candidate = prefix.clone();
            candidate.drain(start..(start + width).min(prefix.len()));
            if replay(&candidate).is_some() {
                prefix = candidate;
            } else {
                start += width;
            }
        }
        width /= 2;
    }
    let names: Vec<_> = prefix.iter().map(|&id| paths[id].as_str()).collect();
    eprintln!("reduced failing order: {} -> {last}", names.join(" -> "));
}

#[cfg(unix)]
fn usage() -> (u64, f64) {
    let mut data = std::mem::MaybeUninit::uninit();
    // SAFETY: getrusage writes a complete rusage on success.
    let usage = unsafe {
        assert_eq!(libc::getrusage(libc::RUSAGE_SELF, data.as_mut_ptr()), 0);
        data.assume_init()
    };
    let time = |t: libc::timeval| {
        std::time::Duration::new(
            t.tv_sec.try_into().unwrap(),
            u32::try_from(t.tv_usec).unwrap() * 1000,
        )
    };
    let bytes =
        u64::try_from(usage.ru_maxrss).unwrap() * if cfg!(target_os = "macos") { 1 } else { 1024 };
    (
        bytes,
        (time(usage.ru_stime) + time(usage.ru_utime)).as_secs_f64(),
    )
}

#[cfg(not(unix))]
fn usage() -> (u64, f64) {
    panic!("this measurement tool requires getrusage")
}

fn batch(
    files: &[String],
    order: &[usize],
    jobs: usize,
    options: &FrontendOptions,
) -> Vec<Fingerprint> {
    let next = AtomicUsize::new(0);
    let start = Instant::now();
    let cpu = usage().1;
    let results = thread::scope(|scope| {
        let workers: Vec<_> = (0..jobs)
            .map(|_| {
                thread::Builder::new()
                    .stack_size(hew_compile::COMPILER_STACK_SIZE)
                    .spawn_scoped(scope, || {
                        let mut completed = Vec::new();
                        while let Some(&index) = order.get(next.fetch_add(1, Relaxed)) {
                            let file = &files[index];
                            let result = compile(file, options);
                            completed.push((index, result));
                        }
                        completed
                    })
                    .unwrap()
            })
            .collect();
        let mut results = vec![Fingerprint::new(); files.len()];
        for worker in workers {
            match worker.join() {
                Ok(rows) => {
                    for (index, result) in rows {
                        results[index] = result;
                    }
                }
                Err(_) => std::process::exit(1),
            }
        }
        results
    });
    let (peak, end) = usage();
    eprintln!(
        "threads={jobs} process peak={} MiB cpu={:.3}s wall={:.3}s",
        peak / 1_048_576,
        end - cpu,
        start.elapsed().as_secs_f64()
    );
    results
}

fn collect(dir: &Path, files: &mut Vec<String>) {
    for e in std::fs::read_dir(dir).unwrap() {
        let e = e.unwrap();
        let kind = e.file_type().unwrap();
        if kind.is_dir() {
            collect(&e.path(), files);
        } else if kind.is_file() && e.path().extension().is_some_and(|s| s == "hew") {
            files.push(e.path().into_os_string().into_string().unwrap());
        }
    }
}

fn shuffle(order: &mut [usize], mut seed: u64) {
    for end in (1..order.len()).rev() {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        let index = usize::try_from(seed % u64::try_from(end + 1).unwrap()).unwrap();
        order.swap(end, index);
    }
}

fn run() {
    let mut files: Vec<_> = std::env::args().skip(1).collect();
    if files.is_empty() {
        collect(Path::new("tests/core-acceptance/cases"), &mut files);
        collect(Path::new("examples"), &mut files);
        files.sort();
    }
    assert!(!files.is_empty());
    let options = FrontendOptions {
        module_search_paths: Some(vec![std::env::current_dir().unwrap()]),
        ..Default::default()
    };
    eprintln!("{} programs alone", files.len());
    let ordered: Vec<_> = (0..files.len()).collect();
    let expected = batch(&files, &ordered, 1, &options);
    for (i, expected) in expected.iter().enumerate() {
        assert!(
            !expected.contains_key("panic"),
            "compiler panicked on {} alone",
            files[i]
        );
    }
    let mut failures = BTreeMap::new();
    for jobs in [1, 8] {
        for seed in [0u64, 1, 4623, 4637, 20_261_230] {
            let mut order = ordered.clone();
            match seed {
                0 => eprintln!("file order"),
                1 => {
                    order.reverse();
                    eprintln!("reverse order");
                }
                _ => {
                    shuffle(&mut order, seed);
                    eprintln!("shuffle seed={seed}");
                }
            }
            let actual = batch(&files, &order, jobs, &retained(&options));
            for (pos, &i) in order.iter().enumerate() {
                if let Some(field) = difference(&expected[i], &actual[i]) {
                    eprintln!("{} differs in {field}", files[i]);
                    if failures.insert(i, field).is_some() || failures.len() > 5 {
                        continue;
                    }
                    diagnose(
                        &files,
                        if jobs == 1 { &order[..pos] } else { &order },
                        i,
                        &expected[i],
                        &options,
                    );
                }
            }
        }
    }
    if !failures.is_empty() {
        eprintln!("{} programs differ", failures.len());
        std::process::exit(1);
    }
}

fn main() {
    // Keep the cap active through failure minimization, too.
    let done = AtomicBool::new(false);
    thread::scope(|scope| {
        let guard = scope.spawn(|| {
            while !done.load(Relaxed) {
                if usage().0 > 5_500_000_000 {
                    eprintln!("stopping before the 6 GB memory limit");
                    std::process::exit(2);
                }
                thread::park_timeout(Duration::from_millis(20));
            }
        });
        let result = thread::Builder::new()
            .stack_size(hew_compile::COMPILER_STACK_SIZE)
            .spawn_scoped(scope, run)
            .unwrap()
            .join();
        done.store(true, Relaxed);
        guard.thread().unpark();
        result.unwrap();
    });
}
