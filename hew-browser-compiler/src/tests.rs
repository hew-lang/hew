//! Compile the selected entries of each module together. Keep their ordinals
//! with the module so running a single test never renumbers the dispatcher.
use super::{Compiler, Diagnostic, Module};
use hew_compile::FrontendOptions;
use hew_test_runner::discovery::{entries, selections, TestCase};
use hew_test_runner::runner::{
    groups, RunOptions, Schedule, ScheduleOptions, DEFAULT_CASES, DEFAULT_STEP_BUDGET,
    DEFAULT_TEST_TIMEOUT,
};
use hew_test_runner::{parse_seed, select, TestPartition};
use serde::Deserialize;
use std::path::Path;
use std::time::Duration;

#[derive(Default, Deserialize)]
#[serde(default, deny_unknown_fields)]
pub(super) struct Options {
    filter: Option<String>,
    partition: Option<String>,
    ignored: bool,
    include_ignored: bool,
    pub show_output: bool,
    cases: Option<std::num::NonZeroU32>,
    seed: Option<String>,
    schedule: Option<String>,
    schedules: u32,
    step_budget: Option<u64>,
    timeout_ms: Option<u64>,
    paths: Option<Vec<String>>,
}

impl Options {
    fn policy(&self) -> Result<RunOptions<'static>, String> {
        let schedule = match self.schedule.as_deref() {
            None | Some("fifo") => Schedule::Fifo,
            Some("random") => Schedule::Random,
            Some(other) => return Err(format!("unknown schedule {other}")),
        };
        Ok(RunOptions {
            root: Path::new(""),
            engine: "native",
            cases: self.cases.unwrap_or(DEFAULT_CASES).get(),
            include_ignored: self.ignored || self.include_ignored,
            step_budget: self.step_budget.unwrap_or(DEFAULT_STEP_BUDGET),
            timeout: self
                .timeout_ms
                .map_or(DEFAULT_TEST_TIMEOUT, Duration::from_millis),
            schedules: ScheduleOptions {
                schedule,
                seed: self.seed.as_deref().map(parse_seed).transpose()?,
                explore: self.schedules,
            },
        })
    }
}

pub(super) struct Program {
    pub code: js_sys::WebAssembly::Module,
    pub properties: Vec<Vec<hew_codec::property::Shape>>,
}

pub(super) struct Plan {
    pub tests: Vec<TestCase>,
    pub slots: Vec<Option<(usize, usize)>>,
    pub modules: Vec<Option<Program>>,
    pub diagnostics: Vec<Diagnostic>,
    pub policy: RunOptions<'static>,
    pub show_output: bool,
}

impl Compiler {
    pub(super) fn plan(
        &self,
        paths: Vec<String>,
        contents: Vec<String>,
        options: Options,
        mut emit: impl FnMut(serde_json::Value) -> Result<(), wasm_bindgen::JsValue>,
    ) -> Result<Plan, wasm_bindgen::JsValue> {
        use hew_test_runner::{output, test_identity, test_selector};
        let policy = options.policy()?;
        let mut files: Vec<_> = paths
            .iter()
            .filter(|file| {
                hew_analysis::test_discovery::is_source(Path::new(file))
                    && !file.split('/').any(hew_analysis::test_discovery::excluded)
            })
            .cloned()
            .collect();
        files.sort();
        let mut diagnostics = Vec::new();
        let Some(entry) = files.first() else {
            if paths.len() != contents.len() {
                return Err("expected one source per path".into());
            }
            return Ok(Plan {
                tests: vec![],
                slots: vec![],
                modules: vec![],
                diagnostics,
                policy,
                show_output: options.show_output,
            });
        };
        let (_, mut opts) = self.documents(entry, paths, contents)?;
        opts.documents.share(&hew_compile::SharedSources::default());
        opts.no_typecheck = true;
        let mut tests = Vec::new();
        let mut peers = std::collections::BTreeMap::new();
        let selections = options
            .paths
            .filter(|p| !p.is_empty())
            .unwrap_or_else(|| vec![String::new()]);
        let (roots, names): (Vec<_>, Vec<_>) = selections
            .into_iter()
            .map(|path| {
                let (file, name) = hew_test_runner::split_selector(path.into(), false);
                let relative = file.strip_prefix(".").unwrap_or(&file);
                (relative.to_string_lossy().into_owned(), name)
            })
            .unzip();
        for file in files {
            if !roots.iter().any(|root| Path::new(&file).starts_with(root)) {
                continue;
            }
            let path = Path::new("/project").join(&file);
            if !peers.contains_key(&path) {
                let main = path.to_string_lossy();
                let mut state = hew_compile::run_document_frontend(&main, &opts);
                if state.stopped.is_some() {
                    diagnostics.extend(
                        state
                            .diagnostics
                            .into_iter()
                            .map(hew_wasm::diagnostics::frontend_diagnostic_to_wasm),
                    );
                    continue;
                }
                peers.extend(entries(&mut state.program, &main, &path, false, &opts));
            }
            for mut test in peers.remove(&path).unwrap_or_default() {
                test.file = file.clone();
                tests.push(test);
            }
        }
        let partition = options
            .partition
            .as_deref()
            .map(TestPartition::parse)
            .transpose()?;
        // An empty selection is a normal state while editing.
        let _ = select(
            &mut tests,
            policy.root,
            &roots,
            &names,
            options.ignored,
            partition,
            options.filter.as_deref(),
        );
        let mut listed: Vec<_> = tests.iter().collect();
        listed.sort_by_cached_key(|t| test_identity(t, policy.root));
        for test in listed {
            emit(output::discovered(
                &test_identity(test, policy.root),
                &test_selector(test),
                test.ignored,
                test.ignore_reason.as_deref(),
            ))?;
        }
        opts.no_typecheck = false;
        let mut slots = vec![None; tests.len()];
        let mut modules = Vec::new();
        for group in groups(&tests) {
            let mut selected = Vec::new();
            for (index, test) in group {
                if !test.skipped(policy.include_ignored) {
                    slots[index] = Some((modules.len(), selected.len()));
                    selected.push(test);
                }
            }
            if let Some(first) = selected.first() {
                let start = diagnostics.len();
                let module = self.test_module(&first.file, &mut opts, &selected, &mut diagnostics);
                let error = module.is_none().then(|| {
                    diagnostics[start..]
                        .iter()
                        .filter(|d| d.severity == "error")
                        .map(|d| d.message.as_str())
                        .collect::<Vec<_>>()
                        .join("\n")
                });
                for group in selected.chunk_by(|a, b| a.file == b.file) {
                    let names = group.iter().map(|t| t.name.clone()).collect::<Vec<_>>();
                    emit(output::compiled(&group[0].file, &names, error.as_deref()))?;
                }
                modules.push(match module {
                    Some((bytes, properties)) => Some(Program {
                        code: js_sys::WebAssembly::Module::new(&js_sys::Uint8Array::from(
                            bytes.as_slice(),
                        ))?,
                        properties,
                    }),
                    None => None,
                });
            }
        }
        Self::relative_paths(&mut diagnostics);
        Ok(Plan {
            tests,
            slots,
            modules,
            diagnostics,
            policy,
            show_output: options.show_output,
        })
    }

    fn test_module(
        &self,
        entry: &str,
        opts: &mut FrontendOptions,
        selected: &[&TestCase],
        all: &mut Vec<Diagnostic>,
    ) -> Option<Module> {
        (opts.test_entry_selections, opts.host_admission) = selections(selected);
        let mut diagnostics = Vec::new();
        let main = format!("/project/{entry}");
        let module = self.emit(entry, &main, opts, &mut diagnostics, &mut Vec::new());
        all.extend(diagnostics);
        module
    }
}
