//! Expose plain objects so the caller owns the bytes and diagnostic data.
use super::{CompileResult, Compiler};
use wasm_bindgen::prelude::*;

#[wasm_bindgen(typescript_custom_section)]
const TYPES: &str = r#"
export interface Span { start: number; end: number }
export interface DiagnosticNote {
  span: Span;
  start_offset: number;
  end_offset: number;
  message: string;
  source_module?: string;
}
export interface Diagnostic extends DiagnosticNote {
  severity: "warning" | "error";
  channel: "user" | "limitation" | "internal" | "environment";
  phase: string;
  kind: string;
  source_hash?: string;
  notes: DiagnosticNote[];
  suggestions: string[];
  fixes: {
    title: string;
    applicability: "machine_applicable" | "maybe_incorrect" | "has_placeholders";
    edits: { span: Span; new_text: string }[];
  }[];
}
export interface CompileResult {
  diagnostics: Diagnostic[];
  bytes?: Uint8Array;
  /** Project files that the program imports; empty when it did not compile. */
  used_files: string[];
}
"#;

#[wasm_bindgen]
extern "C" {
    #[wasm_bindgen(typescript_type = "CompileResult")]
    pub type WebResult;
}

impl CompileResult {
    fn into_web(self) -> Result<WebResult, JsValue> {
        let result = js_sys::Object::new();
        let json = serde_json::to_string(&self.diagnostics).map_err(|e| e.to_string())?;
        js_sys::Reflect::set(&result, &"diagnostics".into(), &js_sys::JSON::parse(&json)?)?;
        let used_files: js_sys::Array = self.used_files.iter().map(JsValue::from).collect();
        js_sys::Reflect::set(&result, &"used_files".into(), &used_files)?;
        if let Some(bytes) = self.bytes {
            js_sys::Reflect::set(
                &result,
                &"bytes".into(),
                &js_sys::Uint8Array::from(bytes.as_slice()),
            )?;
        }
        Ok(result.unchecked_into())
    }
}

#[wasm_bindgen]
impl Compiler {
    #[wasm_bindgen(js_name = compile)]
    pub fn compile_web(&self, source: &str) -> Result<WebResult, JsValue> {
        self.compile(source).into_web()
    }

    #[wasm_bindgen(js_name = compile_project)]
    pub fn compile_project_web(
        &self,
        entry: &str,
        paths: Vec<String>,
        contents: Vec<String>,
    ) -> Result<WebResult, JsValue> {
        self.compile_project(entry, paths, contents).into_web()
    }
}

use super::tests::Plan;
use hew_test_runner::runner::{
    ignored, judge_run, property_bytes, run_case, summarize, Attempt, BinaryRunOutcome, Evidence,
};
use hew_test_runner::{output, test_identity};
use js_sys::Uint8Array;
use serde::Deserialize;
use serde_json::json;

#[wasm_bindgen(typescript_custom_section)]
const TEST_TYPES: &str = r#"
export interface TestOptions {
  onEvent?: (event: TestEvent) => void;
  paths?: string[];
  filter?: string;
  partition?: string;
  ignored?: boolean;
  include_ignored?: boolean;
  show_output?: boolean;
  cases?: number;
  seed?: string;
  schedule?: "fifo" | "random";
  schedules?: number;
  step_budget?: number;
  timeout_ms?: number;
}
export interface TestInfo extends Span {
  identity: string;
  selector: string;
  name: string;
  file: string;
  ignored: boolean;
  ignore_reason: string | null;
  real_time: boolean;
}
export interface TestResult extends TestInfo {
  event: "test_finished";
  outcome: "passed" | "failed" | "ignored";
  kind: string | null;
  reason: string | null;
  message: string | null;
  output: string;
  duration_ms: number;
  report: {
    outcome: string; status: number; fault_kind: string | null;
    fault_code: number | null; message: string | null;
    site: { file: string; line: number; col: number } | null;
    assertion: { operator: string; left: string; right: string } | null;
    schedule: string | null; seed: string | null;
    steps: number | null; virtual_time_ms: number | null;
  } | null;
  text: string;
}
export type TestEvent =
  | { event: "test_discovered"; identity: string; selector: string; ignored: boolean; ignore_reason: string | null }
  | { event: "file_compiled"; file: string; tests: string[]; ok: boolean; diagnostics: string | null }
  | { event: "run_started"; tests: number }
  | { event: "test_started"; identity: string; selector: string }
  | TestResult
  | { event: "run_finished"; passed: number; failed: number; ignored: number }
  | { event: "error"; message: string };
export interface TestSummary {
  cancelled: boolean;
  passed: number;
  failed: number;
  ignored: number;
  text: string;
}
export interface TestRun {
  runtime: WebAssembly.Module;
  runInWorker: typeof import("@hew-lang/wasm-host").runInWorker;
  createWorker: () => import("@hew-lang/wasm-host").WorkerLike;
  files?: import("@hew-lang/wasm-host").Files;
  signal?: AbortSignal;
  onEvent?: (event: TestEvent) => void;
  only?: string;
  seed?: string;
}
"#;

#[wasm_bindgen]
extern "C" {
    #[wasm_bindgen(typescript_type = "TestOptions")]
    pub type TestOptions;
    #[wasm_bindgen(typescript_type = "TestRun")]
    pub type TestRun;
    #[wasm_bindgen(typescript_type = "TestInfo[]")]
    pub type TestList;
    #[wasm_bindgen(typescript_type = "TestSummary")]
    pub type Summary;
    #[wasm_bindgen(typescript_type = "Diagnostic[]")]
    pub type Diagnostics;
}

#[wasm_bindgen(module = "/src/test_host.js")]
extern "C" {
    type TestHost;
    #[wasm_bindgen(constructor)]
    fn new(options: &TestRun, project: &JsValue) -> TestHost;
    #[wasm_bindgen(method, catch)]
    async fn execute(
        this: &TestHost,
        program: &js_sys::WebAssembly::Module,
        ordinal: usize,
        driver: Option<String>,
        timeout: f64,
        property: Option<Uint8Array>,
    ) -> Result<JsValue, JsValue>;
    #[wasm_bindgen(method, getter)]
    fn cancelled(this: &TestHost) -> bool;
    #[wasm_bindgen(method)]
    fn close(this: &TestHost);
}

struct Lease(TestHost);
impl Drop for Lease {
    fn drop(&mut self) {
        self.0.close();
    }
}

#[wasm_bindgen]
pub struct TestSuite {
    plan: Plan,
    project: JsValue,
    info: Vec<serde_json::Value>,
}

#[wasm_bindgen]
impl Compiler {
    /// Compile all selected test modules in a virtual project.
    pub fn compile_tests(
        &self,
        paths: Vec<String>,
        contents: Vec<String>,
        options: Option<TestOptions>,
    ) -> Result<TestSuite, JsValue> {
        let opts: JsValue = options.map_or_else(|| js_sys::Object::new().into(), Into::into);
        let events = Events::new(&opts)?;
        let project = js_sys::JSON::parse(
            &json!(paths
                .iter()
                .zip(&contents)
                .collect::<std::collections::BTreeMap<_, _>>())
            .to_string(),
        )?;
        let settings = serde_json::from_str(&String::from(js_sys::JSON::stringify(&opts)?))
            .map_err(|e| events.error(&e.to_string()))?;
        let plan = self
            .plan(paths, contents, settings, |event| events.send(&event))
            .map_err(|err| match err.as_string() {
                Some(message) => events.error(&message),
                None => err,
            })?;
        let info = plan
            .tests
            .iter()
            .map(|test| {
                let span = test.occurrence.span();
                json!({
                    "identity":test_identity(test,plan.policy.root),
                    "selector":hew_test_runner::test_selector(test),
                    "name":test.name, "file":test.file,
                    "start":span.start,"end":span.end,
                    "ignored":test.ignored,"ignore_reason":test.ignore_reason,
                    "real_time":test.clock==hew_test_runner::discovery::TestClock::RealTime
                })
            })
            .collect();
        Ok(TestSuite {
            plan,
            info,
            project,
        })
    }
}

struct Events(Option<js_sys::Function>);
impl Events {
    fn new(options: &JsValue) -> Result<Self, JsValue> {
        let callback = js_sys::Reflect::get(options, &"onEvent".into())?;
        Ok(Self(callback.dyn_into().ok()))
    }
    fn send(&self, event: &serde_json::Value) -> Result<(), JsValue> {
        if let Some(callback) = &self.0 {
            callback.call1(
                &JsValue::UNDEFINED,
                &js_sys::JSON::parse(&event.to_string())?,
            )?;
        }
        Ok(())
    }
    fn error(&self, message: &str) -> JsValue {
        self.send(&output::error(message))
            .err()
            .unwrap_or_else(|| message.into())
    }
}

#[derive(Deserialize)]
struct Run {
    status: String,
    #[serde(rename = "exitCode")]
    exit: Option<i32>,
    error: Option<String>,
    output: String,
    report: Option<String>,
}

impl TestHost {
    async fn attempt(
        &self,
        test: &hew_test_runner::discovery::TestCase,
        program: &js_sys::WebAssembly::Module,
        ordinal: usize,
        budget: u64,
        attempt: Attempt<'_>,
    ) -> Result<Evidence, JsValue> {
        let input = attempt
            .property
            .map(|args| Uint8Array::from(property_bytes(args).as_slice()));
        let response = self
            .execute(
                program,
                ordinal,
                attempt.execution.environment(budget),
                attempt.timeout.as_secs_f64() * 1000.,
                input,
            )
            .await?;
        let run: Run = serde_json::from_str(&response.as_string().unwrap_or_default())
            .map_err(|e| e.to_string())?;
        let report = run.report.and_then(|s| serde_json::from_str(&s).ok());
        let stdout = run.output;
        let result = match run.status.as_str() {
            "budget" => Ok(BinaryRunOutcome::Timeout {
                stdout,
                stderr: String::new(),
            }),
            "exited" if run.exit == Some(0) && run.error.is_none() => {
                Ok(BinaryRunOutcome::Success { stdout })
            }
            "exited" | "trapped" => Ok(BinaryRunOutcome::Failed {
                stdout,
                stderr: run.error.unwrap_or_default(),
                exit_code: run.exit.unwrap_or(1),
                signal: None,
            }),
            _ => Err(run.error.unwrap_or_default()),
        };
        let (outcome, output) = judge_run(test, result, attempt.timeout, report.as_ref());
        Ok((outcome, output, report))
    }
}

#[wasm_bindgen]
impl TestSuite {
    #[wasm_bindgen(getter)]
    pub fn tests(&self) -> Result<TestList, JsValue> {
        Ok(js_sys::JSON::parse(&json!(self.info).to_string())?.unchecked_into())
    }

    #[wasm_bindgen(getter)]
    pub fn diagnostics(&self) -> Result<Diagnostics, JsValue> {
        Ok(js_sys::JSON::parse(&json!(self.plan.diagnostics).to_string())?.unchecked_into())
    }

    /// Run all compiled tests or one exact identity. Cancellation keeps completed results.
    pub async fn run(&self, options: TestRun) -> Result<Summary, JsValue> {
        let events = Events::new(&options)?;
        let only = js_sys::Reflect::get(&options, &"only".into())?.as_string();
        let mut policy = self.plan.policy;
        if let Some(seed) = js_sys::Reflect::get(&options, &"seed".into())?.as_string() {
            policy.schedules.seed =
                Some(hew_test_runner::parse_seed(&seed).map_err(|e| events.error(&e))?);
        }
        let mut selected = Vec::new();
        for (i, test) in self.plan.tests.iter().enumerate() {
            if only
                .as_ref()
                .is_some_and(|name| self.info[i]["identity"] != *name)
            {
                continue;
            }
            let slot = self.plan.slots[i];
            if slot.is_some_and(|(id, _)| self.plan.modules[id].is_none()) {
                continue;
            }
            selected.push((i, test, slot));
        }
        if only.is_some() && selected.is_empty() {
            return Err(events.error("No compiled test matches the requested identity."));
        }
        let lease = Lease(TestHost::new(&options, &self.project));
        let host = &lease.0;
        let mut results = Vec::new();
        let mut text = output::heading(selected.len());
        events.send(&output::started(selected.len()))?;

        for (index, test, slot) in selected {
            if host.cancelled() {
                break;
            }
            events.send(&output::test_started(test, policy.root))?;
            let result = if let Some((module, ordinal)) = slot {
                let program = self.plan.modules[module]
                    .as_ref()
                    .expect("selected compiled module");
                let run = run_case(
                    test,
                    &program.properties[ordinal],
                    &policy,
                    async |attempt| {
                        host.attempt(test, &program.code, ordinal, policy.step_budget, attempt)
                            .await
                    },
                )
                .await;
                if host.cancelled() {
                    break;
                }
                run?
            } else {
                ignored(test)
            };
            let line = output::render_test(&result, policy.root, false, self.plan.show_output);
            text.push_str(&line);
            let mut event = output::finished(&result, policy.root);
            event
                .as_object_mut()
                .unwrap()
                .extend(self.info[index].as_object().unwrap().clone());
            event["text"] = line.into();
            events.send(&event)?;
            results.push(result);
        }
        let summary = summarize(results, Vec::new(), None);
        text.push_str(&output::render_stream_summary(&summary, false, policy.root));
        let mut event = output::run_finished(&summary);
        events.send(&event)?;
        event["text"] = text.into();
        event["cancelled"] = host.cancelled().into();
        Ok(js_sys::JSON::parse(&event.to_string())?.unchecked_into())
    }
}
