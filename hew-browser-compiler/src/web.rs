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
