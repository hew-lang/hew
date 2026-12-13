//! The browser enumerates granted directories. Use the same pattern grammar
//! and filename matching as the WASI and Windows filesystem walk.

use wasm_bindgen::prelude::*;

/// One path component of a browser glob.
#[derive(Debug)]
#[wasm_bindgen]
pub struct SandboxGlob(glob::Pattern);

/// Compile once per component, then match each directory entry.
///
/// # Errors
/// Returns the pattern error for an invalid component.
#[wasm_bindgen(js_name = compileSandboxGlob)]
pub fn compile_sandbox_glob(pattern: &str) -> Result<SandboxGlob, JsError> {
    Ok(SandboxGlob(glob::Pattern::new(pattern)?))
}

#[wasm_bindgen]
impl SandboxGlob {
    /// Test a single filename, including its leading dot.
    #[must_use]
    pub fn matches(&self, name: &str) -> bool {
        self.0.matches(name)
    }
}

#[cfg(test)]
mod tests {
    use super::compile_sandbox_glob;

    #[test]
    fn components_match_individual_unicode_scalars() {
        let pattern = compile_sandbox_glob("[ab]?*.hew").unwrap();
        assert!(pattern.matches("a雪.hew"));
        assert!(pattern.matches("b🌲tree.hew"));
        assert!(!pattern.matches("a.hew"));
        assert!(!pattern.matches("c🌲.hew"));
    }
}
