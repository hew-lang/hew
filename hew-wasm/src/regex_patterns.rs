//! Regular expressions for the browser VM, using the native regex dialect.

use wasm_bindgen::prelude::*;

/// A regex handle. Failed dynamic compilation represents the native null handle.
#[wasm_bindgen]
#[derive(Debug)]
pub struct SandboxRegex(Option<regex::Regex>);

/// Compile with the same engine as the type checker and native runtime.
///
/// # Errors
///
/// Returns the engine diagnostic for an invalid pattern unless `allow_invalid`
/// is set for the fallible standard-library constructor.
#[wasm_bindgen(js_name = compileSandboxRegex)]
pub fn compile_sandbox_regex(
    pattern: &str,
    allow_invalid: Option<bool>,
) -> Result<SandboxRegex, JsError> {
    match regex::Regex::new(pattern) {
        Ok(regex) => Ok(SandboxRegex(Some(regex))),
        Err(_) if allow_invalid == Some(true) => Ok(SandboxRegex(None)),
        Err(error) => Err(JsError::new(&error.to_string())),
    }
}

#[wasm_bindgen]
impl SandboxRegex {
    #[wasm_bindgen(js_name = isValid)]
    #[must_use]
    pub fn is_valid(&self) -> bool {
        self.0.is_some()
    }

    #[wasm_bindgen(js_name = cloneHandle)]
    #[must_use]
    pub fn clone_handle(&self) -> SandboxRegex {
        SandboxRegex(self.0.clone())
    }

    #[wasm_bindgen(js_name = isMatch)]
    #[must_use]
    pub fn is_match(&self, text: &str) -> bool {
        self.0.as_ref().is_some_and(|regex| regex.is_match(text))
    }

    #[must_use]
    pub fn find(&self, text: &str) -> Option<String> {
        self.0.as_ref()?.find(text).map(match_text)
    }

    #[wasm_bindgen(js_name = findAll)]
    #[must_use]
    pub fn find_all(&self, text: &str) -> Vec<String> {
        self.0.as_ref().map_or_else(Vec::new, |regex| {
            regex.find_iter(text).map(match_text).collect()
        })
    }

    #[must_use]
    pub fn capture(&self, text: &str, group: i64) -> Option<String> {
        let group = usize::try_from(group).ok()?;
        self.0.as_ref()?.captures(text)?.get(group).map(match_text)
    }

    #[wasm_bindgen(js_name = captureNamed)]
    #[must_use]
    pub fn capture_named(&self, text: &str, group: &str) -> Option<String> {
        self.0.as_ref()?.captures(text)?.name(group).map(match_text)
    }

    #[must_use]
    pub fn captures(&self, text: &str) -> Vec<String> {
        self.0
            .as_ref()
            .and_then(|regex| regex.captures(text))
            .into_iter()
            .flat_map(capture_row)
            .collect()
    }

    #[wasm_bindgen(js_name = findAllSubmatch)]
    #[must_use]
    pub fn find_all_submatch(&self, text: &str) -> Vec<String> {
        self.0.as_ref().map_or_else(Vec::new, |regex| {
            regex.captures_iter(text).flat_map(capture_row).collect()
        })
    }

    #[wasm_bindgen(js_name = captureWidth)]
    #[must_use]
    pub fn capture_width(&self) -> usize {
        self.0.as_ref().map_or(0, regex::Regex::captures_len)
    }

    #[must_use]
    pub fn replace(&self, text: &str, replacement: &str) -> String {
        self.0.as_ref().map_or_else(String::new, |regex| {
            regex.replace_all(text, replacement).into_owned()
        })
    }

    /// UTF-16 start/end pairs index JavaScript strings. Negative offsets mark
    /// an absent group. Convert all endpoints in one forward scan of the input.
    #[wasm_bindgen(js_name = captureSpans)]
    #[must_use]
    pub fn capture_spans(&self, text: &str) -> Vec<i64> {
        let Some(captures) = self.0.as_ref().and_then(|regex| regex.captures(text)) else {
            return Vec::new();
        };
        let mut spans = vec![-1; captures.len() * 2];
        let mut endpoints = Vec::with_capacity(spans.len());
        for (index, group) in captures.iter().enumerate() {
            if let Some(group) = group {
                endpoints.push((group.start(), index * 2));
                endpoints.push((group.end(), index * 2 + 1));
            }
        }
        endpoints.sort_unstable();
        let mut previous = 0;
        let mut utf16 = 0;
        for (offset, slot) in endpoints {
            utf16 += text[previous..offset]
                .encode_utf16()
                .fold(0_i64, |count, _| count + 1);
            previous = offset;
            spans[slot] = utf16;
        }
        spans
    }
}

fn match_text(found: regex::Match<'_>) -> String {
    found.as_str().to_owned()
}

fn capture_row(captures: regex::Captures<'_>) -> impl Iterator<Item = String> + '_ {
    (0..captures.len()).map(move |index| captures.get(index).map_or_else(String::new, match_text))
}
