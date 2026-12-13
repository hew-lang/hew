//! Hew runtime: Markdown to HTML conversion.
//!
//! Provides Markdown-to-HTML rendering for compiled Hew programs using
//! [`hew_codec::markdown`]. Returned strings are managed strings; release them
//! with `hew_string_drop`. Null is the canonical empty string.
use hew_cabi::string::{string_as_str, string_from_str, HewString};

// ---------------------------------------------------------------------------
// C ABI exports
// ---------------------------------------------------------------------------

/// Convert a Markdown string to HTML.
///
/// Returns one owned managed string containing the rendered HTML. Release it
/// with `hew_string_drop`. Returns null on error or empty input.
///
/// # Safety
///
/// `md` must be null (canonical empty) or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_markdown_to_html(md: *const HewString) -> *mut HewString {
    // SAFETY: md borrows a live managed string or canonical empty.
    let md_str = unsafe { string_as_str(md) };
    string_from_str(&hew_codec::markdown::to_html(md_str))
}

/// Convert a Markdown string to sanitized HTML.
///
/// Like [`hew_markdown_to_html`], but raw HTML written by the document author
/// is dropped and link/image destinations are held to an explicit URL scheme
/// policy. Markdown-generated structure — headings, emphasis, lists, code,
/// tables, allowed links — is preserved exactly.
/// Returns one owned managed string. Release it with `hew_string_drop`.
/// Returns null on error or empty input.
///
/// # Safety
///
/// `md` must be null (canonical empty) or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_markdown_to_html_safe(md: *const HewString) -> *mut HewString {
    // SAFETY: md borrows a live managed string or canonical empty.
    let md_str = unsafe { string_as_str(md) };
    string_from_str(&hew_codec::markdown::to_html_safe(md_str))
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_string::ManagedString;
    use hew_cabi::string::string_release;

    /// Helper: read an owned managed string result and release it.
    unsafe fn read_and_release(ptr: *mut HewString) -> String {
        assert!(!ptr.is_null());
        // SAFETY: ptr is the live owner returned by the producer.
        let s = unsafe { string_as_str(ptr) }.to_owned();
        // SAFETY: this test holds the only owner of `ptr`.
        unsafe { string_release(ptr) };
        s
    }

    /// Helper: convert markdown, read the result, and release it.
    unsafe fn md_to_html(md: &str) -> String {
        let managed = ManagedString::new(md);
        // SAFETY: managed owns a live managed string for this call.
        let ptr = unsafe { hew_markdown_to_html(managed.as_ptr()) };
        // SAFETY: ptr is the owned managed result.
        unsafe { read_and_release(ptr) }
    }

    #[test]
    fn setext_attributes_after_a_definition_line() {
        for (md, heading) in [
            ("`\n:\\\n  {}\n -", "\\"),
            ("`\n:\x0c\\\n  \x0c{a}\n -", "\x0c\\"),
        ] {
            // SAFETY: both helpers hold their managed input and release the result.
            let (raw, safe) = unsafe { (md_to_html(md), md_to_html_safe(md)) };
            assert_eq!(
                raw,
                format!("<dl>\n<dt>`</dt>\n<dd>\n<h2>{heading}</h2>\n</dd>\n</dl>\n"),
                "{md:?}"
            );
            assert_eq!(safe, raw);
        }
    }

    #[test]
    fn setext_heading_trims_attributes_and_keeps_a_trailing_backslash() {
        for (md, expected) in [
            (
                "x  2\n:x\n  {}\n -\n",
                "<dl>\n<dt>x  2</dt>\n<dd>\n<h2>x</h2>\n</dd>\n</dl>\n",
            ),
            (
                "x  2\n:x\\\n  {}\n -\n",
                "<dl>\n<dt>x  2</dt>\n<dd>\n<h2>x\\</h2>\n</dd>\n</dl>\n",
            ),
            (
                "x  2\n:x\\\n -\n",
                "<dl>\n<dt>x  2</dt>\n<dd>\n<h2>x\\</h2>\n</dd>\n</dl>\n",
            ),
            (
                "x  2\n- x\n   {}\n  -\n",
                "<p>x  2</p>\n<ul>\n<li>\n<h2>x</h2>\n</li>\n</ul>\n",
            ),
            (
                "x  2\n> x\n>  {}\n> -\n",
                "<p>x  2</p>\n<blockquote>\n<h2>x</h2>\n</blockquote>\n",
            ),
        ] {
            // SAFETY: both helpers hold their managed input and release the result.
            let (raw, safe) = unsafe { (md_to_html(md), md_to_html_safe(md)) };
            assert_eq!(raw, expected, "{md:?}");
            assert_eq!(safe, expected, "{md:?}");
        }
    }

    #[test]
    fn headings_preserve_text_and_render_empty_content() {
        let md = "# Café {#cafe}\n\nDetails {.topic}\n-------\n\n##  ";
        // SAFETY: test helper uses valid pointers.
        let (raw, safe) = unsafe { (md_to_html(md), md_to_html_safe(md)) };
        assert_eq!(
            raw,
            "<h1 id=\"cafe\">Café</h1>\n<h2 class=\"topic\">Details</h2>\n<h2></h2>\n"
        );
        assert_eq!(safe, "<h1>Café</h1>\n<h2>Details</h2>\n<h2></h2>\n");
    }

    #[test]
    fn unordered_list() {
        // SAFETY: test helper uses valid pointers.
        let html = unsafe { md_to_html("- item one\n- item two\n- item three") };
        assert!(html.contains("<ul>"), "expected <ul> in: {html}");
        assert!(html.contains("<li>"), "expected <li> in: {html}");
        assert!(html.contains("item two"), "expected text in: {html}");
    }

    #[test]
    fn code_block() {
        let md = "```rust\nfn main() {}\n```";
        // SAFETY: test helper uses valid pointers.
        let html = unsafe { md_to_html(md) };
        assert!(html.contains("<code"), "expected <code in: {html}");
        assert!(html.contains("fn main()"), "expected code text in: {html}");
    }

    #[test]
    fn link() {
        // SAFETY: test helper uses valid pointers.
        let html = unsafe { md_to_html("[Hew](https://hew.sh)") };
        assert!(html.contains("<a"), "expected <a in: {html}");
        assert!(html.contains("https://hew.sh"), "expected href in: {html}");
        assert!(html.contains("Hew"), "expected link text in: {html}");
    }

    /// Helper: convert markdown in sanitized mode, read the result, and release it.
    unsafe fn md_to_html_safe(md: &str) -> String {
        let managed = ManagedString::new(md);
        // SAFETY: managed owns a live managed string for this call.
        let ptr = unsafe { hew_markdown_to_html_safe(managed.as_ptr()) };
        // SAFETY: ptr is the owned managed result.
        unsafe { read_and_release(ptr) }
    }

    #[test]
    fn safe_strips_raw_html() {
        let md = "Hello <script>alert('xss')</script> world";
        // SAFETY: test helper uses valid pointers.
        let s = unsafe { md_to_html_safe(md) };
        assert!(!s.contains("<script>"), "raw HTML should be stripped: {s}");
        assert!(s.contains("Hello"), "text should be preserved: {s}");
    }

    /// Sanitizing must not destroy the document. Blind tag stripping removed
    /// every generated tag and left plain text that still claimed to be HTML.
    #[test]
    fn sanitizer_retains_generated_structure() {
        // SAFETY: test helper uses valid pointers.
        let html = unsafe {
            md_to_html_safe(
                "# Title\n\n**bold** and `code`\n\n- one\n- two\n\n[link](https://example.com)\n\n```\nfn main() {}\n```\n",
            )
        };
        for expected in [
            "<h1>",
            "<strong>",
            "<code>",
            "<ul>",
            "<li>",
            "<pre>",
            "<a href=\"https://example.com\">",
        ] {
            assert!(html.contains(expected), "expected {expected} in: {html}");
        }
    }

    #[test]
    fn sanitizer_drops_raw_html_written_by_the_author() {
        // SAFETY: test helper uses valid pointers.
        let html = unsafe {
            md_to_html_safe(
                "Hello <script>alert(1)</script>\n\n<img src=x onerror=alert(1)>\n\n<div onclick=\"steal()\">text</div>\n",
            )
        };
        for forbidden in ["<script", "onerror", "onclick", "<img", "<div"] {
            assert!(
                !html.contains(forbidden),
                "raw HTML `{forbidden}` must not survive: {html}"
            );
        }
        assert!(html.contains("Hello"), "text must be preserved: {html}");
    }

    #[test]
    fn sanitizer_drops_custom_heading_attributes() {
        // `Options::all()` enables pulldown-cmark's heading-attribute
        // extension. The renderer escapes attribute values but would still
        // emit `onclick` as an executable browser event handler unless the
        // sanitized event stream removes custom attributes.
        // SAFETY: test helper uses valid pointers.
        let html = unsafe {
            md_to_html_safe("# Safe heading {#kept .also-kept onclick=alert(1) data-note=hello}")
        };
        assert!(
            html.contains("<h1>Safe heading</h1>"),
            "heading structure and text must survive: {html}"
        );
        for forbidden in ["id=", "class=", "onclick", "data-note", "alert(1)"] {
            assert!(
                !html.contains(forbidden),
                "custom heading attribute `{forbidden}` must not survive: {html}"
            );
        }
    }

    #[test]
    fn sanitizer_refuses_dangerous_link_and_image_urls() {
        for md in [
            "[x](javascript:alert(1))",
            "[x](JavaScript:alert(1))",
            "[x](  javascript:alert(1))",
            "[x](data:text/html;base64,PHNjcmlwdD4=)",
            "[x](vbscript:msgbox(1))",
            "![x](javascript:alert(1))",
        ] {
            // SAFETY: test helper uses valid pointers.
            let html = unsafe { md_to_html_safe(md) };
            assert!(
                !html.contains("javascript:")
                    && !html.contains("data:")
                    && !html.contains("vbscript:"),
                "dangerous URL survived sanitizing of `{md}`: {html}"
            );
            assert!(
                html.contains("about:blank#refused"),
                "a refused URL must be rewritten to an inert destination, got: {html}"
            );
        }
    }

    #[test]
    fn sanitizer_keeps_ordinary_urls() {
        for (md, expected) in [
            (
                "[x](https://example.com/a?b=c#d)",
                "https://example.com/a?b=c#d",
            ),
            ("[x](http://example.com)", "http://example.com"),
            ("[x](mailto:a@example.com)", "mailto:a@example.com"),
            ("[x](/relative/path)", "/relative/path"),
            ("[x](#fragment)", "#fragment"),
            ("[x](relative/path:with-colon)", "relative/path:with-colon"),
        ] {
            // SAFETY: test helper uses valid pointers.
            let html = unsafe { md_to_html_safe(md) };
            assert!(
                html.contains(expected),
                "expected `{expected}` to survive sanitizing of `{md}`: {html}"
            );
            assert!(
                !html.contains("about:blank#refused"),
                "an allowed URL must not be refused: {html}"
            );
        }
    }

    #[test]
    fn rendered_link_uses_checked_destination() {
        // pulldown-cmark preserves the percent-encoded spelling in the parsed
        // destination, so drive the full Markdown-to-HTML path as the
        // counterfactual rather than testing the predicate alone.
        // SAFETY: the helper accepts a valid Rust string and owns its output.
        let html = unsafe { md_to_html_safe("[x](java%0Ascript:alert(1))") };
        assert!(
            html.contains("about:blank#refused"),
            "unsafe URL survived: {html}"
        );
        assert!(!html.contains("java%0A"), "unsafe URL survived: {html}");
    }

    #[test]
    fn null_safety() {
        // SAFETY: testing null pointer handling — should not crash.
        unsafe {
            assert!(hew_markdown_to_html(std::ptr::null()).is_null());
            assert!(hew_markdown_to_html_safe(std::ptr::null()).is_null());
        }
    }
}
