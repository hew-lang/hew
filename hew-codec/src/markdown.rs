//! Markdown rendering shared by the native, WASI and browser runtimes.

use pulldown_cmark::{html, CowStr, Event, Options, Parser, Tag, TagEnd};

/// URL schemes a sanitized document may link to or embed.
///
/// Anything else — `javascript:`, `data:`, `vbscript:`, `file:`, or a scheme
/// this list does not name — is refused. A relative or fragment URL carries no
/// scheme and is allowed.
const ALLOWED_URL_SCHEMES: [&str; 5] = ["http", "https", "mailto", "tel", "ftp"];

/// The destination a refused URL is rewritten to.
///
/// Dropping the attribute would leave a bare `<a>` that reads as a link but
/// goes nowhere silently; an explicit inert destination says the URL was
/// refused.
const REFUSED_URL: &str = "about:blank#refused";

/// Decide whether a link or image destination may appear in sanitized output.
///
/// The scheme is the text before the first `:`, but only when no `/`, `?`, or
/// `#` precedes it — `foo/bar:baz` is a relative path, not a `foo` URL. A
/// destination with no scheme is relative and is allowed.
fn url_is_allowed(url: &str) -> bool {
    // WHATWG URL parsing removes ASCII tabs/newlines before scheme
    // interpretation. Refuse controls (including percent-encoded controls)
    // before policy evaluation so `java\nscript:` cannot be normalized into
    // `javascript:` after this check.
    if url.chars().any(|c| c.is_ascii_control()) || contains_encoded_ascii_control(url) {
        return false;
    }
    let trimmed = url.trim_start_matches([' ', '\t', '\n', '\r', '\u{0b}', '\u{0c}']);
    let Some(colon) = trimmed.find(':') else {
        return true;
    };
    let before = &trimmed[..colon];
    if before.contains('/') || before.contains('?') || before.contains('#') {
        return true;
    }
    // A scheme is ALPHA *( ALPHA / DIGIT / "+" / "-" / "." ) per RFC 3986 §3.1.
    // Anything else is not a scheme, so the destination is relative.
    let mut chars = before.chars();
    let Some(first) = chars.next() else {
        return false;
    };
    if !first.is_ascii_alphabetic() {
        return true;
    }
    if !chars.all(|c| c.is_ascii_alphanumeric() || c == '+' || c == '-' || c == '.') {
        return true;
    }
    ALLOWED_URL_SCHEMES
        .iter()
        .any(|scheme| before.eq_ignore_ascii_case(scheme))
}

fn contains_encoded_ascii_control(url: &str) -> bool {
    fn hex(byte: u8) -> Option<u8> {
        match byte {
            b'0'..=b'9' => Some(byte - b'0'),
            b'a'..=b'f' => Some(byte - b'a' + 10),
            b'A'..=b'F' => Some(byte - b'A' + 10),
            _ => None,
        }
    }

    url.as_bytes().windows(3).any(|window| {
        if window[0] != b'%' {
            return false;
        }
        let (Some(hi), Some(lo)) = (hex(window[1]), hex(window[2])) else {
            return false;
        };
        let decoded = hi * 16 + lo;
        decoded <= 0x1f || decoded == 0x7f
    })
}

fn sanitize_url(url: &CowStr<'_>) -> CowStr<'static> {
    if url_is_allowed(url) {
        CowStr::Boxed(url.to_string().into_boxed_str())
    } else {
        CowStr::Borrowed(REFUSED_URL)
    }
}

/// Rewrite a parsed Markdown event stream so the rendered HTML is safe to
/// embed.
///
/// Two things are policed, and only two:
///
/// * Raw HTML from the source document is dropped. `Event::Html`,
///   `Event::InlineHtml`, and the two raw-HTML block events carry text the
///   author wrote verbatim, which is where `<script>`, `<img onerror=...>`,
///   and event attributes come from. They are removed rather than escaped, so
///   nothing the author wrote reaches the output as markup.
/// * Link and image destinations are checked against an explicit scheme
///   policy and rewritten to an inert URL when refused.
///
/// Markdown-generated structure — headings, emphasis, lists, code, tables,
/// allowed links — is untouched, because the generator, not the author,
/// produced it.
fn sanitize_events<'a, I>(events: I) -> Vec<Event<'a>>
where
    I: Iterator<Item = Event<'a>>,
{
    let mut out = Vec::new();
    for event in events {
        match event {
            Event::Html(_)
            | Event::InlineHtml(_)
            | Event::Start(Tag::HtmlBlock)
            | Event::End(TagEnd::HtmlBlock) => {}
            Event::Start(Tag::Link {
                link_type,
                dest_url,
                title,
                id,
            }) => out.push(Event::Start(Tag::Link {
                link_type,
                dest_url: sanitize_url(&dest_url),
                title: CowStr::Boxed(title.to_string().into_boxed_str()),
                id: CowStr::Boxed(id.to_string().into_boxed_str()),
            })),
            Event::Start(Tag::Image {
                link_type,
                dest_url,
                title,
                id,
            }) => out.push(Event::Start(Tag::Image {
                link_type,
                dest_url: sanitize_url(&dest_url),
                title: CowStr::Boxed(title.to_string().into_boxed_str()),
                id: CowStr::Boxed(id.to_string().into_boxed_str()),
            })),
            Event::Start(Tag::Heading {
                level,
                id: _,
                classes: _,
                attrs: _,
            }) => out.push(Event::Start(Tag::Heading {
                level,
                id: None,
                classes: Vec::new(),
                // `ENABLE_HEADING_ATTRIBUTES` also accepts arbitrary authored
                // attributes. pulldown-cmark HTML-escapes their spelling but
                // emits the attributes themselves, so `{onclick=...}` remains
                // an executable event handler. IDs, classes, and custom
                // key/value pairs are all author-written attributes rather
                // than Markdown-generated structure; sanitized headings keep
                // none of them.
                attrs: Vec::new(),
            })),
            other => out.push(other),
        }
    }
    out
}

/// Render Markdown to HTML, preserving authored HTML.
#[must_use]
pub fn to_html(source: &str) -> String {
    let parser = Parser::new_ext(source, Options::all());
    let mut html_output = String::new();
    html::push_html(&mut html_output, parser);
    html_output
}

/// Drop authored HTML and apply the link policy while rendering Markdown.
#[must_use]
pub fn to_html_safe(source: &str) -> String {
    let parser = Parser::new_ext(source, Options::all());
    let events = sanitize_events(parser);
    let mut html_output = String::new();
    html::push_html(&mut html_output, events.into_iter());
    html_output
}

#[cfg(test)]
mod tests {
    use super::{to_html, to_html_safe, url_is_allowed};

    /// An image wikilink copies its body into its target. If every enclosing
    /// opener resolved, each would read all the text inside it and the work
    /// would grow with the square of the depth (RUSTSEC-2026-0433). The image
    /// target shows how much text was read: one character at any depth.
    #[test]
    fn only_the_deepest_nested_image_wikilink_reads_its_body() {
        for depth in [2, 64, 1024] {
            let source = format!("{}a{}", "![[".repeat(depth), "]]".repeat(depth));
            let expected = format!(
                "<p>{}<img src=\"a\" alt=\"a\" />{}</p>\n",
                "![[".repeat(depth - 1),
                "]]".repeat(depth - 1)
            );
            assert_eq!(to_html(&source), expected, "depth {depth}");
            assert_eq!(to_html_safe(&source), expected, "depth {depth}");
        }
    }

    #[test]
    fn url_policy_decides_by_scheme() {
        assert!(url_is_allowed("https://example.com"));
        assert!(url_is_allowed("HTTPS://example.com"));
        assert!(url_is_allowed("/a/b"));
        assert!(url_is_allowed("a/b:c"));
        assert!(url_is_allowed("?q=1"));
        assert!(!url_is_allowed("javascript:alert(1)"));
        assert!(!url_is_allowed("  \t javascript:alert(1)"));
        assert!(!url_is_allowed("data:text/html,<script>"));
        assert!(!url_is_allowed("file:///etc/passwd"));
        assert!(!url_is_allowed("vbscript:x"));
    }

    #[test]
    fn sanitizer_refuses_ascii_control_scheme_normalization() {
        // Browsers remove ASCII tab/newline controls while parsing a URL.
        // Without this rejection the checked spelling can differ from the
        // executable scheme after normalization.
        for destination in [
            "java\nscript:alert(1)",
            "java\tscript:alert(1)",
            "java\u{0b}script:alert(1)",
            "java%0Ascript:alert(1)",
            "java%09script:alert(1)",
            "java%7Fscript:alert(1)",
        ] {
            assert!(
                !url_is_allowed(destination),
                "control-obfuscated destination must be refused: {destination:?}"
            );
        }
    }
}
