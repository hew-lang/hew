//! Hew `std::encoding::xml` — XML parsing and serialization.
//!
//! Provides XML parsing, serialization, and node access for compiled Hew
//! programs. Text inputs borrow managed [`HewString`] handles and text
//! results transfer an independent managed owner. Null is the canonical
//! empty string. All returned [`HewXmlNode`] pointers are heap-allocated
//! via `Box` and must be freed with [`hew_xml_free`].
use hew_cabi::string::{string_as_str, string_from_str, HewString};
use hew_runtime::parse_error_slot::{self, ErrorSlotKind};

use hew_codec::xml::Node;

fn set_xml_last_error(msg: impl Into<String>) {
    parse_error_slot::set_error(ErrorSlotKind::Xml, msg);
}

fn clear_xml_last_error() {
    parse_error_slot::clear_error(ErrorSlotKind::Xml);
}

fn clone_xml_last_error() -> Option<String> {
    parse_error_slot::get_error(ErrorSlotKind::Xml)
}

/// Opaque wrapper around an XML node tree.
///
/// Returned by [`hew_xml_parse`] and navigation functions.
/// Must be freed with [`hew_xml_free`].
#[derive(Debug)]
pub struct HewXmlNode {
    inner: Node,
}

/// Wrap a [`Node`] into a heap-allocated [`HewXmlNode`].
fn boxed_node(kind: Node) -> *mut HewXmlNode {
    Box::into_raw(Box::new(HewXmlNode { inner: kind }))
}

// ---------------------------------------------------------------------------
// C ABI exports
// ---------------------------------------------------------------------------

/// Parse an XML string into a [`HewXmlNode`] tree.
///
/// Returns null on parse error or invalid input.
///
/// # Safety
///
/// `xml_str` must be null (canonical empty) or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_xml_parse(xml_str: *const HewString) -> *mut HewXmlNode {
    // SAFETY: xml_str is a live managed string handle per caller contract.
    let s = unsafe { string_as_str(xml_str) };
    match Node::parse(s) {
        Ok(tree) => {
            clear_xml_last_error();
            boxed_node(tree)
        }
        Err(err) => {
            set_xml_last_error(err);
            std::ptr::null_mut()
        }
    }
}

/// Return this actor's last XML parse error.
///
/// Returns an owned managed string. Release it with `hew_string_drop`.
/// Returns canonical empty (null) when no XML error has been recorded.
#[no_mangle]
pub extern "C" fn hew_xml_last_error() -> *mut HewString {
    match clone_xml_last_error() {
        Some(message) => string_from_str(&message),
        None => std::ptr::null_mut(),
    }
}

/// Serialize a [`HewXmlNode`] tree back to an XML string.
///
/// Returns an owned managed string. Release it with `hew_string_drop`.
/// Returns null on error.
///
/// # Safety
///
/// `node` must be a valid pointer to a [`HewXmlNode`].
#[no_mangle]
pub unsafe extern "C" fn hew_xml_to_string(node: *const HewXmlNode) -> *mut HewString {
    if node.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: node is a valid HewXmlNode pointer per caller contract.
    let n = unsafe { &*node };
    string_from_str(&n.inner.serialize())
}

/// Get the tag name of an XML element node.
///
/// Returns an owned managed string. Release it with `hew_string_drop`.
/// Returns canonical empty (null) for text nodes or a null `node`.
///
/// # Safety
///
/// `node` must be a valid pointer to a [`HewXmlNode`], or null.
#[no_mangle]
pub unsafe extern "C" fn hew_xml_get_tag(node: *const HewXmlNode) -> *mut HewString {
    if node.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: node is a valid HewXmlNode pointer per caller contract.
    let n = unsafe { &*node };
    string_from_str(n.inner.tag())
}

/// Return whether an XML element node has the named attribute.
///
/// Returns `false` if the attribute is not present, the node is a text node,
/// or `node` is null.
///
/// # Safety
///
/// `node` must be a valid pointer to a [`HewXmlNode`], or null.
/// `name` must be null (canonical empty) or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_xml_has_attribute(
    node: *const HewXmlNode,
    name: *const HewString,
) -> bool {
    if node.is_null() {
        return false;
    }
    // SAFETY: name is null (canonical empty) or a live managed string handle.
    let attr_name = unsafe { string_as_str(name) };
    // SAFETY: node is a valid HewXmlNode pointer per caller contract.
    let n = unsafe { &*node };
    n.inner.has_attribute(attr_name)
}

/// Get an attribute value by name from an XML element node.
///
/// Returns an owned managed string containing the attribute value if found.
/// Returns canonical empty (null) if the attribute is not present, the node
/// is a text node, or `node` is null. Release a non-null result with
/// `hew_string_drop`.
///
/// # Safety
///
/// `node` must be a valid pointer to a [`HewXmlNode`], or null.
/// `name` must be null (canonical empty) or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_xml_get_attribute(
    node: *const HewXmlNode,
    name: *const HewString,
) -> *mut HewString {
    if node.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: name is null (canonical empty) or a live managed string handle.
    let attr_name = unsafe { string_as_str(name) };
    // SAFETY: node is a valid HewXmlNode pointer per caller contract.
    let n = unsafe { &*node };
    string_from_str(n.inner.attribute(attr_name))
}

/// Get the number of child nodes of an XML element.
///
/// Returns 0 for text nodes or null pointers.
///
/// # Safety
///
/// `node` must be a valid pointer to a [`HewXmlNode`], or null.
#[no_mangle]
pub unsafe extern "C" fn hew_xml_children_count(node: *const HewXmlNode) -> i32 {
    if node.is_null() {
        return 0;
    }
    // SAFETY: node is a valid HewXmlNode pointer per caller contract.
    let n = unsafe { &*node };
    n.inner.child_count()
}

/// Get a child node by index.
///
/// Returns a new heap-allocated [`HewXmlNode`] (clone of the child). The
/// caller must free it with [`hew_xml_free`]. Returns null if the index is
/// out of bounds or the node is a text node.
///
/// # Safety
///
/// `node` must be a valid pointer to a [`HewXmlNode`], or null.
#[no_mangle]
pub unsafe extern "C" fn hew_xml_get_child(node: *const HewXmlNode, index: i32) -> *mut HewXmlNode {
    if node.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: node is a valid HewXmlNode pointer per caller contract.
    let n = unsafe { &*node };
    n.inner
        .child(index)
        .map_or(std::ptr::null_mut(), boxed_node)
}

/// Get the concatenated text content of a node and all its descendants.
///
/// For element nodes, this recursively collects all text node content.
/// For text nodes, returns the text directly.
///
/// Returns an owned managed string. Release it with `hew_string_drop`.
///
/// # Safety
///
/// `node` must be a valid pointer to a [`HewXmlNode`], or null.
#[no_mangle]
pub unsafe extern "C" fn hew_xml_get_text(node: *const HewXmlNode) -> *mut HewString {
    if node.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: node is a valid HewXmlNode pointer per caller contract.
    let n = unsafe { &*node };
    string_from_str(&n.inner.text())
}

/// Return whether a node is an element (1) or text (0).
///
/// Returns -1 for null pointers.
///
/// # Safety
///
/// `node` must be a valid pointer to a [`HewXmlNode`], or null.
#[no_mangle]
pub unsafe extern "C" fn hew_xml_is_element(node: *const HewXmlNode) -> i32 {
    if node.is_null() {
        return -1;
    }
    // SAFETY: node is a valid HewXmlNode pointer per caller contract.
    let n = unsafe { &*node };
    i32::from(n.inner.is_element())
}

/// Free a [`HewXmlNode`] previously returned by any of the `hew_xml_*`
/// functions.
///
/// # Safety
///
/// `node` must be a pointer previously returned by a `hew_xml_*` function,
/// and must not have been freed already.
#[no_mangle]
pub unsafe extern "C" fn hew_xml_free(node: *mut HewXmlNode) {
    if node.is_null() {
        return;
    }
    // SAFETY: node was allocated with Box::into_raw and has not been freed.
    drop(unsafe { Box::from_raw(node) });
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_string::ManagedString;
    use hew_cabi::string::string_release;

    /// Establish that an XML string export transfers one independently
    /// releasable owner to its caller.
    ///
    /// Two simultaneously-live calls must return distinct owners (R1), each
    /// stays readable while its sibling is released (R2), and the producer
    /// keeps working after both are released (R3). Together these are the
    /// executable authority for the `result-retention = "transferred"` rows
    /// on the four XML string producers.
    fn assert_string_result_is_transferred(
        symbol: &str,
        expected: &str,
        call: impl Fn() -> *mut HewString,
    ) {
        let first = call();
        let second = call();
        assert_ne!(
            first, second,
            "{symbol}: two live results share an allocation, so the export retained \
             or re-borrowed its result"
        );

        // SAFETY: both results are live owners held by this test.
        unsafe {
            assert_eq!(string_as_str(first), expected, "{symbol}: first result");
            assert_eq!(string_as_str(second), expected, "{symbol}: second result");
            string_release(first);
            // R2: releasing one owner must not disturb the other.
            assert_eq!(
                string_as_str(second),
                expected,
                "{symbol}: after first release"
            );
            string_release(second);
        }

        let third = call();
        // SAFETY: `third` is a fresh live owner.
        unsafe {
            assert_eq!(
                string_as_str(third),
                expected,
                "{symbol}: releasing earlier results changed the source"
            );
            string_release(third);
        }
    }

    /// Helper: parse an XML string and return the owned pointer.
    fn parse(xml: &str) -> *mut HewXmlNode {
        let c = ManagedString::new(xml);
        // SAFETY: c is a live managed string handle.
        unsafe { hew_xml_parse(c.as_ptr()) }
    }

    /// Helper: read a managed string result and release it. Canonical empty
    /// (null) reads as `""`, matching a text export's own null-is-empty
    /// contract.
    unsafe fn read_and_free_string(ptr: *mut HewString) -> String {
        // SAFETY: ptr is null (canonical empty) or a live managed owner.
        let s = unsafe { string_as_str(ptr) }.to_owned();
        // SAFETY: ptr is null or an owned managed result.
        unsafe { string_release(ptr) };
        s
    }

    /// Helper: read an optional managed string result and release it. Unlike
    /// [`read_and_free_string`], null distinctly means "no error recorded"
    /// here rather than an empty message.
    unsafe fn read_and_free_optional_string(ptr: *mut HewString) -> Option<String> {
        if ptr.is_null() {
            return None;
        }
        // SAFETY: ptr is a live managed owner.
        let s = unsafe { string_as_str(ptr) }.to_owned();
        // SAFETY: ptr is an owned managed result.
        unsafe { string_release(ptr) };
        Some(s)
    }

    #[test]
    fn whitespace_cdata_survives_serialization() {
        for source in [
            "<r><![CDATA[\n]]></r>",
            "<r><![CDATA[ \t\r\n]]></r>",
            "<r><![CDATA[\u{a0}]]></r>",
            "<r><![CDATA[ ]]><c/><![CDATA[\t]]></r>",
            "<r>a<![CDATA[ ]]><c/>b</r>",
        ] {
            let node = parse(source);
            assert!(!node.is_null(), "{source:?}");
            // SAFETY: both trees remain live until released below.
            unsafe {
                let text = read_and_free_string(hew_xml_get_text(node));
                let printed = read_and_free_string(hew_xml_to_string(node));
                let reparsed = parse(&printed);
                assert!(!reparsed.is_null(), "{printed:?}");
                assert_eq!(
                    read_and_free_string(hew_xml_get_text(reparsed)),
                    text,
                    "{source:?}"
                );
                assert_eq!(
                    read_and_free_string(hew_xml_to_string(reparsed)),
                    printed,
                    "{source:?}"
                );
                hew_xml_free(reparsed);
                hew_xml_free(node);
            }
        }
    }

    #[test]
    fn whitespace_references_survive_a_round_trip() {
        // Character references put a tab, line feed and carriage return into
        // an attribute and a carriage return into text. Written back
        // literally, a reader turns the first three into spaces and the last
        // into a line feed.
        let source = "<r a=\"x&#9;y&#10;z&#13;\">p&#13;q</r>";
        let node = parse(source);
        assert!(!node.is_null());
        // SAFETY: node and every reparsed tree are live until freed below.
        unsafe {
            let printed = read_and_free_string(hew_xml_to_string(node));
            let reparsed = parse(&printed);
            assert!(!reparsed.is_null(), "{printed:?}");
            for tree in [node, reparsed] {
                let name = ManagedString::new("a");
                let attr = read_and_free_string(hew_xml_get_attribute(tree, name.as_ptr()));
                assert_eq!(attr, "x\ty\nz\r");
                assert_eq!(read_and_free_string(hew_xml_get_text(tree)), "p\rq");
            }
            assert_eq!(read_and_free_string(hew_xml_to_string(reparsed)), printed);
            hew_xml_free(reparsed);
            hew_xml_free(node);
        }
    }

    #[test]
    fn literal_line_breaks_read_as_line_feeds() {
        // XML 1.0 reads a literal CRLF or lone CR as LF, in text and CDATA
        // alike, so a Windows-line-ending file writes back without `&#13;`.
        for (source, text, printed) in [
            ("<r>a\r\nb\rc</r>", "a\nb\nc", "<r>a\nb\nc</r>"),
            ("<r><![CDATA[a\r\nb\rc]]></r>", "a\nb\nc", "<r>a\nb\nc</r>"),
        ] {
            let node = parse(source);
            assert!(!node.is_null(), "{source:?}");
            // SAFETY: node is a live tree until freed below.
            unsafe {
                assert_eq!(read_and_free_string(hew_xml_get_text(node)), text);
                assert_eq!(read_and_free_string(hew_xml_to_string(node)), printed);
                hew_xml_free(node);
            }
        }
    }

    #[test]
    fn parse_simple_element() {
        let node = parse("<greeting>Hello</greeting>");
        assert!(!node.is_null());

        // SAFETY: node is a valid HewXmlNode from parse.
        unsafe {
            assert_eq!(hew_xml_is_element(node), 1);
            let tag = read_and_free_string(hew_xml_get_tag(node));
            assert_eq!(tag, "greeting");
            let text = read_and_free_string(hew_xml_get_text(node));
            assert_eq!(text, "Hello");
            hew_xml_free(node);
        }
    }

    #[test]
    fn invalid_names_are_refused() {
        // `<\t/>` reaches the tree builder as an element with an empty name,
        // which used to print as `</>`.
        for source in [
            "<\t/>",
            "<r><\t/></r>",
            "<r a\"b=\"1\"/>",
            "<1r/>",
            "<r -a=\"1\"/>",
        ] {
            assert!(parse(source).is_null(), "{source:?} parsed");
            // SAFETY: reads and releases this thread's error slot.
            let error = unsafe { read_and_free_optional_string(hew_xml_last_error()) };
            assert!(error.is_some(), "{source:?} left no error");
        }
        assert!(parse("<\t/>").is_null());
        // SAFETY: as above.
        let error = unsafe { read_and_free_optional_string(hew_xml_last_error()) };
        assert_eq!(error.as_deref(), Some("xml: `` is not a valid XML name"));
        for source in [
            "<r:x xmlns:r=\"u\" _a=\"1\" b.c-d=\"2\"/>",
            "<\u{e9}t\u{e9}/>",
        ] {
            let node = parse(source);
            assert!(!node.is_null(), "{source:?} refused");
            // SAFETY: node is live and released once.
            unsafe { hew_xml_free(node) };
        }
    }

    #[test]
    fn parse_with_attributes() {
        let node = parse(r#"<item id="42" empty="" colour="red">Test</item>"#);
        assert!(!node.is_null());

        // SAFETY: node is a valid HewXmlNode from parse.
        unsafe {
            let id_key = ManagedString::new("id");
            assert!(hew_xml_has_attribute(node, id_key.as_ptr()));
            let id_val = hew_xml_get_attribute(node, id_key.as_ptr());
            assert_eq!(read_and_free_string(id_val), "42");

            let empty_key = ManagedString::new("empty");
            assert!(hew_xml_has_attribute(node, empty_key.as_ptr()));
            let empty_val = hew_xml_get_attribute(node, empty_key.as_ptr());
            assert_eq!(read_and_free_string(empty_val), "");

            let colour_key = ManagedString::new("colour");
            assert!(hew_xml_has_attribute(node, colour_key.as_ptr()));
            let colour_val = hew_xml_get_attribute(node, colour_key.as_ptr());
            assert_eq!(read_and_free_string(colour_val), "red");

            let missing_key = ManagedString::new("missing");
            assert!(!hew_xml_has_attribute(node, missing_key.as_ptr()));
            let missing_val = hew_xml_get_attribute(node, missing_key.as_ptr());
            assert_eq!(read_and_free_string(missing_val), "");

            hew_xml_free(node);
        }
    }

    #[test]
    fn string_results_are_transferred_to_the_caller() {
        let node = parse(r#"<item id="42">hello</item>"#);
        assert!(!node.is_null());
        let id = ManagedString::new("id");

        // SAFETY: `node` is live for the duration of every call and `id` is a
        // valid NUL-terminated attribute name.
        assert_string_result_is_transferred("hew_xml_get_tag", "item", || unsafe {
            hew_xml_get_tag(node)
        });
        assert_string_result_is_transferred("hew_xml_get_text", "hello", || {
            // SAFETY: `node` remains live until the final free below.
            unsafe { hew_xml_get_text(node) }
        });
        assert_string_result_is_transferred("hew_xml_get_attribute", "42", || {
            // SAFETY: `node` is live and `id` is NUL-terminated.
            unsafe { hew_xml_get_attribute(node, id.as_ptr()) }
        });
        assert_string_result_is_transferred(
            "hew_xml_to_string",
            r#"<item id="42">hello</item>"#,
            || {
                // SAFETY: `node` remains live until the final free below.
                unsafe { hew_xml_to_string(node) }
            },
        );

        // SAFETY: the string-result probes borrow the node and release only
        // their own returned buffers.
        unsafe { hew_xml_free(node) };
    }

    #[test]
    fn parse_nested_children() {
        let xml = "<root><a>1</a><b>2</b><c>3</c></root>";
        let node = parse(xml);
        assert!(!node.is_null());

        // SAFETY: node is a valid HewXmlNode from parse.
        unsafe {
            assert_eq!(hew_xml_children_count(node), 3);

            let child0 = hew_xml_get_child(node, 0);
            assert!(!child0.is_null());
            let tag0 = read_and_free_string(hew_xml_get_tag(child0));
            assert_eq!(tag0, "a");
            let text0 = read_and_free_string(hew_xml_get_text(child0));
            assert_eq!(text0, "1");
            hew_xml_free(child0);

            let child2 = hew_xml_get_child(node, 2);
            assert!(!child2.is_null());
            let tag2 = read_and_free_string(hew_xml_get_tag(child2));
            assert_eq!(tag2, "c");
            hew_xml_free(child2);

            // Out of bounds
            assert!(hew_xml_get_child(node, 5).is_null());

            hew_xml_free(node);
        }
    }

    #[test]
    fn get_text_recursive() {
        let xml = "<p>Hello <b>world</b>!</p>";
        let node = parse(xml);
        assert!(!node.is_null());

        // SAFETY: node is a valid HewXmlNode from parse.
        unsafe {
            let text = read_and_free_string(hew_xml_get_text(node));
            assert_eq!(text, "Hello world!");
            hew_xml_free(node);
        }
    }

    #[test]
    fn roundtrip_serialize() {
        let xml = "<book><title>Hew Guide</title><author>Team</author></book>";
        let node = parse(xml);
        assert!(!node.is_null());

        // SAFETY: node is a valid HewXmlNode from parse.
        unsafe {
            let serialized = read_and_free_string(hew_xml_to_string(node));
            assert_eq!(serialized, xml);
            hew_xml_free(node);
        }
    }

    #[test]
    fn self_closing_tags() {
        let xml = r#"<root><br/><img src="a.png"/></root>"#;
        let node = parse(xml);
        assert!(!node.is_null());

        // SAFETY: node is a valid HewXmlNode from parse.
        unsafe {
            assert_eq!(hew_xml_children_count(node), 2);

            let br = hew_xml_get_child(node, 0);
            let tag = read_and_free_string(hew_xml_get_tag(br));
            assert_eq!(tag, "br");
            assert_eq!(hew_xml_children_count(br), 0);
            hew_xml_free(br);

            let img = hew_xml_get_child(node, 1);
            let src_key = ManagedString::new("src");
            let src_val = hew_xml_get_attribute(img, src_key.as_ptr());
            assert_eq!(read_and_free_string(src_val), "a.png");
            hew_xml_free(img);

            hew_xml_free(node);
        }
    }

    #[test]
    fn parse_invalid_returns_null() {
        let node = parse("<unclosed>");
        assert!(node.is_null());
        // SAFETY: hew_xml_last_error returns an owned managed string or null.
        let last_error = unsafe { read_and_free_optional_string(hew_xml_last_error()) };
        assert_eq!(last_error, Some("xml: parse error".to_string()));

        // SAFETY: null is the canonical empty document.
        unsafe {
            assert!(hew_xml_parse(std::ptr::null()).is_null());
            assert_eq!(
                read_and_free_optional_string(hew_xml_last_error()),
                Some("xml: document has no root element".to_string())
            );
        }
    }

    #[test]
    fn null_handling() {
        // SAFETY: Testing null-safety of all API functions.
        unsafe {
            assert_eq!(hew_xml_is_element(std::ptr::null()), -1);
            assert_eq!(hew_xml_children_count(std::ptr::null()), 0);
            assert!(hew_xml_get_child(std::ptr::null(), 0).is_null());

            let text = read_and_free_string(hew_xml_get_text(std::ptr::null()));
            assert_eq!(text, "");

            let tag = read_and_free_string(hew_xml_get_tag(std::ptr::null()));
            assert_eq!(tag, "");
        }
    }

    #[test]
    fn escaped_content() {
        let xml = "<data>&lt;hello&gt; &amp; world</data>";
        let node = parse(xml);
        assert!(!node.is_null());

        // SAFETY: node is a valid HewXmlNode from parse.
        unsafe {
            let text = read_and_free_string(hew_xml_get_text(node));
            assert_eq!(text, "<hello> & world");

            // Roundtrip preserves escaping
            let serialized = read_and_free_string(hew_xml_to_string(node));
            assert_eq!(serialized, "<data>&lt;hello&gt; &amp; world</data>");

            hew_xml_free(node);
        }
    }

    #[test]
    fn parse_empty_root() {
        let node = parse("<root/>");
        assert!(!node.is_null());

        // SAFETY: node is a valid HewXmlNode from parse.
        unsafe {
            let tag = read_and_free_string(hew_xml_get_tag(node));
            assert_eq!(tag, "root");
            assert_eq!(hew_xml_children_count(node), 0);
            hew_xml_free(node);
        }
    }

    #[test]
    fn parse_reasonable_nesting_succeeds() {
        let xml = "<a><b><c><d><e>ok</e></d></c></b></a>";
        let node = parse(xml);
        assert!(!node.is_null());

        // SAFETY: node is a valid HewXmlNode from parse.
        unsafe {
            let text = read_and_free_string(hew_xml_get_text(node));
            assert_eq!(text, "ok");
            assert!(read_and_free_optional_string(hew_xml_last_error()).is_none());
            hew_xml_free(node);
        }
    }

    #[test]
    fn parse_rejects_excessive_nesting_depth() {
        let open = "<x>".repeat(10_000);
        let close = "</x>".repeat(10_000);
        let xml = format!("{open}{close}");

        let node = parse(&xml);
        assert!(node.is_null());
        // SAFETY: hew_xml_last_error returns an owned managed string or null.
        let last_error = unsafe { read_and_free_optional_string(hew_xml_last_error()) };
        assert_eq!(
            last_error,
            Some("xml: maximum nesting depth (256) exceeded".to_string())
        );
    }

    #[test]
    fn general_entity_references_are_refused_not_echoed_as_text() {
        // quick-xml 0.39 surfaces `&lol;` as a GeneralRef event and does not
        // expand it via the DTD. Echoing the reference back as literal text
        // would hand the caller text the document never contained, so the
        // document is refused instead.
        let xml = r#"<!DOCTYPE foo [<!ENTITY lol "LOL">]><root>&lol;</root>"#;
        let node = parse(xml);
        assert!(node.is_null(), "an unexpanded entity must not parse");
        // SAFETY: hew_xml_last_error returns an owned managed string or null.
        let last_error = unsafe { read_and_free_optional_string(hew_xml_last_error()) };
        assert_eq!(
            last_error,
            Some("xml: `&lol;` is not a known entity reference".to_string())
        );
    }

    #[test]
    fn predefined_entity_references_still_expand() {
        let xml = "<root>a &lt; b &amp; c &gt; d &quot;e&quot; &apos;f&apos;</root>";
        let node = parse(xml);
        assert!(!node.is_null());
        // SAFETY: node is a valid HewXmlNode from parse.
        unsafe {
            let text = read_and_free_string(hew_xml_get_text(node));
            assert_eq!(text, "a < b & c > d \"e\" 'f'");
            hew_xml_free(node);
        }
    }

    #[test]
    fn attribute_entities_are_decoded_before_exposure() {
        let node = parse(r#"<root label="a &lt; b &amp; &quot;q&quot;"/>"#);
        assert!(!node.is_null());
        let name = ManagedString::new("label");
        // SAFETY: node and attribute name are valid.
        unsafe {
            let value = read_and_free_string(hew_xml_get_attribute(node, name.as_ptr()));
            assert_eq!(value, "a < b & \"q\"");
            hew_xml_free(node);
        }
    }

    #[test]
    fn unknown_attribute_entity_is_rejected() {
        let node = parse(r#"<root label="&notDeclared;"/>"#);
        assert!(node.is_null());
        // SAFETY: accessor returns null or a valid allocated string.
        let last_error = unsafe { read_and_free_optional_string(hew_xml_last_error()) };
        assert_eq!(
            last_error,
            Some("xml: element `root` has a malformed attribute".to_owned())
        );
    }

    #[test]
    fn numeric_character_references_still_expand() {
        let node = parse("<root>&#72;&#x69;</root>");
        assert!(!node.is_null());
        // SAFETY: node is a valid HewXmlNode from parse.
        unsafe {
            let text = read_and_free_string(hew_xml_get_text(node));
            assert_eq!(text, "Hi");
            hew_xml_free(node);
        }
    }

    #[test]
    fn multiple_root_elements_are_refused_not_wrapped() {
        // Wrapping them in a synthetic tagless element invents structure the
        // document never had, and serializes back as `<>`.
        let node = parse("<a/><b/>");
        assert!(node.is_null());
        // SAFETY: hew_xml_last_error returns an owned managed string or null.
        let last_error = unsafe { read_and_free_optional_string(hew_xml_last_error()) };
        assert_eq!(
            last_error,
            Some("xml: document has more than one root element".to_string())
        );
    }

    #[test]
    fn non_whitespace_text_outside_the_single_root_is_rejected() {
        for xml in ["before<root/>", "<root/>after"] {
            let node = parse(xml);
            assert!(node.is_null(), "{xml:?} must not parse");
            // SAFETY: accessor returns null or a valid allocated string.
            let last_error = unsafe { read_and_free_optional_string(hew_xml_last_error()) };
            assert_eq!(
                last_error,
                Some("xml: non-whitespace text is not allowed outside the root element".to_owned())
            );
        }
    }

    #[test]
    fn xml_whitespace_around_the_single_root_is_allowed() {
        let node = parse(" \t\r\n<root/>\n");
        assert!(!node.is_null());
        // SAFETY: node is a valid HewXmlNode from parse.
        unsafe { hew_xml_free(node) };
    }

    #[test]
    fn a_close_tag_that_does_not_match_its_open_tag_is_refused() {
        let node = parse("<a><b></c></a>");
        assert!(node.is_null());
        // SAFETY: hew_xml_last_error returns an owned managed string or null.
        let last_error = unsafe { read_and_free_optional_string(hew_xml_last_error()) };
        assert_eq!(
            last_error,
            Some("xml: ill-formed document: expected `</b>`, but `</c>` was found".to_string())
        );
    }

    #[test]
    fn a_close_tag_with_no_open_tag_is_refused() {
        let node = parse("<a/></b>");
        assert!(node.is_null());
        // SAFETY: hew_xml_last_error returns an owned managed string or null.
        let last_error = unsafe { read_and_free_optional_string(hew_xml_last_error()) };
        assert_eq!(
            last_error,
            Some(
                "xml: ill-formed document: close tag `</b>` does not match any open tag"
                    .to_string()
            )
        );
    }

    #[test]
    fn a_malformed_attribute_is_refused_not_dropped() {
        // `b` has no value. Dropping it hands back an element that claims not
        // to carry the attribute the document tried to give it.
        let node = parse("<a b>text</a>");
        assert!(node.is_null());
        // SAFETY: hew_xml_last_error returns an owned managed string or null.
        let last_error = unsafe { read_and_free_optional_string(hew_xml_last_error()) };
        assert_eq!(
            last_error,
            Some("xml: element `a` has a malformed attribute".to_string())
        );
    }

    #[test]
    fn a_text_only_document_has_no_root_element() {
        let node = parse("just text");
        assert!(node.is_null());
        // SAFETY: hew_xml_last_error returns an owned managed string or null.
        let last_error = unsafe { read_and_free_optional_string(hew_xml_last_error()) };
        assert_eq!(
            last_error,
            Some("xml: document has no root element".to_string())
        );
    }

    #[test]
    fn a_single_root_with_a_declaration_and_comments_still_parses() {
        let xml = "<?xml version=\"1.0\"?><!-- lead --><root a=\"1\"><kid/></root><!-- trail -->";
        let node = parse(xml);
        assert!(!node.is_null());
        // SAFETY: node is a valid HewXmlNode from parse.
        unsafe {
            assert_eq!(read_and_free_string(hew_xml_get_tag(node)), "root");
            let attr_name = ManagedString::new("a");
            assert_eq!(
                read_and_free_string(hew_xml_get_attribute(node, attr_name.as_ptr())),
                "1"
            );
            assert_eq!(hew_xml_children_count(node), 1);
            hew_xml_free(node);
        }
    }

    #[test]
    fn to_string_null_returns_null() {
        // SAFETY: testing null-safety of hew_xml_to_string.
        unsafe {
            let s = hew_xml_to_string(std::ptr::null());
            assert!(s.is_null());
        }
    }

    #[test]
    fn get_attribute_null_node_returns_empty() {
        let key = ManagedString::new("id");
        // SAFETY: testing null-safety of hew_xml_get_attribute.
        unsafe {
            let val = hew_xml_get_attribute(std::ptr::null(), key.as_ptr());
            // A null node has no attributes: the canonical-empty null result,
            // not a distinct non-null empty allocation.
            assert!(val.is_null());
            let result = read_and_free_string(val);
            assert_eq!(result, "");
        }
    }
}
