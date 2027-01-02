//! XML parsing, navigation and serialization for all Hew hosts.

const MAX_XML_DEPTH: usize = 256;

// ---------------------------------------------------------------------------
// Internal tree representation
// ---------------------------------------------------------------------------

/// An XML node: either an element with tag, attributes, and children, or a
/// text node containing character data.
#[derive(Debug, Clone)]
enum XmlNodeKind {
    /// `<tag attr="val">children…</tag>`
    Element {
        tag: String,
        attributes: Vec<(String, String)>,
        children: Vec<XmlNodeKind>,
    },
    /// Character data between tags.
    Text(String),
}

// ---------------------------------------------------------------------------
// Parsing (quick-xml event reader → tree)
// ---------------------------------------------------------------------------

use quick_xml::events::BytesStart;

/// Recursive frame used during tree construction.
struct Frame {
    tag: String,
    attributes: Vec<(String, String)>,
    children: Vec<XmlNodeKind>,
}

#[derive(Debug)]
enum ParseXmlError {
    Malformed,
    Reader(String),
    MaximumDepthExceeded,
    NoRootElement,
    MultipleRootElements,
    TextOutsideRoot,
    MismatchedClose { expected: String, found: String },
    UnexpectedClose(String),
    InvalidAttribute(String),
    InvalidName(String),
    UnknownEntity(String),
}

/// What is wrong with the document. quick-xml's own message names only the
/// kind of error and leaves the detail to its source.
fn reader_detail(error: &quick_xml::Error) -> String {
    use quick_xml::Error;
    match error {
        Error::Syntax(detail) => format!("syntax error: {detail}"),
        Error::IllFormed(detail) => format!("ill-formed document: {detail}"),
        Error::InvalidAttr(detail) => format!("error while parsing attribute: {detail}"),
        Error::Io(detail) => format!("I/O error: {detail}"),
        Error::Encoding(detail) => detail.to_string(),
        Error::Escape(detail) => detail.to_string(),
        Error::Namespace(detail) => detail.to_string(),
    }
}

impl ParseXmlError {
    fn message(&self) -> String {
        match self {
            Self::Malformed => "xml: parse error".to_owned(),
            Self::Reader(detail) => format!("xml: {detail}"),
            Self::MaximumDepthExceeded => {
                format!("xml: maximum nesting depth ({MAX_XML_DEPTH}) exceeded")
            }
            Self::NoRootElement => "xml: document has no root element".to_owned(),
            Self::MultipleRootElements => "xml: document has more than one root element".to_owned(),
            Self::TextOutsideRoot => {
                "xml: non-whitespace text is not allowed outside the root element".to_owned()
            }
            Self::MismatchedClose { expected, found } => {
                format!("xml: `</{found}>` does not close `<{expected}>`")
            }
            Self::UnexpectedClose(tag) => {
                format!("xml: `</{tag}>` closes an element that was never opened")
            }
            Self::InvalidAttribute(tag) => {
                format!("xml: element `{tag}` has a malformed attribute")
            }
            Self::InvalidName(name) => format!("xml: `{name}` is not a valid XML name"),
            Self::UnknownEntity(name) => {
                format!("xml: `&{name};` is not a known entity reference")
            }
        }
    }
}

/// Decode an element or attribute name, refusing what XML 1.0 §2.3 does not
/// call a `Name`. The reader splits names on whitespace and `/` alone, so it
/// hands back an empty name for `<\t/>` and quotes or `=` inside others;
/// keeping one would print a document no reader accepts.
fn name(text: &str) -> Result<String, ParseXmlError> {
    let mut chars = text.chars();
    let valid = chars.next().is_some_and(is_name_start) && chars.all(is_name_char);
    if valid {
        Ok(text.to_owned())
    } else {
        Err(ParseXmlError::InvalidName(text.to_owned()))
    }
}

fn is_name_start(ch: char) -> bool {
    matches!(ch,
        ':' | 'A'..='Z' | '_' | 'a'..='z'
        | '\u{C0}'..='\u{D6}' | '\u{D8}'..='\u{F6}' | '\u{F8}'..='\u{2FF}'
        | '\u{370}'..='\u{37D}' | '\u{37F}'..='\u{1FFF}' | '\u{200C}'..='\u{200D}'
        | '\u{2070}'..='\u{218F}' | '\u{2C00}'..='\u{2FEF}' | '\u{3001}'..='\u{D7FF}'
        | '\u{F900}'..='\u{FDCF}' | '\u{FDF0}'..='\u{FFFD}' | '\u{10000}'..='\u{EFFFF}')
}

fn is_name_char(ch: char) -> bool {
    is_name_start(ch)
        || matches!(ch,
            '-' | '.' | '0'..='9' | '\u{B7}' | '\u{300}'..='\u{36F}' | '\u{203F}'..='\u{2040}')
}

/// Extract tag name and attributes from a [`BytesStart`] event.
///
/// A malformed attribute is a parse failure, not something to drop: silently
/// discarding it would hand back an element that claims not to carry the
/// attribute the document tried to give it.
fn extract_tag_and_attrs(
    e: &BytesStart<'_>,
) -> Result<(String, Vec<(String, String)>), ParseXmlError> {
    let tag = name(e.name().as_ref())?;
    let mut attributes = Vec::new();
    for attribute in e.attributes() {
        let Ok(a) = attribute else {
            return Err(ParseXmlError::InvalidAttribute(tag));
        };
        let key = name(a.key.as_ref())?;
        let Ok(val) = a.normalized_value(quick_xml::XmlVersion::Implicit1_0) else {
            return Err(ParseXmlError::InvalidAttribute(tag));
        };
        let val = val.into_owned();
        attributes.push((key, val));
    }
    Ok((tag, attributes))
}

/// Push a node onto the parent frame or into the top-level list.
fn push_node(stack: &mut [Frame], top_level: &mut Vec<XmlNodeKind>, node: XmlNodeKind) {
    if let Some(parent) = stack.last_mut() {
        parent.children.push(node);
    } else {
        top_level.push(node);
    }
}

/// Flush the accumulated text buffer into the tree if it contains
/// non-whitespace content.
fn flush_text(buf: &mut String, stack: &mut [Frame], top_level: &mut Vec<XmlNodeKind>) {
    if buf.trim().is_empty() {
        buf.clear();
    } else {
        let text = std::mem::take(buf);
        push_node(stack, top_level, XmlNodeKind::Text(text));
    }
}

/// Validate the document-level shape and return its sole element root.
fn sole_document_root(mut roots: Vec<XmlNodeKind>) -> Result<XmlNodeKind, ParseXmlError> {
    if !roots
        .iter()
        .any(|node| matches!(node, XmlNodeKind::Element { .. }))
    {
        return Err(ParseXmlError::NoRootElement);
    }
    if roots.iter().any(|node| {
        matches!(
            node,
            XmlNodeKind::Text(text)
                if !text
                    .chars()
                    .all(|ch| matches!(ch, ' ' | '\t' | '\r' | '\n'))
        )
    }) {
        return Err(ParseXmlError::TextOutsideRoot);
    }
    roots.retain(|node| !matches!(node, XmlNodeKind::Text(_)));
    match roots.len() {
        0 => Err(ParseXmlError::NoRootElement),
        1 => Ok(roots.remove(0)),
        _ => Err(ParseXmlError::MultipleRootElements),
    }
}

/// Build a tree of [`XmlNodeKind`] from an XML string using quick-xml.
fn parse_xml(xml: &str) -> Result<XmlNodeKind, ParseXmlError> {
    use quick_xml::events::Event;
    use quick_xml::reader::Reader;

    let mut reader = Reader::from_str(xml);
    reader.config_mut().expand_empty_elements = false;
    // quick-xml 0.39 does not expose an external-entity-resolution toggle:
    // general/entity references are surfaced as `Event::GeneralRef` and are not
    // expanded against external resources by default. Preserve that fail-closed
    // behaviour here rather than attempting any custom resolution.
    let mut stack: Vec<Frame> = Vec::new();
    let mut top_level: Vec<XmlNodeKind> = Vec::new();

    // quick-xml 0.38+ emits entity references (`&lt;`, `&amp;`, etc.) as
    // separate `Event::GeneralRef` events rather than embedding them in
    // `BytesText`.  We accumulate consecutive Text and GeneralRef events
    // into a single buffer and flush it as one `XmlNodeKind::Text` when a
    // non-text event arrives.
    let mut text_buf = String::new();

    loop {
        match reader.read_event() {
            Ok(Event::Start(ref e)) => {
                flush_text(&mut text_buf, &mut stack, &mut top_level);
                if stack.len() + 1 > MAX_XML_DEPTH {
                    return Err(ParseXmlError::MaximumDepthExceeded);
                }
                let (tag, attributes) = extract_tag_and_attrs(e)?;
                stack.push(Frame {
                    tag,
                    attributes,
                    children: Vec::new(),
                });
            }
            Ok(Event::End(ref e)) => {
                flush_text(&mut text_buf, &mut stack, &mut top_level);
                let closing = e.name().as_ref().to_string();
                let Some(frame) = stack.pop() else {
                    return Err(ParseXmlError::UnexpectedClose(closing));
                };
                if frame.tag != closing {
                    return Err(ParseXmlError::MismatchedClose {
                        expected: frame.tag,
                        found: closing,
                    });
                }
                let node = XmlNodeKind::Element {
                    tag: frame.tag,
                    attributes: frame.attributes,
                    children: frame.children,
                };
                push_node(&mut stack, &mut top_level, node);
            }
            Ok(Event::Empty(ref e)) => {
                flush_text(&mut text_buf, &mut stack, &mut top_level);
                if stack.len() + 1 > MAX_XML_DEPTH {
                    return Err(ParseXmlError::MaximumDepthExceeded);
                }
                let (tag, attributes) = extract_tag_and_attrs(e)?;
                let node = XmlNodeKind::Element {
                    tag,
                    attributes,
                    children: Vec::new(),
                };
                push_node(&mut stack, &mut top_level, node);
            }
            // Literal line breaks read as XML 1.0 defines them: CRLF and a
            // lone CR become LF. A `&#13;` reference keeps its CR.
            Ok(Event::Text(ref e)) => {
                text_buf.push_str(&e.xml_content(quick_xml::XmlVersion::Implicit1_0));
            }
            Ok(Event::GeneralRef(ref e)) => match &**e {
                "lt" => text_buf.push('<'),
                "gt" => text_buf.push('>'),
                "amp" => text_buf.push('&'),
                "quot" => text_buf.push('"'),
                "apos" => text_buf.push('\''),
                _ => {
                    // An unresolvable reference is malformed XML. Echoing it
                    // back as literal text would silently turn a broken
                    // document into one that parses.
                    let Ok(Some(ch)) = e.resolve_char_ref() else {
                        return Err(ParseXmlError::UnknownEntity(e.as_ref().to_string()));
                    };
                    text_buf.push(ch);
                }
            },
            Ok(Event::CData(ref e)) => {
                flush_text(&mut text_buf, &mut stack, &mut top_level);
                let text = e
                    .xml_content(quick_xml::XmlVersion::Implicit1_0)
                    .into_owned();
                if !text.is_empty() {
                    push_node(&mut stack, &mut top_level, XmlNodeKind::Text(text));
                }
            }
            Ok(Event::Eof) => {
                flush_text(&mut text_buf, &mut stack, &mut top_level);
                break;
            }
            Ok(_) => {}
            Err(err) => return Err(ParseXmlError::Reader(reader_detail(&err))),
        }
    }

    if !stack.is_empty() {
        return Err(ParseXmlError::Malformed);
    }

    // A well-formed XML document has exactly one root element. Wrapping
    // several in a synthetic tagless element would invent structure the
    // document never had, and serializing that tree back produces `<>`.
    sole_document_root(top_level)
}

// ---------------------------------------------------------------------------
// Serialization (tree → XML string)
// ---------------------------------------------------------------------------

/// Serialize an [`XmlNodeKind`] tree back to an XML string.
fn serialize_xml(node: &XmlNodeKind) -> String {
    let mut buf = String::new();
    write_node(&mut buf, node);
    buf
}

fn write_node(buf: &mut String, node: &XmlNodeKind) {
    match node {
        XmlNodeKind::Element {
            tag,
            attributes,
            children,
        } => {
            buf.push('<');
            buf.push_str(tag);
            for (k, v) in attributes {
                buf.push(' ');
                buf.push_str(k);
                buf.push_str("=\"");
                buf.push_str(&escape_attr(v));
                buf.push('"');
            }
            if children.is_empty() {
                buf.push_str("/>");
            } else {
                buf.push('>');
                for child in children {
                    write_node(buf, child);
                }
                buf.push_str("</");
                buf.push_str(tag);
                buf.push('>');
            }
        }
        XmlNodeKind::Text(text) => {
            if !text.is_empty() && text.trim().is_empty() {
                // The reader ignores whitespace-only ordinary text as
                // indentation, but retains explicit CDATA. Keep that
                // distinction when printing a whitespace-only text node.
                // Such nodes originate in CDATA, whose CRs are already LF.
                buf.push_str("<![CDATA[");
                buf.push_str(text);
                buf.push_str("]]>");
            } else {
                buf.push_str(&escape_text(text));
            }
        }
    }
}

/// Escape special characters in text content.
///
/// A carriage return is written as a reference: a reader normalizes a
/// literal one to a line feed, which would change the text.
fn escape_text(s: &str) -> String {
    escape(s, false)
}

/// Escape special characters in attribute values.
///
/// Tab, line feed and carriage return are written as references: a reader
/// normalizes literal whitespace in an attribute value to spaces, so a value
/// that holds them would not survive a round trip.
fn escape_attr(s: &str) -> String {
    escape(s, true)
}

fn escape(s: &str, attribute: bool) -> String {
    let mut out = String::with_capacity(s.len());
    for ch in s.chars() {
        match ch {
            '&' => out.push_str("&amp;"),
            '<' => out.push_str("&lt;"),
            '>' => out.push_str("&gt;"),
            '\r' => out.push_str("&#13;"),
            '"' if attribute => out.push_str("&quot;"),
            '\t' if attribute => out.push_str("&#9;"),
            '\n' if attribute => out.push_str("&#10;"),
            _ => out.push(ch),
        }
    }
    out
}

/// Recursively collect text content from a node tree.
fn collect_text(node: &XmlNodeKind, buf: &mut String) {
    match node {
        XmlNodeKind::Text(t) => buf.push_str(t),
        XmlNodeKind::Element { children, .. } => {
            for child in children {
                collect_text(child, buf);
            }
        }
    }
}

/// A document root or a subtree owned independently of its parent.
#[derive(Debug)]
pub struct Node(XmlNodeKind);

impl Node {
    /// Parse one XML document.
    ///
    /// # Errors
    /// Returns a diagnostic when the input is malformed or exceeds the depth limit.
    pub fn parse(source: &str) -> Result<Self, String> {
        parse_xml(source).map(Self).map_err(|error| error.message())
    }

    /// Render this subtree as XML.
    #[must_use]
    pub fn serialize(&self) -> String {
        serialize_xml(&self.0)
    }

    /// Return the element name, or the empty string for a text node.
    #[must_use]
    pub fn tag(&self) -> &str {
        match &self.0 {
            XmlNodeKind::Element { tag, .. } => tag,
            XmlNodeKind::Text(_) => "",
        }
    }

    /// Return whether the named attribute is present on this element node.
    #[must_use]
    pub fn has_attribute(&self, name: &str) -> bool {
        let XmlNodeKind::Element { attributes, .. } = &self.0 else {
            return false;
        };
        attributes.iter().any(|(key, _)| key == name)
    }

    /// Return the named attribute, or an empty string if absent.
    #[must_use]
    pub fn attribute(&self, name: &str) -> &str {
        let XmlNodeKind::Element { attributes, .. } = &self.0 else {
            return "";
        };
        attributes
            .iter()
            .find(|(key, _)| key == name)
            .map_or("", |(_, value)| value)
    }

    fn children(&self) -> &[XmlNodeKind] {
        match &self.0 {
            XmlNodeKind::Element { children, .. } => children,
            XmlNodeKind::Text(_) => &[],
        }
    }

    /// Count child elements and text nodes in document order.
    #[must_use]
    pub fn child_count(&self) -> i32 {
        i32::try_from(self.children().len()).unwrap_or(i32::MAX)
    }

    /// Copy a child so that closing its parent leaves it usable.
    #[must_use]
    pub fn child(&self, index: i32) -> Option<Self> {
        self.children()
            .get(usize::try_from(index).ok()?)
            .cloned()
            .map(Self)
    }

    /// Collect descendant text in document order.
    #[must_use]
    pub fn text(&self) -> String {
        let mut text = String::new();
        collect_text(&self.0, &mut text);
        text
    }

    /// Whether this node is an element.
    #[must_use]
    pub const fn is_element(&self) -> bool {
        matches!(&self.0, XmlNodeKind::Element { .. })
    }
}
