//! Owned XML nodes for the browser VM.

use hew_codec::xml::Node;
use wasm_bindgen::prelude::*;

/// A node owns its subtree even when the parent is closed.
#[wasm_bindgen]
#[derive(Debug)]
pub struct SandboxXmlNode(Node);

/// Parse an XML document using the standard library's parser.
///
/// # Errors
/// Returns the same parse diagnostic as the native and WASI bindings.
#[wasm_bindgen(js_name = parseSandboxXml)]
pub fn parse_sandbox_xml(source: &str) -> Result<SandboxXmlNode, String> {
    Node::parse(source).map(SandboxXmlNode)
}

#[wasm_bindgen]
impl SandboxXmlNode {
    #[must_use]
    pub fn serialize(&self) -> String {
        self.0.serialize()
    }

    #[must_use]
    pub fn tag(&self) -> String {
        self.0.tag().to_owned()
    }

    #[must_use]
    pub fn attribute(&self, name: &str) -> String {
        self.0.attribute(name).to_owned()
    }

    #[wasm_bindgen(js_name = childCount)]
    #[must_use]
    pub fn child_count(&self) -> i32 {
        self.0.child_count()
    }

    #[must_use]
    pub fn child(&self, index: i32) -> Option<Self> {
        self.0.child(index).map(Self)
    }

    #[must_use]
    pub fn text(&self) -> String {
        self.0.text()
    }

    #[wasm_bindgen(js_name = isElement)]
    #[must_use]
    pub fn is_element(&self) -> bool {
        self.0.is_element()
    }
}
