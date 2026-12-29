//! Dynamic Protocol Buffers messages owned by one browser VM run.

use hew_codec::protobuf::{Message, Value};
use wasm_bindgen::prelude::*;

#[wasm_bindgen]
#[derive(Debug)]
pub struct SandboxProtoMessage(Message);

/// Start an empty message. Field numbers are checked by the Hew module.
#[must_use]
#[wasm_bindgen(js_name = newSandboxProtobuf)]
pub fn new_sandbox_protobuf() -> SandboxProtoMessage {
    SandboxProtoMessage(Message::default())
}

#[wasm_bindgen]
impl SandboxProtoMessage {
    #[wasm_bindgen(js_name = setVarint)]
    pub fn set_varint(&mut self, number: u32, value: i64) {
        self.0
            .set_field(number, Value::Varint(value.cast_unsigned()));
    }

    #[must_use]
    pub fn varint(&self, number: u32, fallback: i64) -> i64 {
        self.0
            .varint(number, fallback.cast_unsigned())
            .cast_signed()
    }

    #[wasm_bindgen(js_name = setString)]
    pub fn set_string(&mut self, number: u32, text: String) {
        self.0.set_field(number, Value::Bytes(text.into_bytes()));
    }

    #[must_use]
    pub fn string(&self, number: u32) -> String {
        self.0.string(number).unwrap_or_default().to_owned()
    }

    /// The message's heap-budget size once `number` holds a varint.
    #[must_use]
    #[wasm_bindgen(js_name = bytesAfterVarint)]
    pub fn bytes_after_varint(&self, number: u32) -> u64 {
        self.0.retained_bytes_with(number, &Value::Varint(0))
    }

    /// The message's heap-budget size once `number` holds `text`.
    #[must_use]
    #[wasm_bindgen(js_name = bytesAfterString)]
    pub fn bytes_after_string(&self, number: u32, text: &str) -> u64 {
        self.0
            .retained_bytes_with(number, &Value::Bytes(text.as_bytes().to_vec()))
    }

    #[must_use]
    pub fn has(&self, number: u32) -> bool {
        self.0.field(number).is_some()
    }
}
