//! The wire between the HTTP module and a `wasm32` host.
//!
//! A frame is a little-endian `u32` header length, a JSON header and the raw
//! body. The host owns the network: it routes a local address to the listener
//! of the same program and fetches everything else itself.

use std::time::Duration;

use hew_runtime::async_io::library;
use serde_json::Value;

#[link(wasm_import_module = "hew_net")]
extern "C" {
    /// Claim `port` (0 picks one). Returns it, or a negated errno.
    #[link_name = "listen"]
    fn host_listen(port: i32) -> i32;
    /// Returns whether anyone still wants the frame.
    #[link_name = "send"]
    fn host_send(frame: *const u8, len: usize) -> bool;
    /// Block until a frame arrives or `timeout_ms` passes (negative: no limit).
    /// With 0, only let the host deliver what is due.
    /// Returns the frame's length, or 0 without one.
    #[link_name = "wait"]
    fn host_wait(timeout_ms: i64) -> usize;
    /// Copy out the frame just announced. Returns the length of the next one
    /// that already arrived, or 0.
    #[link_name = "take"]
    fn host_take(frame: *mut u8) -> usize;
}

pub(super) fn listen(port: u16) -> Result<u16, i32> {
    library::install_pump(pump);
    // SAFETY: the call passes no memory.
    let port = unsafe { host_listen(i32::from(port)) };
    u16::try_from(port).map_err(|_| -port)
}

/// Returns false once the client the frame is for has gone.
pub(super) fn send(header: &Value, body: &[u8]) -> bool {
    library::install_pump(pump);
    let header = header.to_string();
    let mut frame = Vec::with_capacity(4 + header.len() + body.len());
    frame.extend_from_slice(&u32::try_from(header.len()).unwrap_or(0).to_le_bytes());
    frame.extend_from_slice(header.as_bytes());
    frame.extend_from_slice(body);
    // SAFETY: the host reads the frame during the call.
    unsafe { host_send(frame.as_ptr(), frame.len()) }
}

fn pump(max_wait: Option<Duration>) {
    super::host_client::cancel_abandoned();
    // Round up, so that a due timer is due when the driver looks again.
    let timeout = max_wait.map_or(-1, |wait| {
        i64::try_from(wait.as_nanos().div_ceil(1_000_000)).unwrap_or(-1)
    });
    // SAFETY: the call passes no memory.
    let mut len = unsafe { host_wait(timeout) };
    while len != 0 {
        let mut frame = vec![0; len];
        // SAFETY: the host fills exactly the length it announced.
        len = unsafe { host_take(frame.as_mut_ptr()) };
        let (header, body) = parse(&frame);
        match header["type"].as_str() {
            Some("request") => super::server::arrived(&header, body),
            Some("response" | "failed") => super::host_client::answered(&header),
            Some("chunk" | "end") => super::host_client::body_arrived(&header, body),
            _ => {}
        }
    }
}

fn parse(frame: &[u8]) -> (Value, &[u8]) {
    let Some((len, rest)) = frame.split_first_chunk::<4>() else {
        return (Value::Null, &[]);
    };
    let (header, body) = rest.split_at(rest.len().min(u32::from_le_bytes(*len) as usize));
    (serde_json::from_slice(header).unwrap_or(Value::Null), body)
}

pub(super) fn id(header: &Value) -> u32 {
    header["id"]
        .as_u64()
        .and_then(|id| u32::try_from(id).ok())
        .unwrap_or(0)
}

pub(super) fn text(header: &Value, field: &str) -> String {
    header[field].as_str().unwrap_or_default().to_owned()
}

pub(super) fn headers(header: &Value) -> Vec<(String, String)> {
    serde_json::from_value(header["headers"].clone()).unwrap_or_default()
}
