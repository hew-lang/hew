//! Admission at WebSocket message boundaries on accepted connections.

use std::io::Cursor;

use tungstenite::protocol::frame::{
    coding::{Data, OpCode},
    FrameHeader,
};

/// Tungstenite can read ahead across frames, retain a partial header, and
/// return a control message in the middle of a fragmented data message. Count
/// each data message when its first byte arrives and retire it when the framer
/// returns it. Only a frame header needs to be retained between socket reads.
#[derive(Debug, Default)]
pub(super) struct Session {
    header: Vec<u8>,
    payload_left: u64,
    admitted: usize,
    reading: bool,
    closing: bool,
    pub(super) handshake_started: bool,
}

impl Session {
    pub(super) fn received(&mut self, mut bytes: &[u8]) {
        if self.closing {
            return;
        }
        while !bytes.is_empty() {
            if self.payload_left > 0 {
                let take = bytes
                    .len()
                    .min(usize::try_from(self.payload_left).unwrap_or(usize::MAX));
                self.payload_left -= take as u64;
                bytes = &bytes[take..];
                continue;
            }
            if self.header.is_empty()
                && matches!(
                    OpCode::from(bytes[0] & 0xf),
                    OpCode::Data(Data::Text | Data::Binary)
                )
            {
                self.admitted += 1;
            }
            // A masked header with a 64-bit length occupies at most 14 bytes.
            let before = self.header.len();
            let take = bytes.len().min(14 - before);
            self.header.extend_from_slice(&bytes[..take]);
            let mut cursor = Cursor::new(&self.header);
            match FrameHeader::parse(&mut cursor) {
                Ok(Some((_, length))) => {
                    let used = usize::try_from(cursor.position()).expect("bounded frame header");
                    bytes = &bytes[used - before..];
                    self.header.clear();
                    self.payload_left = length;
                }
                // The next read completes the header. An invalid frame is
                // rejected by tungstenite on this same read.
                Ok(None) | Err(_) => return,
            }
        }
    }

    pub(super) fn begin_read(&mut self) -> bool {
        self.reading = true;
        !self.at_close_boundary()
    }

    pub(super) fn delivered(&mut self) {
        self.reading = false;
        self.admitted = self.admitted.saturating_sub(1);
    }

    pub(super) fn close(&mut self) -> bool {
        self.closing = true;
        // Bytes read ahead during the previous message are admitted only
        // when the framer has started receiving the next one.
        self.admitted = usize::from(self.reading && self.admitted != 0);
        self.at_close_boundary()
    }

    pub(super) fn at_close_boundary(&self) -> bool {
        self.closing && self.admitted == 0
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_single_header_byte_admits_the_whole_fragmented_message() {
        let mut session = Session::default();
        assert!(session.begin_read());
        session.received(&[0x01]);
        assert!(!session.close());
        session.received(&[0x01, b'a', 0x89, 0, 0x80, 1, b'b']);
        assert!(!session.at_close_boundary());
        session.delivered();
        assert!(session.at_close_boundary());
    }

    #[test]
    fn control_frames_and_read_ahead_preserve_message_boundaries() {
        let mut session = Session::default();
        assert!(session.begin_read());
        session.received(&[0x89, 1, 3]);
        session.received(&[0x82, 0x81, 0, 0, 0, 0, 1, 0x81]);
        session.delivered();
        assert!(session.close(), "the next message was only read ahead");
    }
}
