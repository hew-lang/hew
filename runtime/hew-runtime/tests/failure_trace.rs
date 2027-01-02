//! Keep the compact and full console reports usable on native and WASI.

use hew_runtime::failure_record::{format_with, Backtrace, FailureRecord};

#[test]
fn full_trace_keeps_both_addresses_when_a_frame_has_a_name() {
    let mut record = FailureRecord::new(212);
    record.set_message("negative fee");
    record.site.file = c"port fees.hew".as_ptr();
    record.site.line = 17;
    record.build.image_base = 0x4000;
    record.push_frame(0x4160);
    record.frames[0].hew_fn = c"charge".as_ptr();
    record.frames[0].file = record.site.file;
    record.frames[0].line = 12;
    let report = |level| {
        let mut buffer = [0; 1024];
        let len = format_with(&record, level, false, &mut buffer);
        String::from_utf8(buffer[..len].to_vec()).unwrap()
    };
    let brief = report(Backtrace::Hew);
    let full = report(Backtrace::Full);
    for text in [&brief, &full] {
        let mut lines = text.lines();
        let failure = lines.next().unwrap();
        assert!(failure.contains("port fees.hew:17") && failure.contains("negative fee"));
        let frame = lines.find(|line| line.contains("charge")).unwrap();
        assert!(frame.contains("declared at port fees.hew:12"));
    }
    for address in ["0x4160", "0x4000"] {
        assert!(!brief.contains(address));
        assert!(full.contains(address), "{full}");
    }
}
