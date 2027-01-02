//! `std.encoding.value` through the C ABI, in each text format.
//!
//! The first byte selects the format. Properties: parsing never panics or
//! leaks; a parsed value prints, and the text parses back to an equal value
//! (or, for a NaN, which never equals itself, to the same text).
#![no_main]

use hew_std::data_value::{
    hew_data_eq, hew_data_free, hew_data_last_error, hew_data_parse, hew_data_stringify,
};
use libfuzzer_sys::fuzz_target;

mod support;
use support::{take, Managed};

const YAML: i32 = 1;

fuzz_target!(|data: &[u8]| {
    let Some((selector, text)) = support::selector_text(data) else {
        return;
    };
    let format = i32::from(selector % 3);
    let input = Managed::new(text);
    // SAFETY: `input` is a live managed string for each borrow below, and
    // every value handle is released exactly once.
    unsafe {
        let value = hew_data_parse(input.ptr(), format);
        if value.is_null() {
            return;
        }
        let printed = hew_data_stringify(value, format);
        let error = take(hew_data_last_error());
        if printed.is_null() && !error.is_empty() {
            // YAML limits what it emits, so it may refuse what it read.
            assert!(
                format == YAML,
                "format {format} cannot print a value it parsed: {error}"
            );
            hew_data_free(value);
            return;
        }
        let printed = Managed::adopt(printed);
        let reparsed = hew_data_parse(printed.ptr(), format);
        let error = take(hew_data_last_error());
        assert!(
            !reparsed.is_null(),
            "format {format} refuses its own output ({error}): {:?}",
            printed.text()
        );
        if hew_data_eq(value, reparsed) != 1 {
            let again = Managed::adopt(hew_data_stringify(reparsed, format));
            assert!(
                printed.text().to_lowercase().contains("nan") && again.text() == printed.text(),
                "format {format} round trip changed the value: {:?}",
                printed.text()
            );
        }
        hew_data_free(reparsed);
        hew_data_free(value);
    }
});
