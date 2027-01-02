//! Ordinary YAML values behind the anchor and alias guard.
//!
//! Properties: parsing never panics; peak heap respects the absolute alias
//! expansion policy plus parser overhead; and an admitted document reads
//! back unchanged after it is written.
#![no_main]

use hew_codec::data_value::{parse, to_string, TextFormat};
use libfuzzer_sys::fuzz_target;

mod support;

fuzz_target!(|data: &[u8]| {
    let Ok(text) = std::str::from_utf8(data) else {
        return;
    };
    // Ordinary YAML deliberately uses an absolute expansion budget, not a
    // ratio to the input size. Allow tree/container overhead for that budget;
    // keep the stricter input-relative bound for the typed wire decoders.
    let bound = support::heap_bound(text.len())
        .max(16 * hew_codec::yaml_value::YAML_EXPANSION_BUDGET_UNITS);
    let ours = support::bounded("yaml", bound, || parse(text, TextFormat::Yaml));
    let Ok(value) = ours else { return };
    // A value nested in the reader's last level, or whose serialized YAML
    // exceeds the 1 MiB input cap, can pass the writer's bound.
    let Ok(written) = to_string(&value, TextFormat::Yaml) else {
        return;
    };
    // NaN differs from itself, so compare the text.
    let again = parse(&written, TextFormat::Yaml).expect("the written document parses");
    assert_eq!(to_string(&again, TextFormat::Yaml).as_ref(), Ok(&written));
});
