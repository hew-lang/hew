//! Compact numbers for table cells.

/// `850ns`, `6.5µs`, `95ms`, `14.2s`, `3m 05s`, `1h 02m`, `3d 04h`.
pub fn duration(ns: u64) -> String {
    let secs = ns / 1_000_000_000;
    match ns {
        0..1_000 => format!("{ns}ns"),
        1_000..1_000_000 => scaled(ns, 1_000, "µs"),
        1_000_000..1_000_000_000 => scaled(ns, 1_000_000, "ms"),
        1_000_000_000..60_000_000_000 => {
            format!("{secs}.{}s", ns % 1_000_000_000 / 100_000_000)
        }
        _ => match secs {
            0..3_600 => format!("{}m {:02}s", secs / 60, secs % 60),
            3_600..86_400 => format!("{}h {:02}m", secs / 3_600, secs % 3_600 / 60),
            _ => format!("{}d {:02}h", secs / 86_400, secs % 86_400 / 3_600),
        },
    }
}

/// One decimal below ten, none above.
fn scaled(value: u64, unit: u64, suffix: &str) -> String {
    if value < unit * 10 {
        format!("{}.{}{suffix}", value / unit, value % unit * 10 / unit)
    } else {
        format!("{}{suffix}", value / unit)
    }
}

/// `999`, `12.3k`, `4.5M`.
pub fn count(value: u64) -> String {
    match value {
        0..10_000 => value.to_string(),
        10_000..1_000_000 => format!("{}.{}k", value / 1_000, value % 1_000 / 100),
        1_000_000..1_000_000_000 => {
            format!("{}.{}M", value / 1_000_000, value % 1_000_000 / 100_000)
        }
        _ => format!("{}G", value / 1_000_000_000),
    }
}

pub fn bytes(value: u64) -> String {
    const UNITS: [&str; 4] = ["KiB", "MiB", "GiB", "TiB"];
    if value < 1_024 {
        return format!("{value} B");
    }
    let mut unit = 0;
    let mut scale = 1_024;
    while value / scale >= 1_024 && unit + 1 < UNITS.len() {
        unit += 1;
        scale *= 1_024;
    }
    format!(
        "{}.{} {}",
        value / scale,
        value % scale * 10 / scale,
        UNITS[unit]
    )
}

/// A rate, with one decimal below ten.
pub fn rate(value: f64) -> String {
    if value == 0.0 {
        "0".to_owned()
    } else if value.abs() < 10.0 {
        format!("{value:.1}")
    } else {
        #[expect(
            clippy::cast_possible_truncation,
            clippy::cast_sign_loss,
            reason = "a displayed rate is rounded, and the cast saturates"
        )]
        let whole = value.abs().round() as u64;
        format!("{}{}", if value < 0.0 { "-" } else { "" }, count(whole))
    }
}

/// The last `width` samples as bars, scaled to the largest of them. A few
/// messages stay low bars.
pub fn spark(samples: impl DoubleEndedIterator<Item = u64>, width: usize) -> String {
    const BARS: [char; 8] = ['▁', '▂', '▃', '▄', '▅', '▆', '▇', '█'];
    let mut shown: Vec<u64> = samples.rev().take(width).collect();
    shown.reverse();
    let top = shown.iter().copied().max().unwrap_or(0).max(8);
    shown
        .into_iter()
        .map(|sample| {
            let step = u128::from(sample) * 7 / u128::from(top);
            BARS[usize::try_from(step).unwrap_or(7)]
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn durations_keep_two_or_three_digits() {
        for (ns, text) in [
            (850, "850ns"),
            (6_540, "6.5µs"),
            (95_000_000, "95ms"),
            (14_290_000_000, "14.2s"),
            (185_000_000_000, "3m 05s"),
            (3_720_000_000_000, "1h 02m"),
            (273_600_000_000_000, "3d 04h"),
        ] {
            assert_eq!(duration(ns), text);
        }
    }

    #[test]
    fn counts_bytes_and_rates_shorten() {
        assert_eq!(count(9_999), "9999");
        assert_eq!(count(12_345), "12.3k");
        assert_eq!(count(4_560_000), "4.5M");
        assert_eq!(bytes(1_023), "1023 B");
        assert_eq!(bytes(8_093_642), "7.7 MiB");
        assert_eq!(rate(4.96), "5.0");
        assert_eq!(rate(-64.2), "-64");
    }

    #[test]
    fn a_sparkline_shows_the_latest_samples_against_their_peak() {
        assert_eq!(spark([90, 0, 40, 70].into_iter(), 3), "▁▅█");
        assert_eq!(spark([0, 2].into_iter(), 3), "▁▂");
    }
}
