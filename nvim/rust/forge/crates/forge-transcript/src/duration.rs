/// Right-align a tool duration in the transcript's five-cell column.
pub fn tool_duration(milliseconds: Option<u64>) -> String {
    let Some(milliseconds) = milliseconds else {
        return "    —".into();
    };
    let label = duration_label(milliseconds);
    if label.len() <= 5 {
        return format!("{label:>5}");
    }
    format!("{:>4.0e}d", milliseconds as f64 / 86_400_000.0)
}

/// Show sub-second tool durations in milliseconds.
pub fn duration_label(milliseconds: u64) -> String {
    if milliseconds < 1000 {
        return format!("{milliseconds}ms");
    }
    elapsed_label(milliseconds / 1000)
}

/// Show completed seconds below one minute and tenths of larger units thereafter.
pub fn elapsed_label(seconds: u64) -> String {
    let (divisor, unit) = match seconds {
        0..60 => return format!("{seconds}s"),
        60..3600 => (60, 'm'),
        3600..86400 => (3600, 'h'),
        _ => (86400, 'd'),
    };
    let whole = seconds / divisor;
    let tenth = (seconds % divisor) * 10 / divisor;
    if tenth == 0 {
        format!("{whole}{unit}")
    } else {
        format!("{whole}.{tenth}{unit}")
    }
}

#[cfg(test)]
mod tests {
    /// Tool rows and headings agree on either side of each second boundary.
    #[test]
    fn tool_rows_and_headings_show_completed_seconds() {
        for (milliseconds, row) in [
            (0, "  0ms"),
            (92, " 92ms"),
            (999, "999ms"),
            (1_000, "   1s"),
            (1_999, "   1s"),
            (2_000, "   2s"),
            (14_300, "  14s"),
            (59_999, "  59s"),
            (60_000, "   1m"),
            (90_000, " 1.5m"),
            (150_000, " 2.5m"),
            (3_599_999, "59.9m"),
            (3_600_000, "   1h"),
        ] {
            assert_eq!(super::tool_duration(Some(milliseconds)), row);
            assert_eq!(super::duration_label(milliseconds), row.trim());
        }
        assert_eq!(super::tool_duration(None), "    —");
    }
}
