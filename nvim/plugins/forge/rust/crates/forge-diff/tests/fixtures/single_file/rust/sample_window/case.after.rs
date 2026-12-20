struct Window {
    start: usize,
    count: usize,
}

fn cut(samples: &[i16], window: Window) -> &[i16] {
    let end = window.start.saturating_add(window.count);
    samples.get(window.start..end).unwrap_or_default()
}

fn head(samples: &[i16]) -> &[i16] {
    cut(samples, Window { start: 0, count: 16 })
}
