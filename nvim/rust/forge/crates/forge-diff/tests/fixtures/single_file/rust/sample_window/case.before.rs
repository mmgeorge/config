fn cut(samples: &[i16], start: usize, count: usize) -> &[i16] {
    let end = start.saturating_add(count);
    samples.get(start..end).unwrap_or_default()
}

fn head(samples: &[i16]) -> &[i16] {
    cut(samples, 0, 16)
}
