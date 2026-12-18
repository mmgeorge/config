/// Pick values for the sparkline.
fn preview(samples: &[i16]) -> Vec<i16> {
    samples.iter()
        .copied()
        .take(8)
        .filter(|value| *value >= 0)
        .collect()
}
