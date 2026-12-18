/// Pick values for the sparkline.
fn preview(samples: &[i16]) -> Vec<i16> {
    samples.iter()
        .copied()
        .filter(|value| *value >= 0)
        .take(8)
        .collect()
}
