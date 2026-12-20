fn limits(samples: &[i16]) -> (i16, i16) {
    let active = samples.iter().copied().filter(|x| *x != 0);
    let floor = active.clone().min().unwrap_or(0);
    let peak = active.max().unwrap_or(0);
    (floor, peak)
}
