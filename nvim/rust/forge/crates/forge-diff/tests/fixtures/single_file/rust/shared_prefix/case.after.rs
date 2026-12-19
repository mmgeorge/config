fn limits(samples: &[i16]) -> (i16, i16) {
    let floor = lowest(samples);
    let peak = highest(samples);
    (floor, peak)
}

fn lowest(samples: &[i16]) -> i16 {
    let active = samples.iter().copied().filter(|x| *x != 0);
    active.min().unwrap_or(0)
}

fn highest(samples: &[i16]) -> i16 {
    let active = samples.iter().copied().filter(|x| *x != 0);
    active.max().unwrap_or(0)
}
