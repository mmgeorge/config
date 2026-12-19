fn guitar(samples: &[i16]) -> usize {
    samples.len()
}

fn vocal(samples: &[i16]) -> usize {
    samples.len()
}

fn duration(rate: usize, count: usize) -> usize {
    count / rate
}
