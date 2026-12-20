/// Count readings in the lower band.
fn below(samples: &[u16], cutoff: u16) -> usize {
    samples.iter().filter(|&&v| v <= cutoff).count()
}

/// Get the first sample beyond the cutoff.
fn first_high(samples: &[u16], cutoff: u16) -> Option<usize> {
    samples.iter().position(|&v| v > cutoff)
}
