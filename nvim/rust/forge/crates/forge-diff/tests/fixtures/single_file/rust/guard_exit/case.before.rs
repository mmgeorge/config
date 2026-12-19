fn frame(track: &[i16], index: usize) -> Option<i16> {
    if index < track.len() {
        let sample = track[index];
        Some(sample.saturating_mul(2))
    } else {
        None
    }
}

fn length(track: &[i16]) -> usize {
    track.len()
}
