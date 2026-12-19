fn frame(track: &[i16], index: usize) -> Option<i16> {
    if index >= track.len() {
        return None;
    }
    let sample = track[index];
    Some(sample.saturating_mul(2))
}

fn length(track: &[i16]) -> usize {
    track.len()
}
