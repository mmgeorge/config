fn peak(track: &[i16]) -> u16 {
    track.iter().map(|x| x.unsigned_abs()).max().unwrap_or(0)
}

fn floor(track: &[i16]) -> u16 {
    track.iter().map(|x| x.unsigned_abs()).min().unwrap_or(0)
}

fn clipped(track: &[i16]) -> bool {
    peak(track) == 32768
}
