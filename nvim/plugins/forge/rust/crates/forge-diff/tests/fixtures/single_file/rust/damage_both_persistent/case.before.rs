const FADE_MS: u32 = 10;

fn channels(stereo: bool) -> usize {
    if stereo { 2 } else { 1 }
}

fn skip(offset: usize) -> usize {
    offset *
}
