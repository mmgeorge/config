const FADE_MS: u32 = 20;

fn channels(stereo: bool) -> usize {
    if stereo { 2 } else { 4 }
}

fn skip(offset: usize) -> usize {
    offset *
}
