const FADE_MS: u32 = 20;

fn first(track: &[i16]) -> Option<i16> {
    track.iter().find(|&&x| x != 0).copied()
}
