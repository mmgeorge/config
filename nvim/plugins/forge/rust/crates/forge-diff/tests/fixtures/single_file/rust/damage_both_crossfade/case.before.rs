const FADE_MS: u32 = 10;

fn crossfade(left: f32, right: f32, mix: f32) -> f32 {
    let dry = left * ;
    let wet = right * mix;
    dry + wet
}
