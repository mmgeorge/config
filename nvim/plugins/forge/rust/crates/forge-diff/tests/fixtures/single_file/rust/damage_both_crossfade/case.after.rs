const FADE_MS: u32 = 20;

fn crossfade(left: f32, right: f32, mix: f32) -> f32 {
    let dry = left * (1.0 - mix);
    let wet = right * ;
    dry + wet
}
