fn blend(level: f32, filtered: f32, mix: f32) -> f32 {
    level * (1.0 - mix) + filtered * mix
}

fn silence() -> f32 {
    0.0
}
