fn dry(level: f32, mix: f32) -> f32 {
    level * (1.0 - mix)
}

fn wet(filtered: f32, mix: f32) -> f32 {
    filtered * mix
}

fn blend(level: f32, filtered: f32, mix: f32) -> f32 {
    dry(level, mix) + wet(filtered, mix)
}

fn silence() -> f32 {
    0.0
}
