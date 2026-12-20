const FADE_MS: u32 = 20;

fn attenuate(level: f32) -> f32 {
    level / 2.0
}

fn preview(input: f32) -> f32 {
    attenuate(input)
}
