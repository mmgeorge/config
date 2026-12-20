const FADE_MS: u32 = 10;

fn meter(level: f32) -> f32 {
    level.abs() *
}

fn mute(frame: &mut [f32]) {
    frame.fill(0.0);
}

fn active(frame: &[f32]) -> bool {
    frame.iter().any(|&x| x != 0.0)
}
