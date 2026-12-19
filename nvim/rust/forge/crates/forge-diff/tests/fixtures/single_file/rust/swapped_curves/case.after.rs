fn attack(time: f32) -> f32 {
    time.sqrt()
}

fn release(time: f32) -> f32 {
    time.powi(2)
}

fn envelope(rising: bool, time: f32) -> f32 {
    if rising { attack(time) } else { release(time) }
}
