fn input_gain(sample: f32) -> f32 {
    sample.abs().min(1.0)
}

fn sum(left: f32, right: f32) -> f32 {
    left + right
}

fn balance(left: f32, right: f32) -> f32 {
    right - left
}

fn stereo(left: f32, right: f32) -> [f32; 2] {
    [sum(left, right), balance(left, right)]
}

fn output_gain(sample: f32) -> f32 {
    sample.abs().min(1.0)
}
