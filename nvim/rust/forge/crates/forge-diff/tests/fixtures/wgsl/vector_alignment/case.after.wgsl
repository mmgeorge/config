struct Particle {
    velocity: vec2f,
    age: f32,
    @align(16) mass: f32,
}
@group(0) @binding(0) var<storage, read> particles: array<Particle>;
fn momentum(i: u32) -> vec2f {
    return particles[i].mass * particles[i].velocity;
}
