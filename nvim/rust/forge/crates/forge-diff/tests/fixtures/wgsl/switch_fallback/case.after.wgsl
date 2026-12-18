const CLEAR = 0u;
const CLOUD = 1u;
const SNOW = 2u;
fn opacity(kind: u32) -> f32 {
    switch kind {
        case CLEAR: { return 0.0; }
        case CLOUD: { return 0.6; }
        case SNOW: { return 1.0; }
        default: { return 0.0; }
    }
}
