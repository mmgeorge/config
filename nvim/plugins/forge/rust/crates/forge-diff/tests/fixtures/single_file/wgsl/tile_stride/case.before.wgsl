override tileWidth: u32 = 16u;
fn cellIndex(local: vec2u, layer: u32) -> u32 {
    let area = tileWidth * tileWidth;
    return layer * area + local.y * tileWidth + local.x;
}
