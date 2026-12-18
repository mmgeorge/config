override tileWidth: u32 = 16u;
override tileHeight: u32 = 8u;
fn cellIndex(local: vec2u, layer: u32) -> u32 {
    let area = tileWidth * tileHeight;
    return layer * area + local.y * tileWidth + local.x;
}
