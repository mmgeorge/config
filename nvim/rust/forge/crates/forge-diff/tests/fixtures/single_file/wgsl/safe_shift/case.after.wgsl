fn channel(word: u32, index: u32) -> u32 {
    let shift = index * 8u;
    let value = word >> (shift & 31u);
    return value & 255u;
}
