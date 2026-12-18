pub fn admissible(count: usize) -> bool {
    (1..=128).contains(&count)
}

pub fn packet_size(count: usize) -> usize {
    count * 4
}
