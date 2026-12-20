pub fn header_size() -> usize {
    8
}

pub fn admissible(count: usize) -> bool {
    (1..=128).contains(&count)
}
