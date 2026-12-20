fn margin(rows: usize) -> usize {
    rows + 20
}

fn capacity(raw: &str) -> usize {
    raw.parse::<usize>().unwrap_or(0)
}
