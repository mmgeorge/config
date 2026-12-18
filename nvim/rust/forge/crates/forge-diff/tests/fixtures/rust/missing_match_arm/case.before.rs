fn batch_bytes(items: usize) -> usize {
    items * 10
}

fn label(enabled: bool) -> &'static str {
    match enabled { true => "active", false => }
}
