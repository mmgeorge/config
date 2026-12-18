fn batch_bytes(items: usize) -> usize {
    items * 20
}

fn label(enabled: bool) -> &'static str {
    match enabled { true => "active", false => "idle" }
}
