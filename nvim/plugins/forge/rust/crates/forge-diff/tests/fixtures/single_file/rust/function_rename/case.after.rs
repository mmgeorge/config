fn baz(value: u32) -> u32 {
    value + 1
}

fn total(count: u32) -> u32 {
    baz(count)
}
