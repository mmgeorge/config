fn center(value: u16) -> i32 {
    i32::from(value) - 32768
}

fn left(value: u16) -> i32 {
    i32::from(value) - 32768
}

fn right(value: u16) -> i32 {
    center(value)
}
