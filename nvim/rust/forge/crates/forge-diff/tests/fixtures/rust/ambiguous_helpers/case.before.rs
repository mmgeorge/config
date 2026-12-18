fn quote(cents: u32) -> u32 {
    let rounded = cents.div_ceil(5) * 5;
    rounded + 20
}
