/// Format a beverage receipt.
fn receipt(count: usize, espresso: bool) -> String {
    if espresso {
        format!("Espresso × {count}")
    } else {
        format!("Café × {count}")
    }
}
