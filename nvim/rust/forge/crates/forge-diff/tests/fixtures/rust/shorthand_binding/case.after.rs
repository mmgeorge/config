struct Badge {
    code: u32,
    active: bool,
}

/// Create an enabled badge.
fn issue(number: u32) -> Badge {
    Badge {
        code: number,
        active: true,
    }
}
