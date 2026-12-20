struct Badge {
    code: u32,
    active: bool,
}

/// Create an enabled badge.
fn issue(code: u32) -> Badge {
    Badge {
        code,
        active: true,
    }
}
