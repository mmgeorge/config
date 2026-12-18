use std::collections::HashSet;

/// Update the roster while keeping the original spelling for display.
fn enroll(roster: &mut HashSet<String>, name: String) -> String {
    let key = name.trim().to_lowercase();
    roster.insert(key);
    name
}
