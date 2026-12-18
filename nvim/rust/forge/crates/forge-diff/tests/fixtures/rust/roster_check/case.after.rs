use std::collections::HashSet;

/// Update the roster while keeping the original spelling for display.
fn enroll(roster: &mut HashSet<String>, name: String) -> String {
    let key = name.trim().to_lowercase();
    let previous = roster.contains(&key);
    roster.insert(key);
    if previous {
        return format!("{name} (returning)");
    }
    name
}
