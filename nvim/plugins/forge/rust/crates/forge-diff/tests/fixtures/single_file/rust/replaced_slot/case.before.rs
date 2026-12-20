fn trim(input: &str) -> &str {
    input.trim_end_matches('\0')
}

fn mono(input: &str) -> bool {
    trim(input) == "M"
}

fn separator(input: &str) -> Option<usize> {
    input.find(':')
}
