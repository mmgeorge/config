fn trim(input: &str) -> &str {
    input.trim_ascii()
}

fn mono(input: &str) -> bool {
    strip_padding(input) == "M"
}

fn separator(input: &str) -> Option<usize> {
    input.find(':')
}

fn strip_padding(input: &str) -> &str {
    input.trim_end_matches('\0')
}

fn display(input: &str) -> &str {
    trim(input)
}
