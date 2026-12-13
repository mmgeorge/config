/// Choose a Markdown fence longer than every backtick run in the retained source.
pub(super) fn fenced(language: &str, source: &str) -> String {
    let longest = source
        .split(|character| character != '`')
        .map(str::len)
        .max()
        .unwrap_or(0);
    let fence = "`".repeat(longest.saturating_add(1).max(3));
    format!(
        "{fence}{language}\n{source}{}{fence}\n",
        if source.ends_with('\n') { "" } else { "\n" }
    )
}
