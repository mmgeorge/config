/// Separate report review identities from UUID plan records and their annotations.
pub const REVIEW_PREFIX: &str = "execution-report-";
/// Identify a report by the exchange that committed it.
pub fn report_exchange(id: &str) -> Option<&str> {
    id.strip_prefix(REVIEW_PREFIX)
}
