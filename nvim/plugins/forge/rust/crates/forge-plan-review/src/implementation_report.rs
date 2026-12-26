pub(crate) use forge_plan::implementation_report::REVIEW_PREFIX;

/// Identify a report by the exchange that committed it.
pub fn report_exchange(id: &str) -> Option<&str> {
    id.strip_prefix(REVIEW_PREFIX)
}
