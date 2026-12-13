use super::*;

#[derive(Serialize)]
struct DiscussionUsage<'a> {
    exchange_id: &'a str,
    turn_id: &'a crate::provider::TurnId,
    sequence: usize,
    input_tokens: Option<u64>,
    cached_input_tokens: Option<u64>,
    cached: Option<bool>,
    duration_ms: &'a Option<u64>,
}

impl HarnessBroker {
    /// Record accepted prompt-cache measurements in the discussion fork's diagnostic log.
    pub(super) fn record_discussion_model_usage(
        &self,
        exchange_id: &str,
        mutation: &crate::exchange::UsageMutation,
    ) {
        if self.session.purpose != crate::session::SessionPurpose::InlineDiscussion {
            return;
        }
        let (sequence, previous, report) = mutation.record();
        let Some(usage) = report.usage() else {
            return;
        };
        if previous
            .and_then(|report| report.usage().as_ref())
            .is_some_and(|previous| {
                previous.input == usage.input && previous.cached_input == usage.cached_input
            })
        {
            return;
        }
        self.trace.record_info(
            &self.session.id,
            "discussion.model_usage",
            &DiscussionUsage {
                exchange_id,
                turn_id: &mutation.address().turn_id,
                sequence,
                input_tokens: usage.input,
                cached_input_tokens: usage.cached_input,
                cached: usage.cached_input.map(|tokens| tokens > 0),
                duration_ms: report.reported_duration_ms(),
            },
        );
    }
}
