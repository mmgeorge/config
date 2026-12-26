use forge_exchange::timeline::SessionEventKind;

/// Describe the native limiting condition without treating a normal turn result as a notice.
pub fn turn_stop_notice(reason: forge_provider_api::turn::TurnEndReason) -> Option<&'static str> {
    use forge_provider_api::turn::TurnEndReason;
    match reason {
        TurnEndReason::Normal => None,
        TurnEndReason::Refusal => Some("The provider refused to continue."),
        TurnEndReason::TokenLimit => {
            Some("The provider stopped because it reached its token limit.")
        }
        TurnEndReason::RequestLimit => {
            Some("The provider stopped because this turn reached its model-request limit.")
        }
    }
}

/// Format task and session event text for the live and saved timeline writers.
pub(crate) fn session_event_text(event: &SessionEventKind) -> String {
    match event {
        SessionEventKind::TaskAdvancement { message } => message.clone(),
        SessionEventKind::TaskFinished { outcome } => outcome.summary_text(),
        SessionEventKind::Compaction { .. } => "Context compaction".into(),
    }
}
