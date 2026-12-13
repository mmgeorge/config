//! Fixtures for exchange consumers.
use crate::Exchange;

/// Create a running exchange owned by the primary agent of session `session`.
pub fn running_exchange(id: &str) -> Exchange {
    Exchange {
        finalization_error: None,
        collection: None,
        cancellation_requested: false,
        stop_unrecorded_provider_work: false,
        check_owner: None,
        input_message_id: None,
        provider_retry: None,
        agent_id: "session:agent:primary".into(),
        id: id.into(),
        session_id: "session".into(),
        ordinal: 1,
        prompt: "work".into(),
        opening: crate::ExchangeOpening::user_text("work".into()),
        opening_access_label: None,
        approval_mode: None,
        phase: crate::ExchangePhase::Running,
        checkpoint_before: None,
        checkpoint_after: None,
        attributed_diff_text: None,
        checkpoint_diff_text: None,
        attributed_matches_checkpoint: false,
        provider_checkpoint_id: None,
        approval_resolution: Vec::new(),
        tool_timeout: Vec::new(),
        host_file_changes: Vec::new(),
        check_setup: None,
        turn: Vec::new(),
        turn_by_invocation: Default::default(),
        created_at_ms: 10,
        entry: Default::default(),
        tool_counter: Default::default(),
        content_index: Default::default(),
        node_list: Default::default(),
        metrics: crate::ExchangeMetrics::default(),
        comment: Vec::new(),
        closed_input_consumption: Vec::new(),

        question: crate::ExchangeQuestion::None,
        clock: crate::ExchangeClock::Running {
            elapsed_ms: 20,
            started_at_ms: 30,
        },
    }
}
