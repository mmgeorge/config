//! Fixtures for exchange consumers.
use crate::{
    Exchange,
    checks::{CheckRun, CommandCheck},
    timeline::TimelineOwner,
};
use forge_checks::CheckState;

/// Create a pending run at the start of the owning exchange's timeline.
pub fn check_run(id: &str, session_id: &str, exchange_id: &str, started_at_ms: i64) -> CheckRun {
    CheckRun {
        id: id.into(),
        owner: Box::new(TimelineOwner::Exchange {
            session_id: session_id.into(),
            exchange_id: exchange_id.into(),
            node_count: 0,
        }),
        revision: 0,
        context: None,
        lifecycle: Vec::new(),
        shell: Default::default(),
        executable: None,
        workspace: ".".into(),
        environment_digest: "fixture".into(),
        started_at_ms,
        completed_at_ms: None,
        cancelled_inputs: None,
        cancelled_run_id: None,
        state: CheckState::Pending,
        progress: Default::default(),
        planned_tests: None,
        workspace_identity: None,
        workspace_digest: Default::default(),
        commands: Vec::new(),
    }
}

/// Create a selected command with no recorded output or execution evidence.
pub fn command_check(id: &str) -> CommandCheck {
    CommandCheck {
        selected: true,
        evidence: None,
        reused_from: None,
        id: id.into(),
        command: id.into(),
        context: None,
        state: CheckState::Pending,
        started_at_ms: None,
        completed_at_ms: None,
        exit_code: None,
        error: None,
        output_bytes: 0,
        live_output: Default::default(),
        preview: String::new(),
        result: None,
        adapter_progress: None,
    }
}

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
