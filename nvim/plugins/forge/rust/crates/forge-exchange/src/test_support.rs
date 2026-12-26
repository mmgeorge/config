//! Fixtures for exchange consumers.
use crate::{
    Exchange,
    checks::{
        CheckRun, CommandCheck,
        model::{CheckCommand, CheckRunContext},
    },
    timeline::TimelinePlacement,
};
use forge_checks::{CheckCategory, CheckState, ConfigSnapshot};
use forge_protocol::checks::{Invocation, Operation, Selector};

/// Create a pending run at the start of the owning exchange's timeline.
pub fn check_run(id: &str, session_id: &str, exchange_id: &str, started_at_ms: i64) -> CheckRun {
    CheckRun {
        id: id.into(),
        placement: Box::new(TimelinePlacement::Exchange {
            session_id: session_id.into(),
            exchange_id: exchange_id.into(),
            node_count: 0,
        }),
        revision: 0,
        context: run_context(),
        lifecycle: Vec::new(),
        workspace: ".".into(),
        started_at_ms,
        completed_at_ms: None,
        state: CheckState::Pending,
        commands: Vec::new(),
    }
}

/// Create a check of the whole project with no recorded output or execution evidence.
pub fn command_check(id: &str) -> CommandCheck {
    CommandCheck {
        id: id.into(),
        command: id.into(),
        context: command_context(id),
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

/// Create the context of a run that no task requested in a project without checks.
pub fn run_context() -> CheckRunContext {
    CheckRunContext {
        task_id: None,
        snapshot: ConfigSnapshot::from_definitions(
            &std::env::temp_dir().join("forge-absent-project"),
            &[],
        )
        .expect("a missing project has no check helpers"),
    }
}

/// Create the context of a type check that runs the named definition on the whole project.
pub fn command_context(name: &str) -> CheckCommand {
    CheckCommand {
        outcome: None,
        invocation: None,
        definition_id: name.into(),
        name: name.into(),
        category: CheckCategory::TypeCheck,
        directory: ".".into(),
        selection: Invocation {
            check: name.into(),
            operation: Operation::Run,
            select: Selector::All,
        },
    }
}

/// Create a running exchange owned by the primary agent of session `session`.
pub fn running_exchange(id: &str) -> Exchange {
    Exchange {
        finalization_error: None,
        collection: None,
        cancellation_requested: false,
        stop_unrecorded_provider_work: false,
        check_scope_id: None,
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
        checkpoint_diff_text: None,
        provider_checkpoint_id: None,
        approval_resolution: Vec::new(),
        host_file_changes: Vec::new(),
        check_setup: false,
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

        awaiting_input: false,
        clock: crate::ExchangeClock::Running {
            elapsed_ms: 20,
            started_at_ms: 30,
        },
    }
}
