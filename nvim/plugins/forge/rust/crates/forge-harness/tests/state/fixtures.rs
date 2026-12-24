use forge_harness::error::Result;
use forge_harness::session::SessionInfo;
use forge_harness::session::planning::PlanRecord;

/// Build a session record for history fixtures.
pub(super) fn session(id: &str, workspace: &str) -> Result<SessionInfo> {
    Ok(SessionInfo {
        id: id.into(),
        primary_agent_id: forge_thread_identity::primary_agent_id(id),
        name: id.into(),
        workspace: workspace.into(),
        provider: "mock".into(),
        model: "default".into(),
        effort: "medium".into(),
        approval_mode: forge_harness::session::ApprovalMode::Ask,
        created_at_ms: 1,
        updated_at_ms: 1,
        aside: None,
        purpose: Default::default(),
        background: false,
        git_checkpoints_disabled: false,
        provider_session_id: None,
        provider_checkpoint_id: None,
        model_label: None,
        provider_label: String::new(),
        resolved_model: None,
        plan_executor: Default::default(),
        approval_timeout: Default::default(),
        tool_timeout: Default::default(),
        context_window: None,
        service_tier: Default::default(),
        access: Default::default(),
        shell: Default::default(),
        active_task: None,
        lease_owner: None,
        native_fork: false,
        native_compact: false,
        context_usage: None,
    })
}

/// Build a draft for plan history fixtures.
pub(super) fn draft(id: &str, session_id: &str) -> Result<PlanRecord> {
    Ok(PlanRecord {
        id: id.into(),
        session_id: session_id.into(),
        title: "Structured plan".into(),
        request: "Implement the plan".into(),
        state: forge_harness::session::planning::PlanState::Generating,
        working_path: "working.json".into(),
        document_version: 1,
        model_revision: 0,
        user_revision: 0,
        created_at_ms: 1,
        updated_at_ms: 1,
        submitted_version: None,
        accepted_revision: None,
        manual_changes: Vec::new(),
        unplaced_review_comments: Vec::new(),
        review_digest: None,
        accepted_digest: None,
        elicitation: None,
        review: None,
        question_ledger: Default::default(),
        generation: Default::default(),
        validation_warning: Vec::new(),
    })
}

/// Build a plan implementation record for history fixtures.
pub(super) fn implementation(
    session_id: &str,
    plan_id: &str,
) -> Result<forge_harness::session::planning::PlanExecutionRecord> {
    Ok(forge_harness::session::planning::PlanExecutionRecord {
        id: "execution".into(),
        session_id: session_id.into(),
        plan_id: plan_id.into(),
        state: forge_harness::session::planning::PlanExecutionState::Active,
        original_revision: 1,
        revision: 1,
        generation: 0,
        baseline_checkpoint: None,
        manual_verification: Vec::new(),
        implementation_report: None,
        planning_provider_session_id: None,
        execution_provider_session_id: None,
        lifecycle: Vec::new(),
        findings: Vec::new(),
        progress: Default::default(),
        revision_history: Vec::new(),
        approval_comments: Vec::new(),
        pending_revision_reason: None,
        resume_after_review: false,
        scanned_sources: Default::default(),
        workspace_checkpoint: None,
        scanned_draft_version: 0,
        created_at_ms: 1,
        completed_at_ms: None,
    })
}
