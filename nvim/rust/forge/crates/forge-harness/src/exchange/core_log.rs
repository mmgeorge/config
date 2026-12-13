/// Retain original owners across native operation handoffs.
pub(crate) struct CoreEventLog {
    operations: std::sync::Arc<crate::provider::operation::OperationRegistry>,
}

impl CoreEventLog {
    /// Create the native operation registry.
    pub(crate) fn new() -> Self {
        Self {
            operations: Default::default(),
        }
    }

    /// Get the shared registry of original native operation ownership.
    pub(crate) fn operations(
        &self,
    ) -> std::sync::Arc<crate::provider::operation::OperationRegistry> {
        self.operations.clone()
    }
}

/// Persist a real host session once before exercising owner command or core-evidence storage.
#[cfg(test)]
pub(crate) fn persist_test_session(root: &std::path::Path, id: &str) -> crate::error::Result<()> {
    use crate::session::SessionStore;
    let mut store = crate::storage::writer::HistoryWriter::lease_for(root)?;
    if store.load_session(id)?.is_some() {
        return Ok(());
    }
    let session = crate::session::HarnessSession {
        id: id.into(),
        primary_agent_id: forge_thread_identity::primary_agent_id(id),
        name: "Core evidence fixture".into(),
        workspace: "workspace".into(),
        provider: "mock".into(),
        model: "mock".into(),
        approval_mode: crate::session::ApprovalMode::Ask,
        created_at_ms: 0,
        updated_at_ms: 0,
        provider_fork_state: crate::session::ProviderForkState::Ready,
        aside: None,
        purpose: Default::default(),
        background: false,
        git_checkpoints_disabled: false,
        auto_compaction: Default::default(),
        last_compaction_turn: None,
        provider_session_id: None,
        provider_checkpoint_id: None,
        model_label: None,
        provider_label: String::new(),
        resolved_model: None,
        effort: String::new(),
        plan_executor: Default::default(),
        plan_compact: false,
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
    };
    store.save_session(&session)
}
