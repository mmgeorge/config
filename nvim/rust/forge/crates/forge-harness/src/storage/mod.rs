use crate::provider::ScopeOwner;
pub(crate) mod admission;
mod agent_message;
mod agent_policy;

pub(crate) mod configuration;
mod continuation;
mod current;
pub mod database;
mod event_store;
pub use event_store::IndexedFileChanges;
pub(crate) use event_store::InheritedForkCheckpoint;
pub(crate) use event_store::authored_prompt::PromptId;
pub(crate) use event_store::authored_prompt::{RecallEligibility, insert as authored_insert};
pub(crate) use event_store::checkpoint::EditsSummary;
pub use event_store::checkpoint::IndexedCheckpointDiff;
pub(crate) use event_store::checkpoint::Role as ExchangeCheckpointRole;
pub(crate) use event_store::question as event_questions;
pub(crate) use event_store::{
    DocumentBodyPage, DocumentPage, DocumentTextBody, DocumentTextRole, IndexedPlanPatch,
};
mod history_checklist;
mod history_checkpoint;
pub(crate) use history_checklist::CommittedChecklist;
mod history_compaction;
pub(crate) use history_compaction::RetainedCompaction;
mod history_host_effect;
mod history_input;
mod history_message;
mod history_order;
pub(crate) use history_order::{CommittedReadRows, ReadEvidence, RetainedRead};
mod history_terminal;
pub(crate) use history_terminal::SettledTerminal;
mod history_turn_metadata;
mod history_turn_start;
pub(crate) use history_turn_metadata::SettledTurnMetadata;
mod history_usage;
pub(crate) use history_usage::SettledUsage;
pub(crate) use history_usage::{ReportedTokenAmount, TokenAmount};
pub(crate) mod inspection;
pub(crate) mod layout;
pub(crate) mod lifecycle;
pub(crate) mod model_jumplist;
pub(crate) mod model_pin;
pub mod objects;
mod observed_agent;
pub(crate) use observed_agent::{
    ObservedAgentContent, ObservedHostHistoryEdit, ObservedUserMessage, ObservedUserSource,
};
mod ownership;
pub(crate) mod preferences;
mod question;
mod reader;
pub(crate) use ownership::DescendantUnsettled;
pub(crate) use reader::HistoryReader;
mod recovery;
pub(crate) use recovery::{DetachedSettlement, interrupt_detached_exchange};
pub mod state;
pub(crate) mod status_question;
mod task;
mod terminal;
pub(crate) use state::{bootstrap_lock, exclusive_file_lock};
pub(crate) use task::{
    ForegroundCloseCheckpoint, ImplementationReportHistory, PlanAmendmentHistory,
    PlanArtifactGuard, PlanSubmissionHistory, TaskEffects,
};
pub(crate) use terminal::{TerminalCommit, TerminalDisposition};
mod tool_output;
pub(crate) use tool_output::{SettledToolAppend, SettledToolReplacement, SettledToolUpdate};
pub(crate) mod writer;

#[cfg(test)]
mod concurrency_tests;
#[cfg(test)]
mod reliability_tests;

use crate::agent::Agent;
use crate::checkpoint::CheckpointRecord;
use crate::exchange::Exchange;
use crate::plan::{PlanExecutionRecord, PlanLifecycleRecord, PlanRecord};
use crate::session::{HarnessPreference, HarnessSession, SessionStore};
use crate::timeline::SessionEventRecord;
use anyhow::{Context, Result};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
use std::fs;
use std::path::Path;

const PREFERENCE_FORMAT_VERSION: u32 = 44;
const OBJECT_RECLAMATION_PENDING: &str = "object-reclamation.pending";

/// Reclaim unreachable objects after the initialized host releases its state leases.
/// An active owner or an interrupted pass leaves the request for a later idle shutdown.
pub fn reclaim_pending_objects(root: &Path) -> Result<Option<u64>> {
    let pending = state::directory(root).join(OBJECT_RECLAMATION_PENDING);
    match pending.symlink_metadata() {
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error).context("read pending object reclamation marker"),
        Ok(metadata) => anyhow::ensure!(
            metadata.is_file() && !layout::is_link(&pending)?,
            "object reclamation marker is not a plain file"
        ),
    }
    event_store::reclaim_idle_objects(
        root,
        || Ok(()),
        || match fs::remove_file(&pending) {
            Ok(()) => Ok(()),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(()),
            Err(error) => Err(error).context("remove completed object reclamation marker"),
        },
    )
}

/// Keeps storage failures explicit at the host boundary, including the configured contention wait.
pub fn error_message(error: &anyhow::Error) -> String {
    if let Some(provider) = error
        .chain()
        .find_map(|cause| cause.downcast_ref::<crate::provider::ProviderError>())
    {
        // Normalized provider errors already render their operation and cause.
        // Expanding their source chain repeats that same failure at each layer.
        return provider.to_string();
    }
    let sqlite = error
        .chain()
        .find_map(|cause| cause.downcast_ref::<rusqlite::Error>());
    if let Some(rusqlite::Error::SqliteFailure(code, _)) = sqlite {
        if matches!(
            code.code,
            rusqlite::ErrorCode::DatabaseBusy | rusqlite::ErrorCode::DatabaseLocked
        ) {
            return format!(
                "SQLite contention prevented this operation (configured lock wait: 5 seconds). The operation failed; it was not silently retried. {error:#}"
            );
        }
        return format!("SQLite storage failure: {error:#}");
    }
    distinct_cause_message(error)
}

/// Render an error chain without repeating a cause that an outer layer already displays.
/// Several typed wrappers both print and expose their cause, so `{:#}` alone renders it twice.
pub fn distinct_cause_message(error: &anyhow::Error) -> String {
    let mut message = String::new();
    for cause in error.chain() {
        let text = cause.to_string();
        if message.contains(&text) {
            continue;
        }
        if !message.is_empty() {
            message.push_str(": ");
        }
        message.push_str(&text);
    }
    message
}

/// Saved conversation and its picker metadata.
#[derive(Serialize)]
pub(crate) struct ListedSession {
    /// Saved conversation metadata.
    #[serde(flatten)]
    pub(crate) session: HarnessSession,
    /// When the latest exchange closed, or when the session was created.
    pub(crate) last_activity_at_ms: i64,
    /// Number of plan artifacts available in the session's artifact list.
    pub(crate) artifact_count: i64,
    /// Whether the session has an exchange, inherited history, or a pending prompt.
    pub(crate) has_conversation: bool,
    /// Whether the user pinned this session in the picker.
    pub(crate) pinned: bool,
    /// Whether the user archived this session in the picker.
    pub(crate) archived: bool,
}

/// Bind editor authority to the operating-system lock held by this runtime.
struct SessionRuntimeOwner {
    client_id: String,
    _lock: fs::File,
}

/// Owns SQLite metadata and content-addressed objects for the Harness broker.
pub struct SqliteStore {
    connection: writer::OrderedConnection,
    admission: std::sync::Arc<admission::AdmissionRegistry>,
    current_exchange: std::cell::RefCell<Option<current::CurrentExchangeCache>>,
    session_lock: std::collections::HashMap<String, std::sync::Arc<SessionRuntimeOwner>>,
    data_root: std::path::PathBuf,
    pub objects: objects::ObjectStore,
}

impl SqliteStore {
    /// Keeps related observations on one committed SQLite snapshot while writers continue.
    pub(crate) fn read_snapshot<Value>(
        &self,
        read: impl FnOnce() -> Result<Value>,
    ) -> Result<Value> {
        if !self.connection.is_autocommit() {
            return read();
        }
        let transaction = self.connection.unchecked_transaction()?;
        let value = read()?;
        transaction.commit()?;
        Ok(value)
    }

    /// Holds an operating-system lock for the lifetime of one session owner.
    pub(crate) fn lock_session(&mut self, session_id: &str, client_id: &str) -> Result<()> {
        if let Some(owner) = self.prepare_session_owner(session_id, client_id)? {
            self.session_lock
                .insert(session_id.to_owned(), std::sync::Arc::new(owner));
        }
        Ok(())
    }

    fn prepare_session_owner(
        &self,
        session_id: &str,
        client_id: &str,
    ) -> Result<Option<SessionRuntimeOwner>> {
        if let Some(owner) = self.session_lock.get(session_id) {
            anyhow::ensure!(
                owner.client_id == client_id,
                "Harness session lease ownership changed"
            );
            return Ok(None);
        }
        let lock = self.acquire_runtime_lock(session_id)?;
        Ok(Some(SessionRuntimeOwner {
            client_id: client_id.to_owned(),
            _lock: lock,
        }))
    }

    fn session_owner(
        &self,
        session_id: &str,
        client_id: &str,
    ) -> Result<&std::sync::Arc<SessionRuntimeOwner>> {
        self.session_lock
            .get(session_id)
            .filter(|owner| owner.client_id == client_id)
            .context("session requires current runtime ownership")
    }

    /// Locate the process lock that one session's runtime owner holds.
    fn runtime_lock_path(&self, session_id: &str) -> std::path::PathBuf {
        state::version_directory(&self.data_root, crate::storage::state::VERSION)
            .join("session-owner")
            .join(format!(
                "{}.lock",
                crate::plan::digest(session_id.as_bytes())
            ))
    }

    /// Report whether a live runtime owner, in this process or another, holds a session.
    ///
    /// The probe takes the owner lock and releases it at once, so it never keeps an owner
    /// from starting afterwards. A missing lock file means no owner ever ran under this state
    /// version.
    pub(crate) fn session_owner_live(&self, session_id: &str) -> Result<bool> {
        let probe = match fs::OpenOptions::new()
            .read(true)
            .write(true)
            .open(self.runtime_lock_path(session_id))
        {
            Ok(probe) => probe,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(false),
            Err(error) => return Err(anyhow::anyhow!("open session runtime lock: {error}")),
        };
        match probe.try_lock() {
            Ok(()) => Ok(false),
            Err(fs::TryLockError::WouldBlock) => Ok(true),
            Err(fs::TryLockError::Error(error)) => {
                Err(anyhow::anyhow!("probe session runtime ownership: {error}"))
            }
        }
    }

    /// Acquires an independent lock handle for runtime ownership or session deletion.
    fn acquire_runtime_lock(&self, session_id: &str) -> Result<fs::File> {
        let path = self.runtime_lock_path(session_id);
        if let Some(directory) = path.parent() {
            fs::create_dir_all(directory)?;
        }
        let owner = fs::OpenOptions::new()
            .create(true)
            .truncate(false)
            .read(true)
            .write(true)
            .open(&path)?;
        match owner.try_lock() {
            Ok(()) => {}
            Err(fs::TryLockError::WouldBlock) => {
                return Err(crate::session::SessionLeaseConflict {
                    session_id: session_id.to_owned(),
                    native_fork: self
                        .load_session(session_id)?
                        .is_some_and(|session| session.native_fork),
                }
                .into());
            }
            Err(error) => {
                return Err(anyhow::anyhow!(
                    "acquire session runtime ownership: {error}"
                ));
            }
        }
        Ok(owner)
    }
    /// Open current history, replacing an incompatible database without migrating sessions.
    pub fn open(data_root: &Path) -> Result<Self> {
        fs::create_dir_all(data_root)
            .with_context(|| format!("create Harness data directory {}", data_root.display()))?;
        let connection = database::HistoryConnection::open(data_root)?;
        Self::from_history(data_root, connection)
    }

    /// Open initialized storage without schema writes.
    pub fn read_only(data_root: &Path) -> Result<Self> {
        let connection = database::HistoryConnection::read_only(data_root)?;
        Self::from_history(data_root, connection)
    }

    fn from_history(data_root: &Path, connection: database::HistoryConnection) -> Result<Self> {
        Ok(Self {
            connection: writer::OrderedConnection::new(connection),
            admission: admission::registry(&state::directory(data_root))?,
            current_exchange: Default::default(),
            session_lock: Default::default(),
            data_root: data_root.to_owned(),
            objects: objects::ObjectStore::open(data_root)?,
        })
    }

    /// Load the last model controls selected for one provider and workspace.
    pub fn load_preference(
        &self,
        workspace: &str,
        provider: &str,
    ) -> Result<Option<HarnessPreference>> {
        let payload: Option<serde_json::Value> = self.load_payload(
            "SELECT payload FROM preferences.preference_record WHERE workspace = ?1 AND backend = ?2",
            params![workspace, provider],
        )?;
        let Some(payload) = payload else {
            return Ok(None);
        };
        anyhow::ensure!(
            payload["format_version"] == PREFERENCE_FORMAT_VERSION,
            "unsupported saved workspace preference format"
        );
        let preference = payload
            .get("preference")
            .filter(|preference| preference.is_object())
            .context("saved workspace preference is not an object")?;
        Ok(Some(serde_json::from_value(preference.clone())?))
    }

    /// Persist the last model controls selected for one provider and workspace.
    pub fn save_preference(
        &mut self,
        workspace: &str,
        provider: &str,
        preference: &HarnessPreference,
    ) -> Result<()> {
        // History handles attach settings read-only, so the record commits through its own
        // settings connection rather than inside a history transaction.
        preferences::open(&self.data_root)?.execute(
            "INSERT INTO preference_record(workspace, backend, payload) VALUES(?1, ?2, ?3) \
             ON CONFLICT(workspace, backend) DO UPDATE SET payload=excluded.payload",
            params![workspace, provider, encode(&serde_json::json!({"format_version":PREFERENCE_FORMAT_VERSION,"preference":preference}))?],
        )?;
        Ok(())
    }

    /// Acquires durable session ownership while holding its process lock.
    pub fn acquire_session_lease(
        &mut self,
        session_id: &str,
        client_id: &str,
    ) -> Result<HarnessSession> {
        return self.event_session_acquire(session_id, client_id);
    }

    /// Release one session lease only when the requesting client still owns it.
    pub fn release_session_lease(&mut self, session_id: &str, client_id: &str) -> Result<()> {
        return self.event_session_release(session_id, client_id);
    }

    /// Save active session state only while the requesting client owns its lease.
    pub fn save_owned_session(&mut self, session: &HarnessSession, client_id: &str) -> Result<()> {
        self.event_session_save_owned(session, client_id)?;
        return self.publish_admission(&session.id);
    }

    /// Get the failure that ended this session's saved prefix, if a queued save failed.
    pub(crate) fn write_behind_failure(
        &self,
        session_id: &str,
    ) -> Option<writer::WriteBehindFailure> {
        self.connection
            .started_writer()?
            .failure(&writer::WriteScope::Session(session_id.to_owned()))
    }

    /// Confirm the ordered history prefix before a committed exchange enters finalization.
    pub(crate) fn verify_committed_exchange(&self, exchange: &Exchange) -> Result<()> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let committed: bool = {
            exchange.agent_id == HarnessSession::primary_agent_id(&exchange.session_id)
                && self.connection.query_row(
                    "SELECT EXISTS(SELECT 1 FROM exchange WHERE id=?1 AND session_id=?2)",
                    params![exchange.id, exchange.session_id],
                    |row| row.get(0),
                )?
        };
        anyhow::ensure!(
            committed,
            "native completion has no committed exchange owner"
        );
        Ok(())
    }

    /// Report whether this handle is outside any transaction, so another reader may reuse it.
    fn is_idle(&self) -> bool {
        self.connection.unordered().is_autocommit()
    }

    /// Wait for the write-behind work this handle queued.
    pub(super) fn settle_write_behind(&self) {
        self.connection.settle();
    }

    /// Borrow SQLite without waiting for queued work, for the writer thread's own handle.
    fn connection(&self) -> &Connection {
        self.connection.unordered()
    }

    /// Borrow SQLite mutably without waiting for queued work.
    fn connection_mut(&mut self) -> &mut Connection {
        self.connection.unordered_mut()
    }

    /// Resolve queued file selections against their owning workspace.
    pub(crate) fn resolve_steering_attachments(
        &self,
        session_id: &str,
        selections: Vec<crate::attachment::AttachmentSelection>,
    ) -> Result<Vec<crate::attachment::InputAttachment>> {
        let workspace: String = self.connection.query_row(
            "SELECT workspace_path FROM session WHERE id = ?1",
            [session_id],
            |row| row.get(0),
        )?;
        crate::attachment::resolve_selections(Path::new(&workspace), selections)
    }

    /// Check the retained parked owner using its source tail, clock, and last turn.
    pub(crate) fn parked_steering_predecessor_matches(&self, exchange: &Exchange) -> Result<bool> {
        return self.event_parked_steering_predecessor_matches(exchange);
    }

    /// Remove exact queue rows and append their steering to the parked exchange atomically.
    pub(crate) fn transfer_exchange_inputs(
        &mut self,
        exchange: &Exchange,
        transfer: crate::input::SteeringTransfer<'_>,
    ) -> Result<()> {
        use crate::exchange::ExchangeNode;
        use std::collections::HashMap;

        anyhow::ensure!(
            exchange.is_parked(),
            "steering transfer lost its parked exchange"
        );
        {
            return self.transfer_event_exchange_inputs(exchange, transfer);
        }
    }

    /// Commit a child identity, causal delegation, exchange, and task before dispatch.
    pub fn admit_agent_task(
        &mut self,
        agent: &Agent,
        task: &crate::agent::AgentTask,
        parent: &Exchange,
        authorization: Option<&forge_provider_api::ExchangeId>,
    ) -> Result<crate::agent::AgentTask> {
        self.verify_agent_admission(agent, task, parent)?;
        {
            return self.event_admit_agent_task(agent, task, parent, authorization);
        }
    }

    fn verify_agent_admission(
        &self,
        agent: &Agent,
        task: &crate::agent::AgentTask,
        parent: &Exchange,
    ) -> Result<()> {
        anyhow::ensure!(
            agent.session_id == task.session_id && parent.session_id == task.session_id,
            "agent admission crosses session ownership"
        );
        anyhow::ensure!(
            agent.id == task.agent_id && parent.id == task.parent_exchange_id,
            "agent admission has inconsistent causal ownership"
        );
        anyhow::ensure!(
            !agent.is_primary()
                && parent.agent_id
                    == crate::session::HarnessSession::primary_agent_id(&parent.session_id),
            "only the root can delegate child work"
        );
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&parent.session_id) {
            return Err(failure.into());
        }
        Ok(())
    }

    /// Commits one child's durable outcome without exposing a partially completed task.
    pub fn complete_agent_task(
        &mut self,
        agent: &Agent,
        task: &crate::agent::AgentTask,
        exchange: &Exchange,
    ) -> Result<()> {
        self.complete_agent_tasks(agent, &[(task, exchange)])
    }

    /// Commit several terminal outcomes of one child together with its identity.
    ///
    /// A stop that requires authorization also cancels the follow-ups queued behind it; one
    /// transaction keeps a reader from observing the stop while those follow-ups look runnable.
    pub fn complete_agent_tasks(
        &mut self,
        agent: &Agent,
        outcomes: &[(&crate::agent::AgentTask, &Exchange)],
    ) -> Result<()> {
        self.complete_managed_agent_tasks(agent, outcomes, None)
    }

    /// Commit the first managed outcome's addressed edits with the agent and any queued outcomes.
    pub(crate) fn complete_managed_agent_tasks(
        &mut self,
        agent: &Agent,
        outcomes: &[(&crate::agent::AgentTask, &Exchange)],
        settlement: Option<(
            &crate::exchange::CheckpointSettlement<'_>,
            &[crate::exchange::HostFileChangeEdit],
        )>,
    ) -> Result<()> {
        for (task, exchange) in outcomes {
            let owns_exchange = {
                exchange.session_id == agent.id
                    && exchange.agent_id == HarnessSession::primary_agent_id(&agent.id)
            };
            anyhow::ensure!(
                agent.session_id == task.session_id
                    && agent.id == task.agent_id
                    && owns_exchange
                    && exchange.id == task.id,
                "child completion crosses execution ownership"
            );
            anyhow::ensure!(
                task.completed_at_ms.is_some() && exchange.state() == task.state,
                "child completion has inconsistent task and exchange outcomes"
            );
        }
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&agent.session_id) {
            return Err(failure.into());
        }
        {
            anyhow::ensure!(
                settlement.is_none(),
                "managed checkpoint settlement requires the parent exchange event route"
            );
            return self.event_close_managed_tasks(agent, outcomes);
        }
    }

    /// Persist a task outcome without changing its admission identity.
    pub fn save_agent_task(&mut self, task: &crate::agent::AgentTask) -> Result<()> {
        return self.event_acknowledge_agent_result(task);
    }

    /// Restore ordered task outcomes within one visible root session.
    pub fn list_agent_task(&self, session_id: &str) -> Result<Vec<crate::agent::AgentTask>> {
        return self.event_list_agent_tasks(session_id);
    }

    /// Resolve the original child receipt by its unique session operation identity.
    pub(crate) fn find_agent_task_operation(
        &self,
        session_id: &str,
        operation_id: &str,
    ) -> Result<Option<crate::agent::AgentTask>> {
        return self.event_find_agent_task_operation(session_id, operation_id);
    }

    /// Remove one provisional interaction after its provider turn is retracted.
    pub fn delete_exchange(&mut self, interaction_id: &str) -> Result<()> {
        return self.retract_event_exchange(interaction_id);
    }

    /// Load one exchange with its retained tool output.
    pub fn load_exchange(&self, id: &str) -> Result<Option<Exchange>> {
        return self.load_event_exchange(id);
    }

    /// Confirm a known original turn has settled without loading its exchange.
    pub(crate) fn provider_turn_settled(
        &self,
        session_id: &str,
        address: &crate::provider::TurnAddress,
    ) -> Result<bool> {
        return Ok(self
            .event_settled_turn_owner(session_id, address)?
            .is_some());
    }

    /// Load the owner of a provider turn without hydrating unrelated exchange bodies.
    pub(crate) fn load_provider_exchange(
        &self,
        session_id: &str,
        address: &crate::provider::TurnAddress,
    ) -> Result<Option<Exchange>> {
        return self.load_event_provider_exchange(session_id, address);
    }

    /// Load interactions in their admitted user-action order.
    pub fn list_exchange(&self, session_id: &str) -> Result<Vec<Exchange>> {
        return self.list_event_exchanges(session_id);
    }

    /// Load the latest interaction ordinal for one session.
    pub fn next_exchange_ordinal(&self, session_id: &str) -> Result<u64> {
        return self.event_next_exchange_ordinal(session_id);
    }

    /// Commit an approved scope change and its reconciled scheduler together.
    pub fn save_plan_transition(
        &mut self,
        deviation: &crate::plan::PlanDeviation,
        execution: &PlanExecutionRecord,
    ) -> Result<()> {
        return self.event_plan_transition_save(deviation, execution);
    }

    /// Write a plan lifecycle record.
    pub fn save_plan(&mut self, plan: &PlanRecord) -> Result<()> {
        return self.event_plan_save(plan);
    }

    /// Load a plan by stable Harness identifier.
    pub fn load_plan(&self, plan_id: &str) -> Result<Option<PlanRecord>> {
        return self.event_plan_load(plan_id);
    }

    /// Load every plan artifact for one session in creation order.
    pub fn list_plan(&self, session_id: &str) -> Result<Vec<PlanRecord>> {
        return self.event_plan_list(session_id);
    }

    /// Remove one retracted canonical plan record.
    pub fn delete_plan(&mut self, plan_id: &str) -> Result<()> {
        return self.event_plan_delete(plan_id);
    }

    /// Write one immutable plan lifecycle event.
    pub fn save_plan_lifecycle(&mut self, lifecycle: &PlanLifecycleRecord) -> Result<()> {
        return self.event_plan_save_lifecycle(lifecycle);
    }

    /// List the sessions a user resumes or switches to, newest created first.
    ///
    /// Background conversations and the forked sessions that answer plan review questions
    /// are internal, so they never appear beside the conversations they serve.
    pub(crate) fn list_user_session(&self, workspace: Option<&str>) -> Result<Vec<ListedSession>> {
        return self.event_user_session_list(workspace);
    }

    /// Find the current change request if admission has not yet assigned it an exchange.
    pub(crate) fn unanchored_revision_request(
        &self,
        session_id: &str,
        plan_id: &str,
    ) -> Result<Option<String>> {
        return self.event_unanchored_revision(session_id, plan_id);
    }

    /// Load plan lifecycle events in their insertion order.
    pub fn list_plan_lifecycle(&self, session_id: &str) -> Result<Vec<PlanLifecycleRecord>> {
        return self.event_plan_lifecycle(session_id);
    }

    /// Persist a timeline event without changing its admitted owner.
    pub fn save_session_event(&mut self, event: &SessionEventRecord) -> Result<()> {
        anyhow::ensure!(
            event.owner.session_id() == event.session_id,
            "timeline event crosses session ownership"
        );
        if let crate::timeline::SessionEventKind::Compaction { compaction } = &event.detail {
            return self.save_event_session_compaction(event, compaction);
        }
        if matches!(
            event.detail,
            crate::timeline::SessionEventKind::TaskStarted { .. }
                | crate::timeline::SessionEventKind::TaskFinished { .. }
                | crate::timeline::SessionEventKind::TaskAdvancement { .. }
        ) {
            let transaction = self
                .connection
                .transaction_with_behavior(TransactionBehavior::Immediate)?;
            Self::event_task_timeline(&transaction, event)?;
            transaction.commit()?;
            return Ok(());
        }
        anyhow::bail!("timeline event kind has no indexed write path")
    }

    pub(crate) fn load_session_event(
        &self,
        session_id: &str,
        id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        if let Some(event) = self.event_task_timeline_get(session_id, id)? {
            return Ok(Some(event));
        }
        return self.read_event_session_compaction_item(session_id, id);
    }

    /// Load session-level timeline events in their insertion order.
    pub fn list_session_event(&self, session_id: &str) -> Result<Vec<SessionEventRecord>> {
        return self.event_task_timeline_list(session_id);
    }

    /// Read the start time of the latest running session-level compaction.
    pub(crate) fn latest_session_compaction_start(&self, session_id: &str) -> Result<Option<i64>> {
        let owner = crate::provider::ThreadOwner::root(session_id);
        {
            return Ok(self
                .connection
                .query_row(
                    "WITH latest AS (
                     SELECT item_id FROM session_event WHERE session_id = ?1 AND exchange_id IS NULL
                       AND json_extract(details, '$.thread_id') = ?2
                       AND kind IN ('compaction_started', 'compaction_finished')
                     ORDER BY event_id DESC LIMIT 1
                 )
                 SELECT CASE WHEN json_extract(details, '$.state') = 'running' THEN
                          coalesce(json_extract(details, '$.started_at_ms'), occurred_at_ms) END
                 FROM session_event WHERE session_id = ?1 AND item_id = (SELECT item_id FROM latest)
                   AND kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
                 ORDER BY event_id DESC LIMIT 1",
                    params![session_id, owner.thread_id().as_str()],
                    |row| row.get::<_, Option<i64>>(0),
                )
                .optional()?
                .flatten());
        }
    }

    /// Read only the waiting question fields used by an execution snapshot.
    pub(crate) fn latest_exchange_elicitation(
        &self,
        session_id: &str,
    ) -> Result<Option<(String, crate::plan::PlanElicitation)>> {
        return self.event_latest_interaction_elicitation(session_id);
    }

    /// Confirm an approval's exchange belongs to the primary session timeline.
    pub(crate) fn is_root_exchange(&self, session_id: &str, exchange_id: &str) -> Result<bool> {
        return Ok(self.connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM exchange WHERE id = ?1 AND session_id = ?2
                    AND NOT EXISTS (SELECT 1 FROM session_event
                        WHERE exchange_id = ?1 AND kind = 'exchange_retracted'))",
            params![exchange_id, session_id],
            |row| row.get(0),
        )?);
    }

    /// Preserve native identity whenever this session inherited content or a fork boundary.
    pub(crate) fn has_fork_lineage(&self, session_id: &str) -> Result<bool> {
        return self.event_session_has_lineage(session_id);
    }

    /// Write one accepted-plan execution record.
    pub fn save_plan_execution(&mut self, execution: &PlanExecutionRecord) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        Self::event_plan_execution_write(
            &transaction,
            execution,
            crate::provider::retry::now_ms(),
        )?;
        transaction.commit()?;
        return self.publish_admission(&execution.session_id);
    }

    /// Load one accepted-plan execution by stable identifier.
    pub fn load_plan_execution(&self, execution_id: &str) -> Result<Option<PlanExecutionRecord>> {
        return self.event_plan_execution_load(execution_id);
    }

    /// Load every accepted-plan execution for one session.
    pub fn list_plan_execution(&self, session_id: &str) -> Result<Vec<PlanExecutionRecord>> {
        return self.event_plan_execution_list(session_id);
    }

    /// Write one execution-time plan deviation.
    pub fn save_plan_deviation(
        &mut self,
        session_id: &str,
        deviation: &crate::plan::PlanDeviation,
    ) -> Result<()> {
        return self.event_plan_deviation_save(session_id, deviation);
    }

    /// Load every plan deviation for one session in chronological order.
    pub fn list_plan_deviation(&self, session_id: &str) -> Result<Vec<crate::plan::PlanDeviation>> {
        return self.event_plan_deviation_list(session_id);
    }

    /// Write one final accepted-plan audit.
    pub fn save_plan_audit(
        &mut self,
        session_id: &str,
        audit: &crate::plan::PlanAudit,
    ) -> Result<()> {
        return self.event_plan_audit_save(session_id, audit);
    }

    /// Load every plan audit for one session in chronological order.
    pub fn list_plan_audit(&self, session_id: &str) -> Result<Vec<crate::plan::PlanAudit>> {
        return self.event_plan_audit_list(session_id);
    }

    /// Write one chronological terminal plan resolution.
    pub fn save_plan_resolution(
        &mut self,
        resolution: &crate::plan::PlanResolutionRecord,
    ) -> Result<()> {
        return self.event_plan_resolution_save(resolution);
    }

    /// Load every terminal plan resolution for one session in chronological order.
    pub fn list_plan_resolution(
        &self,
        session_id: &str,
    ) -> Result<Vec<crate::plan::PlanResolutionRecord>> {
        return self.event_plan_resolution_list(session_id);
    }

    /// Write one immutable workspace checkpoint record and return its database identity.
    pub fn save_checkpoint(&mut self, checkpoint: &CheckpointRecord) -> Result<String> {
        return self.save_event_checkpoint(checkpoint);
    }

    /// Commit the initial checkpoint and check owner without rewriting exchange history.
    pub(crate) fn save_initial_checkpoint(
        &mut self,
        checkpoint: &CheckpointRecord,
        exchange: &Exchange,
        check_owner: &str,
    ) -> Result<String> {
        anyhow::ensure!(
            checkpoint.session_id == exchange.session_id && !exchange.is_finished(),
            "initial checkpoint has no open exchange owner"
        );

        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        {
            let id = event_store::checkpoint::capture_initial(
                &transaction,
                &self.objects,
                exchange,
                checkpoint,
                check_owner,
            )?;
            transaction.commit()?;
            return Ok(id);
        }
    }

    /// Publish admission after the checkpoint transaction has committed.
    pub(crate) fn publish_checkpoint_exchange(&self, exchange: &Exchange) -> Result<()> {
        return self.refresh_admission_membership(&exchange.session_id);
    }

    /// Load one workspace checkpoint by content digest.
    pub fn load_checkpoint(&self, checkpoint_id: &str) -> Result<Option<CheckpointRecord>> {
        return self.load_event_checkpoint(checkpoint_id);
    }

    /// Resolve the checkpoint identity the active store will save for this capture.
    pub(crate) fn checkpoint_identity(&self, checkpoint: &CheckpointRecord) -> Result<String> {
        return event_store::checkpoint_identity(checkpoint);
    }

    /// Open the exchange's exact checkpoint boundary under its own session and worktree.
    pub(crate) fn load_exchange_checkpoint(
        &self,
        exchange: &Exchange,
        role: ExchangeCheckpointRole,
    ) -> Result<Option<CheckpointRecord>> {
        let Some(id) = (match role {
            ExchangeCheckpointRole::Initial => exchange.checkpoint_before.as_deref(),
            ExchangeCheckpointRole::Closing => exchange.checkpoint_after.as_deref(),
        }) else {
            return Ok(None);
        };
        {
            return self.read_snapshot(|| {
                event_store::checkpoint::load_for_exchange(
                    &self.connection,
                    &self.objects,
                    exchange,
                    role,
                    id,
                )
            });
        }
    }

    /// Record one globally shared prompt and retain only the newest bounded history.
    pub fn record_prompt_history(
        &mut self,
        session_id: &str,
        draft: &crate::attachment::PromptDraft,
        created_at_ms: i64,
    ) -> Result<()> {
        return self.remember_event_prompt(session_id, draft);
    }

    /// Load globally shared prompts from newest to oldest.
    pub fn list_prompt_history(&self) -> Result<Vec<crate::attachment::PromptDraft>> {
        return self.read_snapshot(|| self.list_event_prompts());
    }

    /// Write one concrete child-agent run into its owning Harness session.
    pub fn save_agent_run(&mut self, run: &Agent) -> Result<()> {
        return self.event_save_agent_identity(run);
    }

    /// Load child-agent runs in creation order for one Harness session.
    pub fn list_agent_run(&self, session_id: &str) -> Result<Vec<Agent>> {
        return self.event_list_agents(session_id);
    }

    /// Load exchanges in admission order for one child agent.
    pub fn list_agent_exchange(&self, run_id: &str) -> Result<Vec<Exchange>> {
        return self.read_snapshot(|| {
            let mut query = self.connection.prepare_cached(
                "SELECT id FROM exchange WHERE session_id = ?1
                     AND assigning_exchange_id IS NOT NULL AND retracted_at_ms IS NULL
                     ORDER BY opened_at_ms, id",
            )?;
            let ids = query
                .query_map([run_id], |row| event_store::admission::read_id(row, 0))?
                .collect::<rusqlite::Result<Vec<_>>>()?;
            ids.into_iter()
                .map(|id| {
                    self.load_event_exchange(&id)?
                        .context("managed exchange opening is unavailable")
                })
                .collect()
        });
    }

    fn load_payload<T: DeserializeOwned, P: rusqlite::Params>(
        &self,
        sql: &str,
        params: P,
    ) -> Result<Option<T>> {
        let payload: Option<String> = self
            .connection
            .query_row(sql, params, |row| row.get(0))
            .optional()?;
        payload.map(|value| decode(&value)).transpose()
    }

    fn list_payload<T: DeserializeOwned, P: rusqlite::Params>(
        &self,
        sql: &str,
        params: P,
    ) -> Result<Vec<T>> {
        let mut statement = self.connection.prepare(sql)?;
        let rows = statement.query_map(params, |row| row.get::<_, String>(0))?;
        rows.map(|row| decode(&row?)).collect()
    }
}

impl SessionStore for SqliteStore {
    fn save_session(&mut self, session: &HarnessSession) -> Result<()> {
        self.event_session_save(session)?;
        return self.publish_admission(&session.id);
    }

    fn load_session(&self, session_id: &str) -> Result<Option<HarnessSession>> {
        return self.event_session_load(session_id);
    }

    fn list_session(&self, workspace: Option<&str>) -> Result<Vec<HarnessSession>> {
        return self.event_session_list(workspace);
    }

    fn delete_session(&mut self, session_id: &str) -> Result<()> {
        self.delete_session_with(session_id, || Ok(()))
    }
}

fn encode<T: Serialize>(value: &T) -> Result<String> {
    crate::codec::to_string(value).context("encode Harness storage payload")
}

fn decode<T: DeserializeOwned>(value: &str) -> Result<T> {
    crate::codec::from_str(value).context("decode Harness storage payload")
}

#[cfg(test)]
pub(crate) mod test {
    use super::*;

    /// Set up connection-local witnesses without changing the committed schema.
    pub(crate) fn execute_fixture_sql(store: &SqliteStore, sql: &str) -> rusqlite::Result<()> {
        store.connection().execute_batch(sql)
    }

    /// Open the indexed schema through its ordinary staged storage boundary.
    pub(crate) fn event_history(root: &Path) -> Result<SqliteStore> {
        SqliteStore::open(root)
    }

    /// Resolve managed-child authority for storage fixtures using the root's permissions.
    pub(crate) fn managed_child_selection(
        root: &HarnessSession,
        profile: &str,
    ) -> Result<crate::agent::AgentSelection> {
        Ok(crate::agent::AgentSelection {
            builtin: None,
            forked: false,
            profile: profile.to_owned(),
            instructions: "Inspect the workspace.".into(),
            provider: forge_providers::registry::nonselectable_id()
                .context("fixture provider is available")?,
            model: "mock".into(),
            reasoning_effort: "low".into(),
            context_window: None,
            service_tier: Default::default(),
            access: root.access.clone(),
            approval_mode: root.approval_mode,
        })
    }

    /// Build a normalized fixture address for the requested SQLite row ID.
    pub(crate) fn indexed_turn_address(
        exchange: &Exchange,
        id: &str,
    ) -> crate::provider::TurnAddress {
        let mut address = crate::turn::test_support::address(exchange, id);
        let turn_id = forge_provider_api::TurnId::new(id).expect("fixture turn ID");
        address.scope.turn_id = turn_id.clone();
        address.turn_id = turn_id;
        address
    }

    /// Select the next SQLite turn ID before testing its request or start.
    pub(crate) fn next_indexed_turn_address(
        store: &SqliteStore,
        exchange: &Exchange,
    ) -> Result<crate::provider::TurnAddress> {
        let next: i64 = store.connection.query_row(
            "SELECT coalesce((SELECT seq FROM sqlite_sequence WHERE name = 'turn'), 0) + 1",
            [],
            |row| row.get(0),
        )?;
        Ok(indexed_turn_address(exchange, &next.to_string()))
    }

    /// Seed a dispatched turn in a fixture whose provider runtime uses the active schema.
    pub(crate) fn seed_event_turn_request(
        store: &SqliteStore,
        scope: &crate::provider::InvocationScope,
        now: i64,
    ) -> Result<()> {
        let transaction = store.connection.unchecked_transaction()?;
        event_store::admission::seed_turn_request(&transaction, scope, now)?;
        transaction.commit()?;
        Ok(())
    }

    /// Admit and address a fixture turn using the same row allocator as native dispatch.
    pub(crate) fn allocate_fixture_turn(
        store: &SqliteStore,
        exchange: &Exchange,
        now_ms: i64,
    ) -> Result<crate::provider::TurnAddress> {
        let transaction = store.connection.unchecked_transaction()?;
        let scope = event_store::admission::allocate_fixture_turn(&transaction, exchange, now_ms)?;
        transaction.commit()?;
        Ok(crate::provider::test_support::address(&scope))
    }

    /// Register a real indexed native start for a previously admitted fixture exchange.
    pub(super) fn seed_checkpoint_turn_start(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &crate::provider::TurnAddress,
        now: i64,
    ) -> Result<()> {
        use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

        seed_event_turn_request(store, &address.scope, now)?;
        let start = exchange
            .observe_provider_evidence(
                &address.scope.clone().into(),
                &ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: TurnEvent::Started(TurnStarted::new(now)),
                },
                now,
                Vec::new(),
            )?
            .turn_start
            .context("checkpoint turn did not begin")?;
        assert!(store.save_native_turn_start(exchange, &start)?);
        Ok(())
    }

    /// Reject unsupported contracts before changed fields decode while preserving new-session resume.
    #[test]
    fn session_contract_rejects_old_payload_before_decode_and_resumes_new_history() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let mut store = SqliteStore::open(directory.path())?;

        {
            for version in [state::VERSION - 1, 0] {
                let incompatible = tempfile::tempdir()?;
                let mut old = SqliteStore::open(incompatible.path())?;
                old.save_session(&session("incompatible", "D:/work"))?;
                old.connection.execute(
                    "UPDATE session SET settings='invalid-old-shape' WHERE id='incompatible'",
                    [],
                )?;
                old.connection
                    .pragma_update(None, "user_version", version)?;
                drop(old);

                for rejected in [
                    SqliteStore::open(incompatible.path()),
                    SqliteStore::read_only(incompatible.path()),
                ] {
                    let error = rejected.err().context("accepted incompatible history")?;
                    let message = format!("{error:#}");
                    assert!(
                        message.contains(&format!("schema version {version} is incompatible")),
                        "{message}"
                    );
                }
            }
        }
        let mut current = session("current-contract", "D:/work");
        current.provider_session_id = Some("new-contract-history".into());
        store.save_session(&current)?;
        drop(store);
        let reopened = SqliteStore::open(directory.path())?;
        let resumed = reopened
            .load_session(&current.id)?
            .expect("current session remains resumable");
        assert_eq!(resumed.provider_session_id, current.provider_session_id);
        assert_eq!(reopened.list_session(None)?.len(), 1);

        Ok(())
    }

    /// User session lists hide answer forks, sort by creation, and count available artifacts.
    #[test]
    fn user_session_list_hides_answer_sessions_and_orders_by_creation() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let mut store = SqliteStore::open(directory.path())?;
        let mut older = session("older", "D:/work");
        older.created_at_ms = 10;
        older.updated_at_ms = 90;
        let mut newer = session("newer", "D:/work");
        newer.created_at_ms = 20;
        newer.updated_at_ms = 30;
        let mut answer = session("answer", "D:/work");
        answer.created_at_ms = 40;
        answer.updated_at_ms = 50;
        for session in [&older, &newer, &answer] {
            store.save_session(session)?;
        }

        store.connection.execute_batch(
            "UPDATE session SET session_type = 3, parent_id = 'older' WHERE id = 'answer';
             INSERT INTO fork (session_id, state) VALUES ('answer', 0);",
        )?;

        for (id, session_id, state) in [
            ("accepted", "older", crate::plan::PlanState::Accepted),
            ("review", "older", crate::plan::PlanState::AwaitingReview),
            ("cancelled", "older", crate::plan::PlanState::Cancelled),
            ("rejected", "older", crate::plan::PlanState::Rejected),
            ("draft", "older", crate::plan::PlanState::Generating),
            ("answer-plan", "answer", crate::plan::PlanState::Accepted),
        ] {
            store.connection.execute(
                "INSERT INTO plan (id, session_id, title, state, draft_revision)
                 VALUES (?1, ?2, ?1, ?3, 1)",
                params![id, session_id, event_store::state_code::StateCode(state)],
            )?;
        }
        let listed = store
            .list_user_session(Some("D:/work"))?
            .into_iter()
            .map(|entry| (entry.session.id, entry.artifact_count))
            .collect::<Vec<_>>();
        assert_eq!(listed, [("newer".to_owned(), 0), ("older".to_owned(), 3),]);
        Ok(())
    }

    #[test]
    fn user_session_list_reports_conversation_and_last_activity() -> Result<()> {
        let root = tempfile::tempdir()?;
        {
            let mut store = SqliteStore::open(root.path())?;
            for id in ["empty", "session", "queued", "drained", "inherited"] {
                let mut session = session(id, "D:/work");
                session.created_at_ms = 1;
                session.updated_at_ms = 100;
                store.save_session(&session)?;
            }
            {
                store.connection.execute_batch(
                    "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind, opening_source_event_id)
                        VALUES (1, 'session', 3, 10, 50, 0, 1),
                               (2, 'session', 1, 60, NULL, 0, 2);
                     INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
                        VALUES (1, 2, 'mock', 2, 60, 70);
                     INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms, details)
                        VALUES ('session', 2, 1, 'turn_finished', 70, json_object('outcome', 'interrupted'));
                     UPDATE session SET session_type = 5, parent_id = 'session' WHERE id = 'inherited';
                     INSERT INTO fork (session_id, state, source_turn_id) VALUES ('inherited', 0, 1);
                     INSERT INTO prompt (id, session_id, recall_eligible) VALUES
                        (1, 'queued', 1), (2, 'drained', 1);",
                )?;
            }
            let listed: std::collections::BTreeMap<_, _> = store
                .list_user_session(Some("D:/work"))?
                .into_iter()
                .map(|entry| {
                    (
                        entry.session.id,
                        (entry.has_conversation, entry.last_activity_at_ms),
                    )
                })
                .collect();
            assert_eq!(
                listed,
                std::collections::BTreeMap::from([
                    ("drained".to_owned(), (false, 1)),
                    ("empty".to_owned(), (false, 1)),
                    ("inherited".to_owned(), (true, 1)),
                    ("queued".to_owned(), (false, 1)),
                    ("session".to_owned(), (true, 50)),
                ])
            );
        }
        Ok(())
    }

    /// Open a second, unmanaged connection to a root's history database.
    ///
    /// Tests use it to install a trigger that makes one statement fail, to seed rows a
    /// production path never writes, and to observe committed state from outside the writer.
    /// It is the only raw history connection the test suites open.
    pub(crate) fn raw_connection(root: &Path) -> rusqlite::Result<rusqlite::Connection> {
        rusqlite::Connection::open(state::database(root))
    }

    pub(crate) fn session(id: &str, workspace: &str) -> HarnessSession {
        HarnessSession {
            aside: None,
            git_checkpoints_disabled: false,
            purpose: crate::session::SessionPurpose::Conversation,
            id: id.into(),
            primary_agent_id: HarnessSession::primary_agent_id(id),
            name: id.into(),
            workspace: workspace.into(),
            provider: "fixture-beta".into(),
            provider_session_id: None,
            provider_checkpoint_id: None,
            provider_fork_state: crate::session::ProviderForkState::Ready,
            model: "default".into(),
            model_label: None,
            provider_label: "Fixture Beta".into(),
            resolved_model: None,
            effort: "medium".into(),
            plan_executor: Default::default(),
            plan_compact: false,
            approval_timeout: Default::default(),
            tool_timeout: Default::default(),
            context_window: None,
            service_tier: crate::provider::ServiceTier::Standard,
            access: Default::default(),
            shell: Default::default(),
            approval_mode: crate::session::ApprovalMode::Ask,
            active_task: None,
            created_at_ms: 1,
            updated_at_ms: 1,
            lease_owner: None,
            native_fork: false,
            native_compact: false,
            context_usage: None,
            background: false,
            auto_compaction: Default::default(),
            last_compaction_turn: None,
        }
    }

    #[test]
    fn addressed_initial_checkpoint_preserves_history_and_rolls_back_rejections() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;

        store.save_session(&session("session", "D:/work"))?;
        let mut exchange = running_exchange("1");
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
        let message = crate::turn::test_support::message(&address, "prior", None, "durable text");
        {
            store.save_event_exchange_opening(&exchange)?;
            seed_checkpoint_turn_start(&mut store, &mut exchange, &address, 30)?;
            let crate::provider::HarnessEvent::Native { scope, event, .. } = &message else {
                unreachable!("fixture message is native");
            };
            let observed = exchange
                .observe_provider_evidence(scope, event, 31, Vec::new())?
                .message
                .context("opening message was not accepted")?;
            assert!(store.save_addressed_item_admission(&exchange, Some(&observed), None)?);
        }
        let mut checkpoint = CheckpointRecord {
            id: "initial".into(),
            session_id: exchange.session_id.clone(),
            workspace: "D:/work".into(),
            head: "UNBORN".into(),
            tree: None,
            retained: None,
            file: Vec::new(),
            deleted: Vec::new(),
            checkout: Default::default(),
            excluded: Default::default(),
            created_at_ms: 32,
        };
        let checkpoint_id = { store.checkpoint_identity(&checkpoint)? };
        execute_fixture_sql(&store, {
            "CREATE TEMP TRIGGER freeze_history BEFORE UPDATE ON session_event
             BEGIN SELECT RAISE(ABORT,'initial checkpoint rewrote retained history'); END;
             CREATE TEMP TRIGGER reject_initial_checkpoint BEFORE INSERT ON session_event
             WHEN NEW.kind='checkpoint_captured'
             BEGIN SELECT RAISE(ABORT,'initial checkpoint rejected'); END;"
        })?;
        let error = store
            .save_initial_checkpoint(&checkpoint, &exchange, "check-owner")
            .expect_err("checkpoint insert must fail");
        assert!(format!("{error:#}").contains("initial checkpoint rejected"));
        assert!(store.load_checkpoint(&checkpoint_id)?.is_none());
        let loaded = store
            .load_exchange(&exchange.id)?
            .context("missing exchange")?;
        assert!(loaded.checkpoint_before.is_none());
        assert!(loaded.check_owner.is_none());

        execute_fixture_sql(&store, "DROP TRIGGER reject_initial_checkpoint;")?;
        assert_eq!(
            store.save_initial_checkpoint(&checkpoint, &exchange, "check-owner")?,
            checkpoint_id
        );
        let loaded = store
            .load_exchange(&exchange.id)?
            .context("missing exchange")?;
        assert_eq!(
            loaded.checkpoint_before.as_deref(),
            Some(checkpoint_id.as_str())
        );
        assert_eq!(loaded.check_owner.as_deref(), Some("check-owner"));
        assert_eq!(loaded.turn[0].messages()[0].text(), "durable text");
        assert!(store.load_checkpoint(&checkpoint_id)?.is_some());

        checkpoint.id = "stale-capture".into();
        let stale_id = {
            checkpoint.head = "different snapshot".into();
            store.checkpoint_identity(&checkpoint)?
        };
        let error = store
            .save_initial_checkpoint(&checkpoint, &exchange, "stale-owner")
            .expect_err("stale baseline must fail");
        let expected = { "already captured another Initial checkpoint" };
        assert!(format!("{error:#}").contains(expected), "{error:#}");
        assert!(store.load_checkpoint(&stale_id)?.is_none());
        Ok(())
    }

    /// Create a running exchange owned by the primary agent of session `session`.
    pub(crate) fn running_exchange(id: &str) -> Exchange {
        Exchange {
            finalization_error: None,
            collection: None,
            cancellation_requested: false,
            stop_unrecorded_provider_work: false,
            check_owner: None,
            output_store: None,
            archived_output: Default::default(),
            input_message_id: None,
            provider_retry: None,
            agent_id: "session:agent:primary".into(),
            id: id.into(),
            session_id: "session".into(),
            ordinal: 1,
            prompt: "work".into(),
            opening: crate::exchange::ExchangeOpening::user_text("work".into()),
            opening_access_label: None,
            approval_mode: None,
            phase: crate::exchange::ExchangePhase::Running,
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
            metrics: crate::exchange::ExchangeMetrics::default(),
            comment: Vec::new(),
            checklist: None,
            closed_input_consumption: Vec::new(),

            question: crate::exchange::ExchangeQuestion::None,
            clock: crate::exchange::ExchangeClock::Running {
                elapsed_ms: 20,
                started_at_ms: 30,
            },
        }
    }

    #[test]
    fn recovery_is_atomic_and_preserves_waiting_exchanges() -> Result<()> {
        use crate::exchange::ExchangeState;
        let temporary = tempfile::tempdir().unwrap();
        let mut store = SqliteStore::open(temporary.path()).unwrap();
        store.save_session(&session("session", "D:/work")).unwrap();
        {
            return verify_indexed_recovery_preserves_waiting(&mut store);
        }
    }

    fn verify_indexed_recovery_preserves_waiting(store: &mut SqliteStore) -> Result<()> {
        use crate::exchange::ExchangeState;
        use crate::question::{QuestionContent, QuestionDelivery, QuestionId, QuestionRequirement};

        store.lock_session("session", "replacement")?;
        let mut active = running_exchange("1");
        active.observe_blocker("approval:recovery".into(), true, 70);
        store.save_event_exchange_opening(&active)?;
        let address = crate::storage::test::indexed_turn_address(&active, "1");
        seed_event_turn_request(store, &address.scope, 30)?;
        let mut waiting = running_exchange("2");
        waiting.ordinal = 2;
        waiting.pause(30);
        store.save_event_exchange_opening(&waiting)?;
        let transaction = store.connection.transaction()?;
        event_questions::open(
            &transaction,
            "session",
            &waiting.id,
            &QuestionId::try_from("waiting-question".to_owned())?,
            &event_questions::Opening {
                task_id: None,
                phase: None,
                requirement: QuestionRequirement::Required,
                delivery: QuestionDelivery::Message,
                content: QuestionContent {
                    revision: 1,
                    header: "Scope".into(),
                    question: "Which part?".into(),
                    options: Vec::new(),
                },
            },
            31,
        )?;
        transaction.commit()?;

        let turn_finished_count = |store: &SqliteStore| -> Result<i64> {
            Ok(store.connection.query_row(
                "SELECT count(*) FROM session_event WHERE turn_id = ?1 AND kind = 'turn_finished'",
                [address.scope.turn_id.as_str()],
                |row| row.get(0),
            )?)
        };
        store.connection.execute_batch(
            "CREATE TEMP TRIGGER fail_recovery BEFORE UPDATE ON exchange
             WHEN NEW.id = 1 AND NEW.state = 2
             BEGIN SELECT RAISE(ABORT, 'mock recovery commit failure'); END;",
        )?;
        let error = store.interrupt_detached_execution("session").unwrap_err();
        assert!(format!("{error:#}").contains("mock recovery commit failure"));
        assert_eq!(turn_finished_count(store)?, 0);
        let retained = store
            .load_exchange(&active.id)?
            .context("active exchange was lost")?;
        assert_eq!(retained.state(), ExchangeState::Running);
        assert_eq!(retained.elapsed(90_000), 60);

        store
            .connection
            .execute_batch("DROP TRIGGER fail_recovery")?;
        store.interrupt_detached_execution("session")?;
        let interrupted = store
            .load_exchange(&active.id)?
            .context("recovery lost its exchange")?;
        assert_eq!(interrupted.state(), ExchangeState::Finalizing);
        assert_eq!(interrupted.elapsed(90_000), 60);
        let parked = store
            .load_exchange(&waiting.id)?
            .context("recovery lost the parked exchange")?;
        assert_eq!(parked.state(), ExchangeState::Running);
        assert!(parked.awaiting_input());
        assert_eq!(parked.elapsed(90_000), 20);
        assert_eq!(turn_finished_count(store)?, 1);

        let snapshot = serde_json::to_value(store.list_exchange("session")?)?;
        store.interrupt_detached_execution("session")?;
        assert_eq!(
            serde_json::to_value(store.list_exchange("session")?)?,
            snapshot
        );
        assert_eq!(turn_finished_count(store)?, 1);
        Ok(())
    }

    /// No provider survives recovery, so every detached branch settles waiting steering, and a
    /// late acknowledgement of a retained finalizing exchange cannot wait again.
    #[test]
    fn recovery_settles_steering_awaiting_consumption() {
        use crate::exchange::{ExchangeOutcome, ExchangeState, InputConsumption, InputIntent};
        let temporary = tempfile::tempdir().unwrap();
        let mut store = SqliteStore::open(temporary.path()).unwrap();
        store.save_session(&session("session", "D:/work")).unwrap();
        // Indexed recovery is covered by indexed_recovery_settles_steering_before_finalization.
        {
            return;
        }
    }

    /// A primary exchange that captured its baseline stays finalizing through recovery, so the
    /// next owner captures its closing checkpoint. An exchange without a baseline has nothing
    /// to compare, and no finalizer settles a child exchange, so both finish at once.
    #[test]
    fn recovery_defers_a_baselined_exchange_to_finalization() {
        use crate::exchange::{ExchangeOutcome, ExchangeState};
        use crate::turn::{TurnOutcome, TurnState};
        let temporary = tempfile::tempdir().unwrap();
        let mut store = SqliteStore::open(temporary.path()).unwrap();
        {
            verify_indexed_checkpoint_recovery(&mut store).unwrap();
            return;
        }
    }

    fn verify_indexed_checkpoint_recovery(store: &mut SqliteStore) -> Result<()> {
        use crate::exchange::{ExchangeOutcome, ExchangeState};
        use crate::turn::{TurnOutcome, TurnState};

        store.save_session(&session("session", "D:/work"))?;
        store.lock_session("session", "replacement")?;
        let mut exchange = running_exchange("1");
        store.save_event_exchange_opening(&exchange)?;
        let baseline = CheckpointRecord {
            id: "baseline".into(),
            session_id: exchange.session_id.clone(),
            workspace: "D:/work".into(),
            head: "UNBORN".into(),
            tree: None,
            retained: None,
            file: Vec::new(),
            deleted: Vec::new(),
            checkout: Default::default(),
            excluded: Default::default(),
            created_at_ms: 24,
        };
        let baseline_id =
            store.save_initial_checkpoint(&baseline, &exchange, "checkpoint-recovery")?;
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
        seed_checkpoint_turn_start(store, &mut exchange, &address, 30)?;
        store.recover_event_work("session", 90_000)?;
        let recovered = store
            .load_exchange(&exchange.id)?
            .context("missing recovered exchange")?;
        assert_eq!(recovered.state(), ExchangeState::Finalizing);
        assert_eq!(
            recovered.finalization_outcome(),
            Some(ExchangeOutcome::Interrupted)
        );
        assert_eq!(recovered.completed_at_ms(), None);
        assert_eq!(recovered.execution_started_at_ms(), None);
        assert_eq!(recovered.elapsed(90_000), 20);
        assert_eq!(
            recovered.checkpoint_before.as_deref(),
            Some(baseline_id.as_str())
        );
        assert!(recovered.checkpoint_after.is_none());
        assert_eq!(
            recovered.turn[0].state(),
            TurnState::Finished {
                outcome: TurnOutcome::Interrupted
            }
        );
        let snapshot = serde_json::to_value(recovered)?;
        store.recover_event_work("session", 180_000)?;
        assert_eq!(
            serde_json::to_value(
                store
                    .load_exchange(&exchange.id)?
                    .context("lost recovered exchange")?
            )?,
            snapshot,
        );
        Ok(())
    }
}
