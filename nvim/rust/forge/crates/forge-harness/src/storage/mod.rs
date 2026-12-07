use crate::provider::ScopeOwner;
pub(crate) mod admission;
mod agent_message;
mod agent_policy;
mod archive;
pub(crate) mod configuration;
mod continuation;
mod current;
pub mod database;
mod event_store;
pub use event_store::IndexedFileChanges;
pub(crate) use event_store::InheritedForkCheckpoint;
pub(crate) use event_store::TerminalExchangeDecision;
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
pub(crate) use history_message::decode as decode_exchange_history;
pub(crate) use history_usage::SettledUsage;
pub(crate) mod inspection;
pub(crate) mod layout;
pub(crate) mod lifecycle;
pub(crate) mod model_jumplist;
pub(crate) mod model_pin;
pub mod objects;
mod observed_agent;
pub(crate) use observed_agent::{
    ObservedAgentCommit, ObservedAgentContent, ObservedHostHistoryEdit, ObservedUserMessage,
    ObservedUserSource,
};
mod ownership;
pub(crate) mod preferences;
mod question;
mod reader;
pub(crate) use ownership::DescendantUnsettled;
pub(crate) use reader::HistoryReader;
mod recovery;
pub(crate) use recovery::{DetachedSettlement, interrupt_detached_exchange};
mod schema;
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

const SESSION_FORMAT_VERSION: u32 = state::VERSION;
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

/// Stores one session with the exact durable format that produced it.
#[derive(Deserialize, Serialize)]
struct SessionEnvelope<Session> {
    format_version: u32,
    session: Session,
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
    late_tool_output: std::cell::RefCell<
        std::collections::HashMap<crate::turn::ToolAddress, tool_output::SettledToolStream>,
    >,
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
        state::version_directory(&self.data_root, self.connection.version())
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

    /// Open the event schema using the same ownership and metadata entry points as the current store.
    pub(super) fn open_event_history(data_root: &Path) -> Result<Self> {
        let schema = event_store::HISTORY_SCHEMA;
        let connection =
            database::HistoryConnection::open_attaching(data_root, schema, preferences::attach)?;
        Self::from_history(data_root, connection)
    }

    fn from_history(data_root: &Path, connection: database::HistoryConnection) -> Result<Self> {
        let history_version = connection.version();
        Ok(Self {
            connection: writer::OrderedConnection::new(connection),
            admission: admission::registry(&state::version_directory(data_root, history_version))?,
            current_exchange: Default::default(),
            session_lock: Default::default(),
            late_tool_output: Default::default(),
            data_root: data_root.to_owned(),
            objects: objects::ObjectStore::open_version(data_root, history_version)?,
        })
    }

    /// Select event-backed adapters for the validated schema carried by this store.
    pub(crate) fn uses_event_history(&self) -> bool {
        self.connection.version() == event_store::HISTORY_SCHEMA.version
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
        if self.uses_event_history() {
            return self.event_session_acquire(session_id, client_id);
        }
        let owner = self.prepare_session_owner(session_id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        anyhow::ensure!(
            !transaction.query_row(
                "SELECT EXISTS(SELECT 1 FROM session_deletion WHERE session_id=?1)",
                [session_id],
                |row| row.get::<_, bool>(0)
            )?,
            "Harness session deletion is pending; resume cleanup before opening the session"
        );
        let payload: String = transaction
            .query_row(
                "SELECT payload FROM session_record WHERE id=?1",
                [session_id],
                |row| row.get(0),
            )
            .with_context(|| format!("load Harness session lease {session_id}"))?;
        let mut session = decode_current_session(&payload)?
            .with_context(|| format!("Harness session {session_id} uses an outdated format"))?;
        validate_session_task_artifacts(&transaction, &session)?;
        session.lease_owner = None;
        session.acquire_lease(client_id)?;
        transaction.execute(
            "UPDATE session_record SET payload=?2 WHERE id=?1",
            params![session_id, encode_session(&session)?],
        )?;
        transaction.commit()?;
        if let Some(owner) = owner {
            self.session_lock
                .insert(session_id.to_owned(), std::sync::Arc::new(owner));
        }
        Ok(session)
    }

    /// Release one session lease only when the requesting client still owns it.
    pub fn release_session_lease(&mut self, session_id: &str, client_id: &str) -> Result<()> {
        if self.uses_event_history() {
            return self.event_session_release(session_id, client_id);
        }
        let Some(owner) = self.session_lock.get(session_id) else {
            return Ok(());
        };
        anyhow::ensure!(
            owner.client_id == client_id,
            "Harness session lease ownership changed"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let payload: String = transaction
            .query_row(
                "SELECT payload FROM session_record WHERE id=?1",
                [session_id],
                |row| row.get(0),
            )
            .with_context(|| format!("load Harness session lease {session_id}"))?;
        let mut session = decode_current_session(&payload)?.context("session format changed")?;
        anyhow::ensure!(
            session.lease_owner.as_deref() == Some(client_id),
            "Harness session lease ownership changed"
        );
        session.lease_owner = None;
        transaction.execute(
            "UPDATE session_record SET payload=?2 WHERE id=?1",
            params![session_id, encode_session(&session)?],
        )?;
        transaction.commit()?;
        self.session_lock.remove(session_id);
        Ok(())
    }

    /// Save active session state only while the requesting client owns its lease.
    pub fn save_owned_session(&mut self, session: &HarnessSession, client_id: &str) -> Result<()> {
        if self.uses_event_history() {
            self.event_session_save_owned(session, client_id)?;
            return self.publish_admission(&session.id);
        }
        self.session_owner(&session.id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)
            .context("begin session ownership write")?;
        Self::ensure_no_configuration_intent(&transaction, &session.id)?;
        let payload: Option<String> = transaction
            .query_row(
                "SELECT payload FROM session_record WHERE id=?1",
                [&session.id],
                |row| row.get::<_, String>(0),
            )
            .optional()?;
        let owner = match payload {
            Some(payload) => {
                decode_current_session(&payload)?.and_then(|stored| stored.lease_owner)
            }
            None => None,
        };
        anyhow::ensure!(
            owner.as_deref() == Some(client_id),
            "Harness session lease ownership changed"
        );
        transaction.execute(
            "UPDATE session_record SET workspace=?2, updated_at_ms=?3, payload=json_set(?4,'$.session.name',json_extract(payload,'$.session.name'),'$.session.active_task',json_extract(payload,'$.session.active_task'),'$.session.lease_owner',?5) WHERE id=?1",
            params![
                session.id,
                session.workspace,
                session.updated_at_ms,
                encode_session(session)?,
                client_id,
            ],
        )?;
        transaction.commit()?;
        self.publish_admission(&session.id)
    }

    /// Persist an exchange and admit its delegated child requests atomically.
    pub fn save_exchange(&mut self, interaction: &Exchange) -> Result<()> {
        self.commit_exchange_history(interaction)?;
        self.publish_admission_exchange(
            &interaction.session_id,
            &interaction.id,
            Some(interaction.awaiting_input() && interaction.elicitation().is_some()),
        )
    }

    /// Commit the owned history before the caller publishes the dependent admission state.
    pub(crate) fn commit_exchange_history(&mut self, interaction: &Exchange) -> Result<()> {
        self.commit_exchange_and_review(interaction, None)
    }

    /// Commit an exchange and, on revision admission, bind the review decision to its opening.
    fn commit_exchange_and_review(
        &mut self,
        interaction: &Exchange,
        decision: Option<&str>,
    ) -> Result<()> {
        self.retire_late_tool_streams(&interaction.id);
        // A queued save that failed ended this session's saved prefix; a later direct save
        // must not paper over the content that was shown and lost.
        if let Some(failure) = self.write_behind_failure(&interaction.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)
            .context("begin exchange write")?;
        Self::write_exchange(&transaction, interaction).context("write exchange")?;
        if let Some(decision) = decision {
            let written = transaction.execute(
                "UPDATE plan_lifecycle_record SET payload=json_set(payload,'$.anchor',json(?3))
                 WHERE id=?1 AND session_id=?2 AND json_extract(payload,'$.anchor') IS NULL",
                params![
                    decision,
                    interaction.session_id,
                    encode(&crate::plan::ExchangeAnchor::capture(interaction))?,
                ],
            )?;
            anyhow::ensure!(
                written == 1,
                "revision request no longer awaits an exchange"
            );
        }
        transaction.commit().context("commit exchange write")
    }

    /// Publish revision admission only after the new exchange and its opening event both exist.
    pub(crate) fn save_revision_exchange(
        &mut self,
        interaction: &Exchange,
        decision: &str,
    ) -> Result<()> {
        if self.uses_event_history() {
            return self.save_event_exchange_admission(interaction, Some(decision));
        }
        self.commit_exchange_and_review(interaction, Some(decision))?;
        self.publish_admission_exchange(&interaction.session_id, &interaction.id, Some(false))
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
        let committed: bool = if self.uses_event_history() {
            exchange.agent_id == HarnessSession::primary_agent_id(&exchange.session_id)
                && self.connection.query_row(
                    "SELECT EXISTS(SELECT 1 FROM exchange WHERE id=?1 AND session_id=?2)",
                    params![exchange.id, exchange.session_id],
                    |row| row.get(0),
                )?
        } else {
            self.connection.query_row(
                "SELECT EXISTS(SELECT 1 FROM exchange_record WHERE id=?1 AND session_id=?2 AND agent_id=?3)",
                params![exchange.id, exchange.session_id, exchange.agent_id],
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

    /// Resolve queued file selections in this store's retained attachment directory.
    pub(crate) fn resolve_steering_attachments(
        &self,
        selections: Vec<crate::attachment::AttachmentSelection>,
    ) -> Result<Vec<crate::attachment::InputAttachment>> {
        crate::attachment::resolve_selections_in(
            &self.data_root,
            self.connection.version(),
            selections,
        )
    }

    /// Get the state version that owns attachment metadata and retained objects.
    pub(crate) fn attachment_state_version(&self) -> u32 {
        self.connection.version()
    }

    /// Check the retained parked owner using its source tail, clock, and last turn.
    pub(crate) fn parked_steering_predecessor_matches(&self, exchange: &Exchange) -> Result<bool> {
        if self.uses_event_history() {
            return self.event_parked_steering_predecessor_matches(exchange);
        }
        Self::matches_parked_steering_predecessor(
            self.connection(),
            exchange,
            exchange.source_node_count(),
        )
    }

    fn matches_parked_steering_predecessor(
        connection: &Connection,
        exchange: &Exchange,
        source_start: usize,
    ) -> Result<bool> {
        let predecessor = source_start
            .checked_sub(1)
            .and_then(|position| exchange.source_node(position))
            .map(crate::exchange::ExchangeNode::id);
        let previous_turn = exchange.turn.last().map(crate::turn::Turn::id);
        let clock =
            tool_output::encode_clock_with_cancellation(exchange, exchange.cancellation_requested)?;
        Ok(connection.query_row(
            "SELECT EXISTS(
                SELECT 1 FROM exchange_record AS exchange
                JOIN exchange_source_order AS source ON source.exchange_id=exchange.id
                JOIN exchange_tool_timing AS timing ON timing.exchange_id=exchange.id
                WHERE exchange.id=?1 AND exchange.session_id=?2 AND exchange.agent_id=?3
                  AND exchange.ordinal=?4 AND json_extract(exchange.payload,'$.state')='running'
                  AND timing.clock=?5 AND source.last_node IS ?6
                  AND ?7 IS (SELECT turn_id FROM exchange_turn_header WHERE exchange_id=exchange.id
                              ORDER BY ordinal DESC LIMIT 1)
                  AND NOT EXISTS(SELECT 1 FROM exchange_turn_address WHERE exchange_id=exchange.id AND settled=0)
            )",
            params![
                exchange.id, exchange.session_id, exchange.agent_id, i64::try_from(exchange.ordinal)?,
                clock, predecessor, previous_turn,
            ],
            |row| row.get(0),
        )?)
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
        if self.uses_event_history() {
            return self.transfer_event_exchange_inputs(exchange, transfer);
        }
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let source_end = exchange.source_node_count();
        anyhow::ensure!(
            transfer.source_start <= source_end,
            "invalid steering source boundary"
        );
        let mut predecessor = transfer
            .source_start
            .checked_sub(1)
            .and_then(|position| exchange.source_node(position))
            .map(ExchangeNode::id);
        let selected = serde_json::to_string(transfer.removed)?;
        let revision = i64::try_from(transfer.revision)?;
        let control_revision = i64::try_from(transfer.control_revision)?;
        let next_revision = revision
            .checked_add(1)
            .context("stored input revision exhausted")?;
        let next_control = control_revision
            .checked_add(1)
            .context("stored input control revision exhausted")?;
        let transaction = self
            .connection_mut()
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let parked = Self::matches_parked_steering_predecessor(
            &transaction,
            exchange,
            transfer.source_start,
        )?;
        anyhow::ensure!(
            parked,
            "steering transfer disagrees with the durable exchange predecessor"
        );

        let changed = transaction.execute(
            "WITH selected AS MATERIALIZED (
                SELECT json_extract(value,'$[0]') AS ordinal, json_extract(value,'$[1]') AS message
                FROM json_each(?8)
             )
             UPDATE input_session
             SET payload=json_set(payload,
                 '$.revision',?5,'$.control_revision',?6,'$.control_operation_id',?7,
                 '$.messages',json(CASE WHEN ?8='[]' THEN json_extract(payload,'$.messages') ELSE (
                     SELECT json_group_array(json(message)) FROM (
                         SELECT queued.value AS message FROM json_each(input_session.payload,'$.messages') AS queued
                         WHERE NOT EXISTS(SELECT 1 FROM selected WHERE selected.ordinal=queued.key)
                         ORDER BY CAST(queued.key AS INTEGER)
                     )
                 ) END))
             WHERE session_id=?1 AND json_extract(payload,'$.revision')=?2
               AND json_extract(payload,'$.control_revision')=?3
               AND json_extract(payload,'$.control_operation_id') IS ?4
               AND json_extract(payload,'$.suspended')=0
               AND json_type(payload,'$.messages')='array'
               AND json_array_length(payload,'$.messages')=?9
               AND NOT EXISTS(
                   SELECT 1 FROM selected
                   WHERE json_extract(payload,'$.messages[' || ordinal || ']') IS NOT message
               )",
            params![
                exchange.session_id, revision, control_revision, transfer.previous_control,
                next_revision, next_control, transfer.operation_id, selected,
                i64::try_from(transfer.message_count)?,
            ],
        )?;
        anyhow::ensure!(changed == 1, "steering queue changed before transfer");
        let mut retained: HashMap<_, _> = transfer
            .removed
            .iter()
            .map(|(_, message)| (message.id.as_str(), message.text.as_str()))
            .collect();
        anyhow::ensure!(
            retained.len() == transfer.removed.len(),
            "duplicate steering transfer identity"
        );
        for position in transfer.source_start..source_end {
            let Some(node @ ExchangeNode::ExchangeInput { prompt }) =
                exchange.source_node(position)
            else {
                anyhow::bail!("steering transfer staged unrelated source content");
            };
            anyhow::ensure!(
                retained.remove(node.id()) == Some(prompt.text.as_str()),
                "staged steering disagrees with its queue owner"
            );
            history_order::append_exchange_source(&transaction, exchange, node, predecessor)?;
            predecessor = Some(node.id());
        }
        for (id, text) in retained {
            let exists: bool = transaction.query_row(
                "SELECT EXISTS(SELECT 1 FROM exchange_source_node WHERE exchange_id=?1 AND node_id=?2
                     AND kind='source' AND json_extract(payload,'$.kind')='exchange_input'
                     AND json_extract(payload,'$.prompt.id')=?2 AND json_extract(payload,'$.prompt.text')=?3)",
                params![exchange.id, id, text],
                |row| row.get(0),
            )?;
            anyhow::ensure!(
                exists,
                "selected steering has no matching durable exchange row"
            );
        }
        transaction.commit()?;
        Ok(())
    }

    fn write_exchange(transaction: &Connection, interaction: &Exchange) -> Result<()> {
        let belongs: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM agent_run_record WHERE id=?1 AND session_id=?2)",
            params![interaction.agent_id, interaction.session_id],
            |row| row.get(0),
        )?;
        anyhow::ensure!(belongs, "exchange agent does not belong to its session");
        let written = transaction.execute(
            "INSERT INTO exchange_record(id, session_id, agent_id, ordinal, payload) VALUES(?1, ?2, ?3, ?4, ?5)\
             ON CONFLICT(id) DO UPDATE SET ordinal=excluded.ordinal, payload=excluded.payload \
             WHERE exchange_record.session_id=excluded.session_id AND exchange_record.agent_id IS excluded.agent_id",
            params![interaction.id, interaction.session_id, interaction.agent_id, interaction.ordinal as i64, question::preserve_answers(transaction, "exchange_record", &interaction.id, tool_output::encode(interaction)?)?],
        )?;
        anyhow::ensure!(
            written == 1,
            "an exchange cannot change its owning session or agent"
        );
        tool_output::synchronize(transaction, interaction)?;
        history_message::synchronize(transaction, interaction)?;
        for node in &interaction.node_list {
            let crate::exchange::ExchangeNode::AgentReference { agent } = node else {
                continue;
            };
            Self::write_delegated_exchange(transaction, interaction, agent)?;
        }
        Ok(())
    }

    fn write_delegated_exchange(
        connection: &Connection,
        parent: &Exchange,
        delegation: &crate::agent::Delegation,
    ) -> Result<()> {
        let existing: Option<(String, String)> = connection
            .query_row(
                "SELECT session_id, agent_id FROM exchange_record WHERE id=?1",
                [&delegation.child_exchange_id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?;
        if let Some((session_id, agent_id)) = existing {
            anyhow::ensure!(
                session_id == parent.session_id && agent_id == delegation.child_agent_id,
                "delegation cannot change its child exchange owner"
            );
            return Ok(());
        }
        let belongs: bool = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM agent_run_record WHERE id=?1 AND session_id=?2)",
            params![delegation.child_agent_id, parent.session_id],
            |row| row.get(0),
        )?;
        anyhow::ensure!(belongs, "delegated agent does not belong to its session");
        let ordinal: i64 = connection.query_row(
            "SELECT COALESCE(MAX(ordinal),0)+1 FROM exchange_record WHERE agent_id=?1",
            [&delegation.child_agent_id],
            |row| row.get(0),
        )?;
        let mut child =
            Exchange::delegated(&parent.session_id, delegation, u64::try_from(ordinal)?);
        child.approval_mode = parent.approval_mode;
        connection.execute(
            "INSERT INTO exchange_record(id, session_id, agent_id, ordinal, payload) VALUES(?1,?2,?3,?4,?5)",
            params![child.id, child.session_id, child.agent_id, ordinal, tool_output::encode(&child)?],
        )?;
        tool_output::synchronize(connection, &child)?;
        history_message::synchronize(connection, &child)
    }

    /// Commit a child identity, causal delegation, exchange, and task before dispatch.
    pub fn admit_agent_task(
        &mut self,
        agent: &Agent,
        task: &crate::agent::AgentTask,
        parent: &Exchange,
        authorization: Option<&forge_provider_api::ExchangeId>,
    ) -> Result<()> {
        self.verify_agent_admission(agent, task, parent)?;
        if self.uses_event_history() {
            return self.event_admit_agent_task(agent, task, parent, authorization);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        agent_policy::admit(&transaction, agent, task, authorization)?;
        let conflict: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM agent_run_record WHERE session_id=?1 AND id!=?2 AND json_extract(payload,'$.task_name')=?3)",
            params![agent.session_id, agent.id, agent.task_name], |row| row.get(0))?;
        anyhow::ensure!(
            !conflict,
            "task name is already admitted in this session: {}",
            agent.task_name
        );
        let written = transaction.execute(
            "INSERT INTO agent_run_record(id,session_id,payload) VALUES(?1,?2,?3) ON CONFLICT(id) DO UPDATE SET payload=excluded.payload WHERE agent_run_record.session_id=excluded.session_id",
            params![agent.id, agent.session_id, agent_message::encode_header(agent)?])?;
        anyhow::ensure!(written == 1, "agent cannot change its owning session");
        if let Some(delegation) = history_order::append_delegation(&transaction, parent, task)? {
            Self::write_delegated_exchange(&transaction, parent, delegation)?;
        } else {
            anyhow::ensure!(parent.node_list.iter().any(|node| matches!(node,
                crate::exchange::ExchangeNode::AgentReference { agent: delegation }
                    if delegation.child_agent_id == agent.id && delegation.child_exchange_id == task.id)),
                "agent task has no matching parent delegation");
            Self::write_exchange(&transaction, parent)?;
        }
        Self::write_agent_task(&transaction, task)?;
        transaction.commit()?;
        self.publish_admission_exchange(
            &parent.session_id,
            &parent.id,
            Some(parent.awaiting_input() && parent.elicitation().is_some()),
        )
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
        let uses_event_history = self.uses_event_history();
        for (task, exchange) in outcomes {
            let owns_exchange = if uses_event_history {
                exchange.session_id == agent.id
                    && exchange.agent_id == HarnessSession::primary_agent_id(&agent.id)
            } else {
                exchange.session_id == task.session_id && exchange.agent_id == task.agent_id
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
        if uses_event_history {
            anyhow::ensure!(
                settlement.is_none(),
                "managed checkpoint settlement requires the parent exchange event route"
            );
            return self.event_close_managed_tasks(agent, outcomes);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        for (index, (task, exchange)) in outcomes.iter().enumerate() {
            if let Some((settlement, file_changes)) = settlement.filter(|_| index == 0) {
                history_checkpoint::write_managed_exchange_settlement(
                    &transaction,
                    exchange,
                    settlement,
                )?;
                history_host_effect::write_completion_file_changes(
                    &transaction,
                    exchange,
                    file_changes,
                )?;
            } else {
                Self::write_exchange(&transaction, exchange)?;
            }
            Self::write_agent_task(&transaction, task)?;
            if exchange.turn.is_empty() {
                agent_message::return_attachment(&transaction, &agent.id, &task.id)?;
            }
        }
        let written = transaction.execute(
            "UPDATE agent_run_record SET payload=?1 WHERE id=?2 AND session_id=?3",
            params![
                agent_message::encode_header(agent)?,
                agent.id,
                agent.session_id
            ],
        )?;
        anyhow::ensure!(written == 1, "child completion has no admitted identity");
        transaction.commit()?;
        for (_, exchange) in outcomes {
            self.publish_admission_exchange(
                &exchange.session_id,
                &exchange.id,
                Some(exchange.awaiting_input() && exchange.elicitation().is_some()),
            )?;
        }
        Ok(())
    }

    fn write_agent_task(
        connection: &rusqlite::Connection,
        task: &crate::agent::AgentTask,
    ) -> Result<()> {
        let belongs: bool = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM exchange_record WHERE id=?1 AND session_id=?2 AND agent_id=?3)",
            params![task.id, task.session_id, task.agent_id], |row| row.get(0))?;
        anyhow::ensure!(
            belongs,
            "task exchange does not belong to its agent and session"
        );
        let written = connection.execute(
            "INSERT INTO agent_task_record(id,session_id,agent_id,operation_id,ordinal,payload) VALUES(?1,?2,?3,?4,?5,?6) ON CONFLICT(id) DO UPDATE SET payload=excluded.payload WHERE agent_task_record.session_id=excluded.session_id AND agent_task_record.agent_id=excluded.agent_id AND agent_task_record.operation_id=excluded.operation_id AND agent_task_record.ordinal=excluded.ordinal",
            params![task.id, task.session_id, task.agent_id, task.operation_id, task.ordinal as i64, encode(task)?])?;
        anyhow::ensure!(
            written == 1,
            "task cannot change its execution ownership or admission identity"
        );
        Ok(())
    }

    /// Persist a task outcome without changing its admission identity.
    pub fn save_agent_task(&mut self, task: &crate::agent::AgentTask) -> Result<()> {
        if self.uses_event_history() {
            return self.event_acknowledge_agent_result(task);
        }
        Self::write_agent_task(&self.connection, task)
    }

    /// Restore ordered task outcomes within one visible root session.
    pub fn list_agent_task(&self, session_id: &str) -> Result<Vec<crate::agent::AgentTask>> {
        if self.uses_event_history() {
            return self.event_list_agent_tasks(session_id);
        }
        self.list_payload(
            "SELECT payload FROM agent_task_record WHERE session_id=?1 ORDER BY rowid",
            [session_id],
        )
    }

    /// Resolve the original child receipt by its unique session operation identity.
    pub(crate) fn find_agent_task_operation(
        &self,
        session_id: &str,
        operation_id: &str,
    ) -> Result<Option<crate::agent::AgentTask>> {
        if self.uses_event_history() {
            return self.event_find_agent_task_operation(session_id, operation_id);
        }
        let payload: Option<String> = self
            .connection
            .query_row(
                "SELECT payload FROM agent_task_record WHERE session_id=?1 AND operation_id=?2",
                params![session_id, operation_id],
                |row| row.get(0),
            )
            .optional()?;
        payload.as_deref().map(decode).transpose()
    }

    /// Remove one provisional interaction after its provider turn is retracted.
    pub fn delete_exchange(&mut self, interaction_id: &str) -> Result<()> {
        self.retire_late_tool_streams(interaction_id);
        if self.uses_event_history() {
            return self.retract_event_exchange(interaction_id);
        }
        let session_id: Option<String> = self
            .connection
            .query_row(
                "SELECT session_id FROM exchange_record WHERE id=?1",
                [interaction_id],
                |row| row.get(0),
            )
            .optional()?;
        self.connection
            .execute("DELETE FROM exchange_record WHERE id=?1", [interaction_id])?;
        if let Some(session_id) = session_id {
            self.publish_admission_exchange(&session_id, interaction_id, None)?;
        }
        Ok(())
    }

    /// Load one exchange with its retained tool output.
    pub fn load_exchange(&self, id: &str) -> Result<Option<Exchange>> {
        if self.uses_event_history() {
            return self.load_event_exchange(id);
        }
        Ok(self
            .list_exchange_payload("SELECT payload FROM exchange_record WHERE id=?1", [id])?
            .pop())
    }

    /// Confirm a known original turn has settled without loading its exchange.
    pub(crate) fn provider_turn_settled(
        &self,
        session_id: &str,
        address: &crate::provider::TurnAddress,
    ) -> Result<bool> {
        if self.uses_event_history() {
            return Ok(self
                .event_settled_turn_owner(session_id, address)?
                .is_some());
        }
        Ok(self
            .connection
            .query_row(
                "SELECT settled FROM exchange_turn_address
             WHERE session_id=?1 AND native_thread=?2 AND native_turn=?3 AND invocation_exchange=?4
               AND agent_id=?5 AND invocation_thread=?6 AND invocation_turn=?7",
                params![
                    session_id,
                    address.thread_id.as_str(),
                    address.turn_id.as_str(),
                    address.scope.exchange_id.as_str(),
                    address.scope.owner().agent_id().as_str(),
                    address.scope.thread_id.as_str(),
                    address.scope.turn_id.as_str()
                ],
                |row| row.get(0),
            )
            .optional()?
            .unwrap_or(false))
    }

    /// Load the owner of a provider turn without hydrating unrelated exchange bodies.
    pub(crate) fn load_provider_exchange(
        &self,
        session_id: &str,
        address: &crate::provider::TurnAddress,
    ) -> Result<Option<Exchange>> {
        if self.uses_event_history() {
            return self.load_event_provider_exchange(session_id, address);
        }
        Ok(self
            .list_exchange_payload(
                "SELECT exchange_record.payload FROM exchange_turn_address AS owner
                 JOIN exchange_record ON exchange_record.id=owner.exchange_id
                 WHERE owner.session_id=?1 AND owner.native_thread=?2 AND owner.native_turn=?3
                   AND owner.invocation_exchange=?4 AND owner.agent_id=?5
                   AND owner.invocation_thread=?6 AND owner.invocation_turn=?7",
                params![
                    session_id,
                    address.thread_id.as_str(),
                    address.turn_id.as_str(),
                    address.scope.exchange_id.as_str(),
                    address.scope.owner().agent_id().as_str(),
                    address.scope.thread_id.as_str(),
                    address.scope.turn_id.as_str()
                ],
            )?
            .pop())
    }

    /// Load interactions in their admitted user-action order.
    pub fn list_exchange(&self, session_id: &str) -> Result<Vec<Exchange>> {
        if self.uses_event_history() {
            return self.list_event_exchanges(session_id);
        }
        self.list_exchange_payload(
            "SELECT payload FROM exchange_record WHERE session_id=?1 AND agent_id=?2 ORDER BY ordinal",
            params![session_id, HarnessSession::primary_agent_id(session_id)],
        )
    }

    /// Load the latest interaction ordinal for one session.
    pub fn next_exchange_ordinal(&self, session_id: &str) -> Result<u64> {
        if self.uses_event_history() {
            return self.event_next_exchange_ordinal(session_id);
        }
        let ordinal: Option<i64> = self.connection.query_row(
            "SELECT MAX(ordinal) FROM exchange_record WHERE session_id=?1 AND agent_id=?2",
            params![session_id, HarnessSession::primary_agent_id(session_id)],
            |row| row.get(0),
        )?;
        Ok(ordinal.unwrap_or(0) as u64 + 1)
    }

    /// Commit an approved scope change and its reconciled scheduler together.
    pub fn save_plan_transition(
        &mut self,
        deviation: &crate::plan::PlanDeviation,
        execution: &PlanExecutionRecord,
    ) -> Result<()> {
        if self.uses_event_history() {
            return self.event_plan_transition_save(deviation, execution);
        }
        let mut deviation_payload = serde_json::to_value(deviation)?;
        let mut execution_payload = serde_json::to_value(execution)?;
        for payload in [&mut deviation_payload, &mut execution_payload] {
            payload["schema_version"] = serde_json::json!(crate::plan::PLAN_SCHEMA_VERSION);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        for (table, id, payload) in [
            ("plan_deviation_record", &deviation.id, deviation_payload),
            ("plan_execution_record", &execution.id, execution_payload),
        ] {
            transaction.execute(&format!("INSERT INTO {table}(id, session_id, payload) VALUES(?1,?2,?3) ON CONFLICT(id) DO UPDATE SET payload=excluded.payload"),
                params![id, execution.session_id, encode(&payload)?])?;
        }

        transaction.commit()?;
        self.publish_admission(&execution.session_id)
    }

    fn save_plan_payload<T: Serialize>(
        &mut self,
        table: &str,
        id: &str,
        session_id: &str,
        value: &T,
    ) -> Result<()> {
        let mut payload = serde_json::to_value(value)?;
        payload["schema_version"] = serde_json::json!(crate::plan::PLAN_SCHEMA_VERSION);
        self.save_scoped_payload(table, id, session_id, &payload)
    }

    /// Write a plan lifecycle record.
    pub fn save_plan(&mut self, plan: &PlanRecord) -> Result<()> {
        if self.uses_event_history() {
            return self.event_plan_save(plan);
        }
        // Acquire the file gate before opening SQLite's write transaction.
        let artifacts =
            crate::plan::PlanFileStore::new(&self.data_root, std::path::PathBuf::new()).unwrap();
        let owns_artifacts = artifacts.claim_plan_artifacts(plan)?;
        let committed = (|| -> Result<()> {
            let transaction = self
                .connection
                .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
            let mut payload = serde_json::to_value(plan)?;
            payload["schema_version"] = serde_json::json!(crate::plan::PLAN_SCHEMA_VERSION);
            let payload = question::preserve_answers(
                &transaction,
                "plan_record",
                &plan.id,
                encode(&payload)?,
            )?;
            let written = transaction.execute(
                "INSERT INTO plan_record(id,session_id,payload) VALUES(?1,?2,?3) ON CONFLICT(id) DO UPDATE SET payload=excluded.payload WHERE plan_record.session_id=excluded.session_id",
                params![plan.id, plan.session_id, payload],
            )?;
            anyhow::ensure!(written == 1, "plan cannot change its owning session");
            transaction.commit()?;
            Ok(())
        })();
        // Reconcile only after the transaction has released its database lock.
        if owns_artifacts && let Some(persisted) = self.load_plan(&plan.id)? {
            artifacts.reconcile_plan_artifacts(&persisted)?;
        }
        committed?;
        self.publish_admission(&plan.session_id)
    }

    /// Load a plan by stable Harness identifier.
    pub fn load_plan(&self, plan_id: &str) -> Result<Option<PlanRecord>> {
        if self.uses_event_history() {
            return self.event_plan_load(plan_id);
        }
        if let Some(plan) = self.active_plan_view(plan_id)? {
            return Ok(Some(plan));
        }
        self.load_payload("SELECT payload FROM plan_record WHERE id=?1 AND json_extract(payload, '$.schema_version')=?2", params![plan_id, crate::plan::PLAN_SCHEMA_VERSION])
    }

    /// Load every plan artifact for one session in creation order.
    pub fn list_plan(&self, session_id: &str) -> Result<Vec<PlanRecord>> {
        if self.uses_event_history() {
            return self.event_plan_list(session_id);
        }
        self.list_payload(
            "SELECT payload FROM plan_record WHERE session_id=?1 AND json_extract(payload, '$.schema_version')=?2 ORDER BY rowid",
            params![session_id, crate::plan::PLAN_SCHEMA_VERSION],
        )
    }

    /// Remove one retracted canonical plan record.
    pub fn delete_plan(&mut self, plan_id: &str) -> Result<()> {
        if self.uses_event_history() {
            return self.event_plan_delete(plan_id);
        }
        let session_id: Option<String> = self
            .connection
            .query_row(
                "SELECT session_id FROM plan_record WHERE id=?1",
                [plan_id],
                |row| row.get(0),
            )
            .optional()?;
        self.connection
            .execute("DELETE FROM plan_record WHERE id=?1", [plan_id])?;
        if let Some(session_id) = session_id {
            self.publish_admission(&session_id)?;
        }
        Ok(())
    }

    /// Write one immutable plan lifecycle event.
    pub fn save_plan_lifecycle(&mut self, lifecycle: &PlanLifecycleRecord) -> Result<()> {
        if self.uses_event_history() {
            return self.event_plan_save_lifecycle(lifecycle);
        }
        self.save_plan_payload(
            "plan_lifecycle_record",
            &lifecycle.id,
            &lifecycle.session_id,
            lifecycle,
        )
    }

    /// List the sessions a user resumes or switches to, newest created first.
    ///
    /// Background conversations and the forked sessions that answer plan review questions
    /// are internal, so they never appear beside the conversations they serve.
    pub(crate) fn list_user_session(&self, workspace: Option<&str>) -> Result<Vec<ListedSession>> {
        if self.uses_event_history() {
            return self.event_user_session_list(workspace);
        }
        let mut sessions = self.list_session(workspace)?;
        sessions.retain(|session| {
            session.background.is_none()
                && session.purpose == crate::session::SessionPurpose::Conversation
        });
        sessions.sort_by_key(|session| std::cmp::Reverse(session.created_at_ms));
        let pins = preferences::SessionListPreference::Pinned.load(&self.data_root)?;
        let archives = preferences::SessionListPreference::Archived.load(&self.data_root)?;
        let mut query = self.connection.prepare(
            "SELECT session_id, COUNT(*) FROM plan_record
             WHERE json_extract(payload, '$.schema_version') = ?1
               AND json_extract(payload, '$.working_path') <> ''
               AND json_extract(payload, '$.state') NOT IN ('cancelled', 'rejected')
             GROUP BY session_id",
        )?;
        let counts = query
            .query_map([crate::plan::PLAN_SCHEMA_VERSION], |row| {
                Ok((row.get::<_, String>(0)?, row.get::<_, i64>(1)?))
            })?
            .collect::<rusqlite::Result<std::collections::HashMap<_, _>>>()?;
        let mut conversation_query = self.connection.prepare_cached(
            "SELECT CASE WHEN EXISTS(SELECT 1 FROM exchange_record WHERE session_id = ?1 AND agent_id = ?2)
                OR EXISTS(SELECT 1 FROM fork_history_record WHERE session_id = ?1)
                THEN 1 ELSE EXISTS(SELECT 1 FROM input_session WHERE session_id = ?1
                    AND json_array_length(payload, '$.messages') > 0) END,
                (SELECT json_extract(payload, '$.completed_at_ms') FROM exchange_record
                 WHERE session_id = ?1 AND agent_id = ?2
                   AND json_extract(payload, '$.completed_at_ms') IS NOT NULL
                 ORDER BY ordinal DESC LIMIT 1)",
        )?;
        sessions
            .into_iter()
            .map(|session| {
                let (has_conversation, last_exchange_closed_at_ms): (bool, Option<i64>) =
                    conversation_query
                        .query_row(params![session.id, session.primary_agent_id], |row| {
                            Ok((row.get(0)?, row.get(1)?))
                        })?;
                Ok(ListedSession {
                    last_activity_at_ms: last_exchange_closed_at_ms
                        .unwrap_or(session.created_at_ms),
                    artifact_count: counts.get(&session.id).copied().unwrap_or(0),
                    has_conversation,
                    pinned: pins.contains(&session.id),
                    archived: archives.contains(&session.id),
                    session,
                })
            })
            .collect()
    }

    /// Find the current change request if admission has not yet assigned it an exchange.
    pub(crate) fn unanchored_revision_request(
        &self,
        session_id: &str,
        plan_id: &str,
    ) -> Result<Option<String>> {
        if self.uses_event_history() {
            return self.event_unanchored_revision(session_id, plan_id);
        }
        Ok(self.connection.query_row(
            "SELECT event.id FROM plan_lifecycle_record event JOIN plan_record plan
             ON plan.session_id=event.session_id AND plan.id=json_extract(event.payload,'$.plan_id')
             WHERE plan.session_id=?1 AND plan.id=?2 AND json_extract(event.payload,'$.kind')='changes_requested'
               AND json_extract(event.payload,'$.user_revision')=json_extract(plan.payload,'$.user_revision')
               AND json_extract(event.payload,'$.anchor') IS NULL
             ORDER BY event.rowid DESC LIMIT 1",
            params![session_id, plan_id],
            |row| row.get(0),
        ).optional()?)
    }

    /// Load plan lifecycle events in their insertion order.
    pub fn list_plan_lifecycle(&self, session_id: &str) -> Result<Vec<PlanLifecycleRecord>> {
        if self.uses_event_history() {
            return self.event_plan_lifecycle(session_id);
        }
        self.list_payload(
            "SELECT payload FROM plan_lifecycle_record WHERE session_id=?1 AND json_extract(payload, '$.schema_version')=?2 ORDER BY rowid",
            params![session_id, crate::plan::PLAN_SCHEMA_VERSION],
        )
    }

    /// Persist a timeline event without changing its admitted owner.
    pub fn save_session_event(&mut self, event: &SessionEventRecord) -> Result<()> {
        anyhow::ensure!(
            event.owner.session_id() == event.session_id,
            "timeline event crosses session ownership"
        );
        if self.uses_event_history()
            && let crate::timeline::SessionEventKind::Compaction { compaction } = &event.detail
        {
            return self.save_event_session_compaction(event, compaction);
        }
        if self.uses_event_history()
            && matches!(
                event.detail,
                crate::timeline::SessionEventKind::TaskStarted { .. }
                    | crate::timeline::SessionEventKind::TaskFinished { .. }
                    | crate::timeline::SessionEventKind::TaskAdvancement { .. }
            )
        {
            let transaction = self
                .connection
                .transaction_with_behavior(TransactionBehavior::Immediate)?;
            Self::event_task_timeline(&transaction, event)?;
            transaction.commit()?;
            return Ok(());
        }
        anyhow::ensure!(
            !self.uses_event_history(),
            "timeline event kind has no indexed write path"
        );
        let transaction = rusqlite::Transaction::new_unchecked(
            &self.connection,
            rusqlite::TransactionBehavior::Immediate,
        )?;
        self.validate_timeline_owner(&event.owner)?;
        let existing: Option<String> = transaction
            .query_row(
                "SELECT payload FROM session_event_record WHERE id=?1",
                [&event.id],
                |row| row.get(0),
            )
            .optional()?;
        if let Some(existing) = existing {
            let existing: SessionEventRecord = decode(&existing)?;
            anyhow::ensure!(
                existing.session_id == event.session_id && existing.owner == event.owner,
                "timeline event ownership cannot change"
            );
        }
        Self::write_session_event(&transaction, event)?;
        transaction.commit()?;
        Ok(())
    }

    fn write_session_event(connection: &Connection, event: &SessionEventRecord) -> Result<()> {
        connection.execute(
            "INSERT INTO session_event_record(id,session_id,payload) VALUES(?1,?2,?3) ON CONFLICT(id) DO UPDATE SET payload=excluded.payload",
            params![event.id, event.session_id, encode(event)?],
        )?;
        Ok(())
    }

    pub(crate) fn load_session_event(
        &self,
        session_id: &str,
        id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        if self.uses_event_history() {
            if let Some(event) = self.event_task_timeline_get(session_id, id)? {
                return Ok(Some(event));
            }
            return self.read_event_session_compaction_item(session_id, id);
        }
        let event: Option<SessionEventRecord> =
            self.load_payload("SELECT payload FROM session_event_record WHERE id=?1", [id])?;
        if let Some(event) = &event {
            anyhow::ensure!(
                event.session_id == session_id,
                "timeline event belongs to another session"
            );
        }
        Ok(event)
    }

    /// Load session-level timeline events in their insertion order.
    pub fn list_session_event(&self, session_id: &str) -> Result<Vec<SessionEventRecord>> {
        if self.uses_event_history() {
            return self.event_task_timeline_list(session_id);
        }
        self.list_payload(
            "SELECT payload FROM session_event_record WHERE session_id=?1 ORDER BY rowid",
            [session_id],
        )
    }

    /// Read the start time of the latest running session-level compaction.
    pub(crate) fn latest_session_compaction_start(&self, session_id: &str) -> Result<Option<i64>> {
        let owner = crate::provider::ThreadOwner::root(session_id);
        if self.uses_event_history() {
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
        Ok(self.connection.query_row(
            "SELECT coalesce(json_extract(payload,'$.compaction.started_at_ms'),json_extract(payload,'$.created_at_ms'))
             FROM session_event_record WHERE session_id=?1 AND json_extract(payload,'$.kind')='compaction'
               AND json_extract(payload,'$.compaction.state')='running'
               AND json_extract(payload,'$.compaction.thread_id')=?2
             ORDER BY rowid DESC LIMIT 1",
            params![session_id, owner.thread_id().as_str()],
            |row| row.get(0),
        ).optional()?)
    }

    /// Read only the waiting question fields used by an execution snapshot.
    pub(crate) fn latest_exchange_elicitation(
        &self,
        session_id: &str,
    ) -> Result<Option<(String, crate::plan::PlanElicitation)>> {
        if self.uses_event_history() {
            return self.event_latest_interaction_elicitation(session_id);
        }
        let question: Option<(String, String)> = self
            .connection
            .query_row(
                "SELECT id,json_extract(payload,'$.elicitation') FROM exchange_record
             WHERE session_id=?1 AND agent_id=?2
               AND json_extract(payload,'$.awaiting_input')=1
               AND json_type(payload,'$.elicitation')='object'
             ORDER BY ordinal DESC LIMIT 1",
                params![session_id, HarnessSession::primary_agent_id(session_id)],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?;
        question
            .map(|(id, payload)| Ok((id, decode(&payload)?)))
            .transpose()
    }

    /// Confirm an approval's exchange belongs to the primary session timeline.
    pub(crate) fn is_root_exchange(&self, session_id: &str, exchange_id: &str) -> Result<bool> {
        if self.uses_event_history() {
            return Ok(self.connection.query_row(
                "SELECT EXISTS(SELECT 1 FROM exchange WHERE id = ?1 AND session_id = ?2
                    AND NOT EXISTS (SELECT 1 FROM session_event
                        WHERE exchange_id = ?1 AND kind = 'exchange_retracted'))",
                params![exchange_id, session_id],
                |row| row.get(0),
            )?);
        }
        Ok(self.connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM exchange_record WHERE id=?1 AND session_id=?2 AND agent_id=?3)",
            params![exchange_id, session_id, HarnessSession::primary_agent_id(session_id)],
            |row| row.get(0),
        )?)
    }

    /// Preserve native identity whenever this session inherited content or a fork boundary.
    pub(crate) fn has_fork_lineage(&self, session_id: &str) -> Result<bool> {
        if self.uses_event_history() {
            return self.event_session_has_lineage(session_id);
        }
        Ok(self.connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM fork_history_record WHERE session_id=?1)
                OR EXISTS(SELECT 1 FROM session_event_record, json_tree(session_event_record.payload) AS entry
                    WHERE session_id=?1 AND entry.key='kind' AND entry.value='forked')",
            [session_id], |row| row.get(0),
        )?)
    }

    /// Prepend the immutable fork snapshot without exposing it to child execution queries.
    pub(crate) fn with_fork_history(
        &self,
        session_id: &str,
        timeline: Vec<crate::timeline::TimelineEntry>,
        plan_file: &crate::plan::PlanFileStore,
    ) -> Result<Vec<crate::timeline::TimelineEntry>> {
        let mut history: Vec<crate::timeline::TimelineEntry> = self.list_payload(
            "SELECT payload FROM fork_history_record WHERE session_id=?1 ORDER BY ordinal",
            [session_id],
        )?;
        for entry in &mut history {
            archive::attach(entry, &self.data_root);
            entry.restore_reports(plan_file);
        }
        history.extend(timeline);
        Ok(history)
    }

    /// Commit the child's inherited timeline and lineage event together.
    pub(crate) fn save_fork_history(
        &mut self,
        session: &HarnessSession,
        history: &[crate::timeline::TimelineEntry],
        event: &SessionEventRecord,
    ) -> Result<()> {
        anyhow::ensure!(
            event.session_id == session.id
                && event.owner == crate::timeline::TimelineOwner::session(&session.id),
            "fork history event must belong to its destination session"
        );
        let payload = history
            .iter()
            .map(|entry| {
                let mut value = crate::codec::to_value(entry)?;
                archive::encode(&mut value, &self.objects)?;
                encode(&value)
            })
            .collect::<Result<Vec<_>>>()?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let primary = Agent::primary(&session.id, session.created_at_ms);
        anyhow::ensure!(
            session.primary_agent_id == primary.id,
            "session primary agent identity does not belong to this session"
        );
        transaction.execute(
            "INSERT INTO session_record(id, workspace, updated_at_ms, payload) VALUES(?1, ?2, ?3, ?4)",
            params![session.id, session.workspace, session.updated_at_ms, encode_session(session)?],
        )?;
        transaction.execute(
            "INSERT INTO agent_run_record(id, session_id, payload) VALUES(?1, ?2, ?3)",
            params![
                primary.id,
                primary.session_id,
                agent_message::encode_header(&primary)?
            ],
        )?;
        for (ordinal, entry) in payload.iter().enumerate() {
            transaction.execute(
                "INSERT INTO fork_history_record(session_id, ordinal, payload) VALUES(?1, ?2, ?3)",
                params![session.id, ordinal as i64, entry],
            )?;
        }
        transaction.execute(
            "INSERT INTO session_event_record(id, session_id, payload) VALUES(?1, ?2, ?3)",
            params![event.id, event.session_id, encode(event)?],
        )?;
        transaction.commit()?;
        Ok(())
    }

    /// Remove one provisional lifecycle event after its owning provider turn fails.
    pub fn delete_plan_lifecycle(&mut self, lifecycle_id: &str) -> Result<()> {
        self.connection.execute(
            "DELETE FROM plan_lifecycle_record WHERE id=?1",
            [lifecycle_id],
        )?;
        Ok(())
    }

    /// Write one accepted-plan execution record.
    pub fn save_plan_execution(&mut self, execution: &PlanExecutionRecord) -> Result<()> {
        if self.uses_event_history() {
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
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let mut payload = serde_json::to_value(execution)?;
        payload["schema_version"] = serde_json::json!(crate::plan::PLAN_SCHEMA_VERSION);
        let written = transaction.execute("INSERT INTO plan_execution_record(id,session_id,payload) VALUES(?1,?2,?3) ON CONFLICT(id) DO UPDATE SET payload=excluded.payload WHERE plan_execution_record.session_id=excluded.session_id", params![execution.id,execution.session_id,encode(&payload)?])?;
        anyhow::ensure!(written == 1, "execution cannot change its owning session");

        transaction.commit()?;
        self.publish_admission(&execution.session_id)
    }

    /// Remove a provisional execution owned by the selected session.
    pub(crate) fn delete_plan_execution(&mut self, session: &str, execution: &str) -> Result<()> {
        self.connection.execute(
            "DELETE FROM plan_execution_record WHERE session_id=?1 AND id=?2",
            params![session, execution],
        )?;
        self.publish_admission(session)
    }

    /// Load one accepted-plan execution by stable identifier.
    pub fn load_plan_execution(&self, execution_id: &str) -> Result<Option<PlanExecutionRecord>> {
        if self.uses_event_history() {
            return self.event_plan_execution_load(execution_id);
        }
        if let Some(execution) = self.active_execution_view(execution_id)? {
            return Ok(Some(execution));
        }
        self.load_payload(
            "SELECT payload FROM plan_execution_record WHERE id=?1 AND json_extract(payload, '$.schema_version')=?2",
            params![execution_id, crate::plan::PLAN_SCHEMA_VERSION],
        )
    }

    /// Load every accepted-plan execution for one session.
    pub fn list_plan_execution(&self, session_id: &str) -> Result<Vec<PlanExecutionRecord>> {
        if self.uses_event_history() {
            return self.event_plan_execution_list(session_id);
        }
        self.list_payload(
            "SELECT payload FROM plan_execution_record WHERE session_id=?1 AND json_extract(payload, '$.schema_version')=?2 ORDER BY rowid",
            params![session_id, crate::plan::PLAN_SCHEMA_VERSION],
        )
    }

    /// Write one execution-time plan deviation.
    pub fn save_plan_deviation(
        &mut self,
        session_id: &str,
        deviation: &crate::plan::PlanDeviation,
    ) -> Result<()> {
        if self.uses_event_history() {
            return self.event_plan_deviation_save(session_id, deviation);
        }
        self.save_plan_payload(
            "plan_deviation_record",
            &deviation.id,
            session_id,
            deviation,
        )
    }

    /// Load every plan deviation for one session in chronological order.
    pub fn list_plan_deviation(&self, session_id: &str) -> Result<Vec<crate::plan::PlanDeviation>> {
        if self.uses_event_history() {
            return self.event_plan_deviation_list(session_id);
        }
        self.list_payload(
            "SELECT payload FROM plan_deviation_record WHERE session_id=?1 AND json_extract(payload, '$.schema_version')=?2 ORDER BY rowid",
            params![session_id, crate::plan::PLAN_SCHEMA_VERSION],
        )
    }

    /// Write one final accepted-plan audit.
    pub fn save_plan_audit(
        &mut self,
        session_id: &str,
        audit: &crate::plan::PlanAudit,
    ) -> Result<()> {
        if self.uses_event_history() {
            return self.event_plan_audit_save(session_id, audit);
        }
        self.save_plan_payload("plan_audit_record", &audit.id, session_id, audit)
    }

    /// Load every plan audit for one session in chronological order.
    pub fn list_plan_audit(&self, session_id: &str) -> Result<Vec<crate::plan::PlanAudit>> {
        if self.uses_event_history() {
            return self.event_plan_audit_list(session_id);
        }
        self.list_payload(
            "SELECT payload FROM plan_audit_record WHERE session_id=?1 AND json_extract(payload, '$.schema_version')=?2 ORDER BY rowid",
            params![session_id, crate::plan::PLAN_SCHEMA_VERSION],
        )
    }

    /// Write one chronological terminal plan resolution.
    pub fn save_plan_resolution(
        &mut self,
        resolution: &crate::plan::PlanResolutionRecord,
    ) -> Result<()> {
        if self.uses_event_history() {
            return self.event_plan_resolution_save(resolution);
        }
        self.save_plan_payload(
            "plan_resolution_record",
            &resolution.id,
            &resolution.session_id,
            resolution,
        )
    }

    /// Load every terminal plan resolution for one session in chronological order.
    pub fn list_plan_resolution(
        &self,
        session_id: &str,
    ) -> Result<Vec<crate::plan::PlanResolutionRecord>> {
        if self.uses_event_history() {
            return self.event_plan_resolution_list(session_id);
        }
        self.list_payload(
            "SELECT payload FROM plan_resolution_record WHERE session_id=?1 AND json_extract(payload, '$.schema_version')=?2 ORDER BY rowid",
            params![session_id, crate::plan::PLAN_SCHEMA_VERSION],
        )
    }

    /// Write one immutable workspace checkpoint record and return its database identity.
    pub fn save_checkpoint(&mut self, checkpoint: &CheckpointRecord) -> Result<String> {
        if self.uses_event_history() {
            return self.save_event_checkpoint(checkpoint);
        }
        self.save_scoped_payload(
            "checkpoint_record",
            &checkpoint.id,
            &checkpoint.session_id,
            checkpoint,
        )?;
        Ok(checkpoint.id.clone())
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
        let uses_event_history = self.uses_event_history();
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if uses_event_history {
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
        let updated = transaction.execute(
            "UPDATE exchange_record SET payload=json_set(payload,'$.checkpoint_before',?8,'$.check_owner',?9)
             WHERE id=?1 AND session_id=?2 AND agent_id=?3 AND ordinal=?4
               AND json_extract(payload,'$.state')=json_extract(?5,'$')
               AND json_extract(payload,'$.checkpoint_before') IS ?6
               AND json_extract(payload,'$.check_owner') IS ?7
               AND json_extract(payload,'$.checkpoint_after') IS NULL",
            params![
                exchange.id,
                exchange.session_id,
                exchange.agent_id,
                i64::try_from(exchange.ordinal)?,
                encode(&exchange.state())?,
                exchange.checkpoint_before,
                exchange.check_owner,
                checkpoint.id,
                check_owner,
            ],
        )?;
        anyhow::ensure!(
            updated == 1,
            "initial checkpoint lost its exchange predecessor"
        );
        Self::write_owned_checkpoint(&transaction, checkpoint)?;
        transaction.commit()?;
        Ok(checkpoint.id.clone())
    }

    /// Publish a checkpoint and its owning exchange as one durable transition.
    pub(crate) fn save_checkpoint_exchange(
        &mut self,
        checkpoint: &CheckpointRecord,
        exchange: &Exchange,
    ) -> Result<()> {
        self.retire_late_tool_streams(&exchange.id);
        anyhow::ensure!(
            checkpoint.session_id == exchange.session_id,
            "checkpoint and exchange belong to different sessions"
        );
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let belongs: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM agent_run_record WHERE id=?1 AND session_id=?2)",
            params![exchange.agent_id, exchange.session_id],
            |row| row.get(0),
        )?;
        anyhow::ensure!(belongs, "exchange agent does not belong to its session");
        Self::write_owned_checkpoint(&transaction, checkpoint)?;
        let written = transaction.execute(
            "INSERT INTO exchange_record(id, session_id, agent_id, ordinal, payload) VALUES(?1, ?2, ?3, ?4, ?5)\
             ON CONFLICT(id) DO UPDATE SET ordinal=excluded.ordinal, payload=excluded.payload \
             WHERE exchange_record.session_id=excluded.session_id AND exchange_record.agent_id IS excluded.agent_id",
            params![exchange.id, exchange.session_id, exchange.agent_id, exchange.ordinal as i64, tool_output::encode(exchange)?],
        )?;
        anyhow::ensure!(
            written == 1,
            "an exchange cannot change its owning session or agent"
        );
        tool_output::synchronize(&transaction, exchange)?;
        history_message::synchronize(&transaction, exchange)?;
        transaction.commit()?;
        Ok(())
    }

    /// Publish admission after the checkpoint transaction has committed.
    pub(crate) fn publish_checkpoint_exchange(&self, exchange: &Exchange) -> Result<()> {
        if self.uses_event_history() {
            return self.refresh_admission_membership(&exchange.session_id);
        }
        self.publish_admission_exchange(
            &exchange.session_id,
            &exchange.id,
            Some(exchange.awaiting_input() && exchange.elicitation().is_some()),
        )
    }

    fn write_owned_checkpoint(
        connection: &Connection,
        checkpoint: &CheckpointRecord,
    ) -> Result<()> {
        let written = connection.execute(
            "INSERT INTO checkpoint_record(id, session_id, payload) VALUES(?1, ?2, ?3)
             ON CONFLICT(id) DO UPDATE SET payload=excluded.payload
             WHERE checkpoint_record.session_id=excluded.session_id",
            params![checkpoint.id, checkpoint.session_id, encode(checkpoint)?],
        )?;
        anyhow::ensure!(written == 1, "checkpoint cannot change its owning session");
        Ok(())
    }

    /// Load one workspace checkpoint by content digest.
    pub fn load_checkpoint(&self, checkpoint_id: &str) -> Result<Option<CheckpointRecord>> {
        if self.uses_event_history() {
            return self.load_event_checkpoint(checkpoint_id);
        }
        self.load_payload(
            "SELECT payload FROM checkpoint_record WHERE id=?1",
            [checkpoint_id],
        )
    }

    /// Resolve the checkpoint identity the active store will save for this capture.
    pub(crate) fn checkpoint_identity(&self, checkpoint: &CheckpointRecord) -> Result<String> {
        if self.uses_event_history() {
            return event_store::checkpoint_identity(checkpoint);
        }
        Ok(checkpoint.id.clone())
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
        if self.uses_event_history() {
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
        self.load_checkpoint(id)
    }

    /// Record one globally shared prompt and retain only the newest bounded history.
    pub fn record_prompt_history(
        &mut self,
        session_id: &str,
        draft: &crate::attachment::PromptDraft,
        created_at_ms: i64,
    ) -> Result<()> {
        if self.uses_event_history() {
            return self.remember_event_prompt(session_id, draft);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        transaction.execute(
            "INSERT INTO prompt_history_record(text, created_at_ms) VALUES(?1, ?2)",
            params![draft.text, created_at_ms],
        )?;
        transaction.execute(
            "INSERT INTO prompt_attachment_record(history_id,payload) VALUES(?1,?2)",
            params![
                transaction.last_insert_rowid(),
                serde_json::to_string(&draft.attachments)?
            ],
        )?;
        transaction.commit()?;
        Ok(())
    }

    /// Load globally shared prompts from newest to oldest.
    pub fn list_prompt_history(&self) -> Result<Vec<crate::attachment::PromptDraft>> {
        if self.uses_event_history() {
            return self.read_snapshot(|| self.list_event_prompts());
        }
        let mut statement = self
            .connection
            .prepare("SELECT h.text, COALESCE(a.payload, '[]') FROM prompt_history_record h LEFT JOIN prompt_attachment_record a ON a.history_id=h.id ORDER BY h.id DESC")?;
        let row_list = statement.query_map([], |row| {
            Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?))
        })?;
        row_list
            .map(|row| {
                let (text, attachments) = row?;
                Ok(crate::attachment::PromptDraft {
                    text,
                    attachments: serde_json::from_str(&attachments)?,
                })
            })
            .collect()
    }

    /// Write one concrete child-agent run into its owning Harness session.
    pub fn save_agent_run(&mut self, run: &Agent) -> Result<()> {
        if self.uses_event_history() {
            return self.event_save_agent_identity(run);
        }
        let written = self.connection.execute(
            "INSERT INTO agent_run_record(id,session_id,payload) VALUES(?1,?2,?3)
             ON CONFLICT(id) DO UPDATE SET payload=excluded.payload
             WHERE agent_run_record.session_id=excluded.session_id",
            params![run.id, run.session_id, agent_message::encode_header(run)?],
        )?;
        anyhow::ensure!(written == 1, "agent cannot change its owning session");
        Ok(())
    }

    /// Load child-agent runs in creation order for one Harness session.
    pub fn list_agent_run(&self, session_id: &str) -> Result<Vec<Agent>> {
        if self.uses_event_history() {
            return self.event_list_agents(session_id);
        }
        let mut statement = self.connection.prepare(
            "SELECT id,payload FROM agent_run_record WHERE session_id=?1 ORDER BY rowid",
        )?;
        statement
            .query_map([session_id], |row| {
                Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?))
            })?
            .map(|row| {
                let (id, payload) = row?;
                let mut agent: Agent = decode(&payload)?;
                anyhow::ensure!(
                    agent.id == id && agent.session_id == session_id,
                    "stored child identity changes its persisted owner"
                );
                agent_policy::validate(&self.connection, &agent)?;
                agent.inbox = agent_message::load(&self.connection, &agent.id)?;
                Ok(agent)
            })
            .collect()
    }

    /// Load exchanges in admission order for one child agent.
    pub fn list_agent_exchange(&self, run_id: &str) -> Result<Vec<Exchange>> {
        if self.uses_event_history() {
            return self.read_snapshot(|| {
                let mut query = self.connection.prepare_cached(
                    "SELECT exchange_id FROM session_event AS opened WHERE session_id = ?1
                     AND kind = 'exchange_opened'
                     AND NOT EXISTS (SELECT 1 FROM session_event AS retracted
                         WHERE retracted.exchange_id = opened.exchange_id AND retracted.kind = 'exchange_retracted')
                     ORDER BY event_id",
                )?;
                let ids = query.query_map([run_id], |row| row.get::<_, String>(0))?
                    .collect::<rusqlite::Result<Vec<_>>>()?;
                ids.into_iter().map(|id| {
                    self.load_event_exchange(&id)?.context("managed exchange opening is unavailable")
                }).collect()
            });
        }
        self.list_exchange_payload(
            "SELECT payload FROM exchange_record WHERE agent_id=?1 ORDER BY ordinal",
            [run_id],
        )
    }

    fn save_scoped_payload<T: Serialize>(
        &mut self,
        table: &str,
        id: &str,
        session_id: &str,
        value: &T,
    ) -> Result<()> {
        let sql = format!(
            "INSERT INTO {table}(id, session_id, payload) VALUES(?1, ?2, ?3) \
             ON CONFLICT(id) DO UPDATE SET session_id=excluded.session_id, payload=excluded.payload"
        );
        self.connection
            .execute(&sql, params![id, session_id, encode(value)?])?;
        if matches!(
            table,
            "task_record" | "plan_record" | "plan_execution_record"
        ) {
            self.publish_admission(session_id)?;
        }
        Ok(())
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

    fn list_current_session<P: rusqlite::Params>(
        &self,
        sql: &str,
        params: P,
    ) -> Result<Vec<HarnessSession>> {
        let mut statement = self.connection.prepare(sql)?;
        let rows = statement.query_map(params, |row| row.get::<_, String>(0))?;
        let mut session_list = Vec::new();
        for row in rows {
            if let Some(session) = decode_current_session(&row?)? {
                validate_session_task_artifacts(&self.connection, &session)?;
                session_list.push(session);
            }
        }
        Ok(session_list)
    }
}

impl SessionStore for SqliteStore {
    fn save_session(&mut self, session: &HarnessSession) -> Result<()> {
        if self.uses_event_history() {
            self.event_session_save(session)?;
            return self.publish_admission(&session.id);
        }
        let primary = Agent::primary(&session.id, session.created_at_ms);
        anyhow::ensure!(
            session.primary_agent_id == primary.id,
            "session primary agent identity does not belong to this session"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        Self::ensure_no_configuration_intent(&transaction, &session.id)?;
        transaction.execute(
            "INSERT INTO session_record(id, workspace, updated_at_ms, payload) VALUES(?1, ?2, ?3, ?4)\
             ON CONFLICT(id) DO UPDATE SET workspace=excluded.workspace, updated_at_ms=excluded.updated_at_ms, payload=json_set(excluded.payload,'$.session.name',json_extract(session_record.payload,'$.session.name'),'$.session.active_task',json_extract(session_record.payload,'$.session.active_task'))",
            params![
                session.id,
                session.workspace,
                session.updated_at_ms,
                encode_session(session)?
            ],
        )?;
        transaction.execute(
            "INSERT INTO agent_run_record(id, session_id, payload) VALUES(?1, ?2, ?3) ON CONFLICT(id) DO NOTHING",
            params![primary.id, primary.session_id, agent_message::encode_header(&primary)?],
        )?;
        transaction.commit()?;
        self.publish_admission(&session.id)
    }

    fn load_session(&self, session_id: &str) -> Result<Option<HarnessSession>> {
        if self.uses_event_history() {
            return self.event_session_load(session_id);
        }
        let payload: Option<String> = self
            .connection
            .query_row(
                "SELECT payload FROM session_record WHERE id=?1",
                [session_id],
                |row| row.get(0),
            )
            .optional()?;
        match payload {
            Some(value) => {
                let mut session = decode_current_session(&value)?;
                anyhow::ensure!(
                    session.is_some(),
                    "This saved Harness session uses an unsupported session contract. Create a new session; saved history has been retained."
                );
                if let Some(session) = session.as_mut() {
                    validate_session_task_artifacts(&self.connection, session)?;
                }
                Ok(session)
            }
            None => Ok(None),
        }
    }

    fn list_session(&self, workspace: Option<&str>) -> Result<Vec<HarnessSession>> {
        if self.uses_event_history() {
            return self.event_session_list(workspace);
        }
        let mut sessions = self.list_current_session(
            "SELECT payload FROM session_record WHERE NOT EXISTS(SELECT 1 FROM session_deletion WHERE session_id=session_record.id) ORDER BY updated_at_ms DESC",
            [],
        )?;
        if let Some(path) = workspace {
            sessions.retain(|session| crate::workspace::same(&session.workspace, path));
        }
        Ok(sessions)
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

fn validate_session_task_artifacts(
    connection: &Connection,
    session: &HarnessSession,
) -> Result<()> {
    if let Some(active) = &session.active_task {
        task::validate_task(connection, &session.id, active)?;
    }
    Ok(())
}

fn encode_session(session: &HarnessSession) -> Result<String> {
    encode(&SessionEnvelope {
        format_version: SESSION_FORMAT_VERSION,
        session,
    })
}

fn decode_current_session(value: &str) -> Result<Option<HarnessSession>> {
    let payload: serde_json::Value = decode(value)?;
    let format_version = payload
        .get("format_version")
        .and_then(serde_json::Value::as_u64);
    if format_version != Some(u64::from(SESSION_FORMAT_VERSION)) {
        return Ok(None);
    }
    let envelope: SessionEnvelope<HarnessSession> =
        serde_json::from_value(payload).context("decode current Harness session payload")?;
    Ok(Some(envelope.session))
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
        SqliteStore::open_event_history(root)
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

    /// Seed a dispatched turn in a fixture whose provider runtime uses the active schema.
    pub(crate) fn seed_event_turn_request(
        store: &SqliteStore,
        scope: &crate::provider::InvocationScope,
        now: i64,
    ) -> Result<()> {
        anyhow::ensure!(
            store.uses_event_history(),
            "fixture requires indexed history"
        );
        store.connection.execute(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms)
             VALUES (?1, ?2, ?3, 'turn_requested', ?4)",
            params![
                scope.owner().session_id().as_str(),
                scope.exchange_id.as_str(),
                scope.turn_id.as_str(),
                now
            ],
        )?;
        Ok(())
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
        let indexed = store.uses_event_history();
        if indexed {
            for version in [SESSION_FORMAT_VERSION - 1, 0] {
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
        } else {
            for (id, version) in [
                ("older", Some(SESSION_FORMAT_VERSION - 1)),
                ("missing", None),
            ] {
                let mut payload = serde_json::json!({"session":{"provider_session_id":17,"access":"invalid-old-shape"}});
                if let Some(version) = version {
                    payload["format_version"] = version.into();
                }
                store.connection.execute(
                    "INSERT INTO session_record(id,workspace,updated_at_ms,payload) VALUES(?1,'D:/work',1,?2)",
                    params![id, encode(&payload)?],
                )?;
                let message = store.load_session(id).unwrap_err().to_string();
                assert!(message.contains("Create a new session"), "{message}");
                assert!(
                    !message.contains("decode current"),
                    "old payload was decoded: {message}"
                );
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
        if !indexed {
            let retained: i64 = reopened.connection.query_row(
                "SELECT COUNT(*) FROM session_record",
                [],
                |row| row.get(0),
            )?;
            assert_eq!(retained, 3);
        }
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
        answer.purpose = crate::session::SessionPurpose::PlanReviewAnswer;
        answer.created_at_ms = 40;
        answer.updated_at_ms = 50;
        for session in [&older, &newer, &answer] {
            store.save_session(session)?;
        }
        let indexed = store.uses_event_history();
        for (id, session_id, state, path) in [
            ("accepted", "older", "accepted", "plan.md"),
            ("review", "older", "awaiting_review", "review.md"),
            ("cancelled", "older", "cancelled", "cancelled.md"),
            ("rejected", "older", "rejected", "rejected.md"),
            ("draft", "older", "generating", ""),
            ("answer-plan", "answer", "accepted", "answer.md"),
        ] {
            if indexed {
                // Indexed plans derive their working document path from the owner and plan ID.
                store.connection.execute(
                    "INSERT INTO plan (id, session_id, title, state, draft_revision)
                     VALUES (?1, ?2, ?1, ?3, 1)",
                    params![id, session_id, state],
                )?;
                continue;
            }
            let payload = serde_json::json!({
                "schema_version": crate::plan::PLAN_SCHEMA_VERSION,
                "state": state,
                "working_path": path,
            });
            store.connection.execute(
                "INSERT INTO plan_record(id, session_id, payload) VALUES(?1, ?2, ?3)",
                params![id, session_id, payload.to_string()],
            )?;
        }
        let listed = store
            .list_user_session(Some("D:/work"))?
            .into_iter()
            .map(|entry| (entry.session.id, entry.artifact_count))
            .collect::<Vec<_>>();
        assert_eq!(
            listed,
            [
                ("newer".to_owned(), 0),
                ("older".to_owned(), if indexed { 3 } else { 2 }),
            ]
        );
        Ok(())
    }

    #[test]
    fn user_session_list_reports_conversation_and_last_activity() -> Result<()> {
        let root = tempfile::tempdir()?;
        for mut store in [
            database::legacy_fixture::open(root.path())?,
            SqliteStore::open_event_history(root.path())?,
        ] {
            for id in ["empty", "session", "queued", "drained", "inherited"] {
                let mut session = session(id, "D:/work");
                session.created_at_ms = 1;
                session.updated_at_ms = 100;
                store.save_session(&session)?;
            }
            if store.uses_event_history() {
                store.connection.execute_batch(
                    "INSERT INTO exchange (id, session_id, state) VALUES
                        ('closed', 'session', 'complete'), ('exchange', 'session', 'running');
                     INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms) VALUES
                        ('session', 'closed', 'exchange_opened', 10),
                        ('session', 'closed', 'exchange_closed', 50);
                     INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms)
                        VALUES ('session', 'exchange', 'exchange_opened', 60);
                     UPDATE session SET parent_id = 'session', fork_event_id = last_insert_rowid()
                        WHERE id = 'inherited';
                     INSERT INTO prompt (id, session_id, body_stream_id, state) VALUES
                        ('pending', 'queued', 'pending-body', 'queued'),
                        ('removed', 'drained', 'removed-body', 'removed');",
                )?;
            } else {
                let mut closed = running_exchange("closed");
                closed.finish(crate::exchange::ExchangeOutcome::Complete, 50)?;
                store.save_exchange(&closed)?;
                let mut exchange = running_exchange("exchange");
                exchange.ordinal = 2;
                exchange.created_at_ms = 60;
                store.save_exchange(&exchange)?;
                let entry = crate::timeline::TimelineEntry::Exchange {
                    id: exchange.id.clone(),
                    created_at_ms: exchange.created_at_ms,
                    exchange: Box::new(exchange),
                    agent_by_id: Default::default(),
                };
                let inherited = crate::timeline::TimelineEntry::Inherited {
                    captured_at_ms: 20,
                    entry: Box::new(entry),
                };
                store.connection.execute(
                    "INSERT INTO fork_history_record(session_id, ordinal, payload) VALUES ('inherited', 0, ?1)",
                    [encode(&inherited)?],
                )?;
                store.connection.execute(
                    "INSERT INTO input_session(session_id, payload) VALUES ('queued', ?1), ('drained', ?2)",
                    params![
                        serde_json::json!({"messages": [{"text": "queued prompt"}]}).to_string(),
                        serde_json::json!({"messages": []}).to_string(),
                    ],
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
                    ("queued".to_owned(), (true, 1)),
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
            background: None,
            auto_compaction: Default::default(),
            last_compaction_turn: None,
        }
    }

    #[test]
    fn addressed_initial_checkpoint_preserves_history_and_rolls_back_rejections() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let indexed = store.uses_event_history();
        store.save_session(&session("session", "D:/work"))?;
        let mut exchange = running_exchange("baseline-owner");
        let address = crate::turn::test_support::address(&exchange, "turn");
        let message = crate::turn::test_support::message(&address, "prior", None, "durable text");
        if indexed {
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
        } else {
            store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
            exchange.start_turn(address.clone(), 30)?;
            exchange.observe_event(&message, 31)?;
            store.save_exchange(&exchange)?;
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
        let checkpoint_id = if indexed {
            store.checkpoint_identity(&checkpoint)?
        } else {
            checkpoint.id.clone()
        };
        execute_fixture_sql(
            &store,
            if indexed {
                "CREATE TEMP TRIGGER freeze_history BEFORE UPDATE ON session_event
             BEGIN SELECT RAISE(ABORT,'initial checkpoint rewrote retained history'); END;
             CREATE TEMP TRIGGER reject_initial_checkpoint BEFORE INSERT ON session_event
             WHEN NEW.kind='checkpoint_captured'
             BEGIN SELECT RAISE(ABORT,'initial checkpoint rejected'); END;"
            } else {
                "CREATE TEMP TRIGGER freeze_turn BEFORE UPDATE ON exchange_turn_header
             BEGIN SELECT RAISE(ABORT,'initial checkpoint touched a turn'); END;
             CREATE TEMP TRIGGER freeze_message BEFORE UPDATE ON exchange_message
             BEGIN SELECT RAISE(ABORT,'initial checkpoint touched a message'); END;
             CREATE TEMP TRIGGER reject_initial_checkpoint BEFORE INSERT ON checkpoint_record
             BEGIN SELECT RAISE(ABORT,'initial checkpoint rejected'); END;"
            },
        )?;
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
        let stale_id = if indexed {
            checkpoint.head = "different snapshot".into();
            store.checkpoint_identity(&checkpoint)?
        } else {
            checkpoint.id.clone()
        };
        let error = store
            .save_initial_checkpoint(&checkpoint, &exchange, "stale-owner")
            .expect_err("stale baseline must fail");
        let expected = if indexed {
            "already captured another Initial checkpoint"
        } else {
            "lost its exchange predecessor"
        };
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
            follow_up_anchors: Default::default(),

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
        if store.uses_event_history() {
            return verify_indexed_recovery_preserves_waiting(&mut store);
        }
        store.save_agent_run(&Agent::primary("session", 0)).unwrap();
        let mut exchange = running_exchange("active");
        exchange.observe_blocker("approval:recovery".into(), true, 70);
        store.save_exchange(&exchange).unwrap();
        exchange.id = "waiting".into();
        exchange.ordinal = 2;
        exchange.set_awaiting_input(true);
        exchange.clock =
            crate::exchange::ExchangeClock::fixture(20, exchange.execution_started_at_ms());
        exchange.clock = crate::exchange::ExchangeClock::Paused {
            elapsed_ms: exchange.duration_ms(),
        };
        store.save_exchange(&exchange).unwrap();
        let child = Agent::pending("session", "reviewer", "review", 10);
        store.save_agent_run(&child).unwrap();
        store
            .connection
            .execute(
                "UPDATE agent_run_record SET payload='invalid' WHERE id=?1",
                [&child.id],
            )
            .unwrap();
        assert!(store.interrupt_detached_execution("session").is_err());
        let unchanged = store.list_exchange("session").unwrap();
        assert!(
            unchanged
                .iter()
                .all(|exchange| exchange.state() == ExchangeState::Running)
        );
        assert_eq!(unchanged[0].execution_started_at_ms(), None);
        assert_eq!(unchanged[0].duration_ms(), 60);
        store.save_agent_run(&child).unwrap();
        store.interrupt_detached_execution("session").unwrap();
        let recovered = store.list_exchange("session").unwrap();
        assert_eq!(recovered[0].state(), ExchangeState::Interrupted);
        assert_eq!(recovered[0].elapsed(90_000), 60);
        assert_eq!(recovered[0].completed_at_ms(), Some(70));
        assert_eq!(recovered[1].state(), ExchangeState::Running);
        assert!(recovered[1].awaiting_input());
        assert_eq!(recovered[1].elapsed(90_000), 20);
        let snapshot = serde_json::to_value(&recovered).unwrap();
        store.interrupt_detached_execution("session").unwrap();
        assert_eq!(
            serde_json::to_value(store.list_exchange("session").unwrap()).unwrap(),
            snapshot
        );
        Ok(())
    }

    fn verify_indexed_recovery_preserves_waiting(store: &mut SqliteStore) -> Result<()> {
        use crate::exchange::ExchangeState;
        use crate::question::{QuestionContent, QuestionDelivery, QuestionId, QuestionRequirement};

        store.lock_session("session", "replacement")?;
        let mut active = running_exchange("active");
        active.observe_blocker("approval:recovery".into(), true, 70);
        store.save_event_exchange_opening(&active)?;
        let address = crate::turn::test_support::address(&active, "recovered");
        seed_event_turn_request(store, &address.scope, 30)?;
        let mut waiting = running_exchange("waiting");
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
             WHEN NEW.id = 'active' AND NEW.state = 'finalizing'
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
        if store.uses_event_history() {
            return;
        }
        store.save_agent_run(&Agent::primary("session", 0)).unwrap();
        let steered = |id: &str, ordinal: u64| {
            let mut exchange = running_exchange(id);
            exchange.ordinal = ordinal;
            let address = crate::turn::test_support::address(&exchange, "turn");
            exchange.start_turn(address.clone(), 30).unwrap();
            exchange
                .append_acknowledged_input(
                    &address.scope,
                    Some(format!("{id}:steer")),
                    Some(
                        forge_provider_api::SubmissionId::try_from(format!("{id}:submission"))
                            .unwrap(),
                    ),
                    InputIntent::user_text("prefer the short form".into()),
                    "prefer the short form".into(),
                    40,
                )
                .unwrap();
            (exchange, address)
        };
        let (running, _) = steered("running", 1);
        store.save_exchange(&running).unwrap();
        let (mut finalizing, _) = steered("finalizing", 2);
        finalizing
            .begin_finalization(ExchangeOutcome::Complete, 50)
            .unwrap();
        store.save_exchange(&finalizing).unwrap();
        let (mut settled_turn, settled_address) = steered("settled-turn", 3);
        settled_turn
            .settle_running_turns(ExchangeOutcome::Interrupted, 45)
            .unwrap();
        settled_turn
            .begin_finalization(ExchangeOutcome::Interrupted, 50)
            .unwrap();
        store.save_exchange(&settled_turn).unwrap();
        let (mut parked, _) = steered("parked", 4);
        parked
            .settle_running_turns(ExchangeOutcome::Interrupted, 45)
            .unwrap();
        parked.set_awaiting_input(true);
        parked.pause(46);
        store.save_exchange(&parked).unwrap();

        store.interrupt_detached_execution("session").unwrap();
        let recovered = store.list_exchange("session").unwrap();
        let state = |id: &str| {
            recovered
                .iter()
                .find(|exchange| exchange.id == id)
                .map(|exchange| exchange.state())
                .unwrap()
        };
        assert_eq!(state("running"), ExchangeState::Interrupted);
        assert_eq!(state("finalizing"), ExchangeState::Finalizing);
        assert_eq!(state("settled-turn"), ExchangeState::Finalizing);
        assert_eq!(state("parked"), ExchangeState::Running);
        for exchange in &recovered {
            assert_eq!(exchange.awaiting_inputs().count(), 0, "{}", exchange.id);
            assert!(exchange.node_list.iter().any(|node| matches!(node,
                crate::exchange::ExchangeNode::ExchangeInput { prompt }
                    if prompt.consumption == InputConsumption::Unconfirmed)));
        }

        let mut late = recovered
            .into_iter()
            .find(|exchange| exchange.id == "settled-turn")
            .unwrap();
        let prompt = late
            .append_acknowledged_input(
                &settled_address.scope,
                Some("late".into()),
                Some(forge_provider_api::SubmissionId::try_from("late".to_owned()).unwrap()),
                InputIntent::user_text("accepted while detached".into()),
                "accepted while detached".into(),
                60,
            )
            .unwrap();
        assert_eq!(prompt.consumption, InputConsumption::Unconfirmed);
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
        if store.uses_event_history() {
            verify_indexed_checkpoint_recovery(&mut store).unwrap();
            return;
        }
        store.save_session(&session("session", "D:/work")).unwrap();
        store.save_agent_run(&Agent::primary("session", 0)).unwrap();
        let mut baselined = running_exchange("baselined");
        baselined.checkpoint_before = Some("baseline".into());
        let address = crate::turn::test_support::address(&baselined, "turn");
        baselined.start_turn(address, 30).unwrap();
        store.save_exchange(&baselined).unwrap();
        let mut plain = running_exchange("plain");
        plain.ordinal = 2;
        store.save_exchange(&plain).unwrap();
        let reviewer = Agent::pending("session", "reviewer", "review", 10);
        store.save_agent_run(&reviewer).unwrap();
        let mut child = running_exchange("child");
        child.ordinal = 3;
        child.agent_id = reviewer.id.clone();
        child.checkpoint_before = Some("baseline".into());
        store.save_exchange(&child).unwrap();

        store.interrupt_detached_execution("session").unwrap();
        let load = |store: &SqliteStore| {
            ["baselined", "plain", "child"].map(|id| store.load_exchange(id).unwrap().unwrap())
        };
        let recovered = load(&store);
        let [deferred, plain, child] = &recovered;
        assert_eq!(deferred.state(), ExchangeState::Finalizing);
        assert_eq!(
            deferred.finalization_outcome(),
            Some(ExchangeOutcome::Interrupted)
        );
        assert_eq!(deferred.completed_at_ms(), None);
        assert_eq!(deferred.execution_started_at_ms(), None);
        assert_eq!(deferred.elapsed(90_000), 20);
        assert_eq!(
            deferred.turn[0].state(),
            TurnState::Finished {
                outcome: TurnOutcome::Interrupted
            }
        );
        assert_eq!(plain.state(), ExchangeState::Interrupted);
        assert_eq!(child.state(), ExchangeState::Interrupted);
        let snapshot = serde_json::to_value(&recovered).unwrap();
        store.interrupt_detached_execution("session").unwrap();
        assert_eq!(serde_json::to_value(load(&store)).unwrap(), snapshot);
    }

    fn verify_indexed_checkpoint_recovery(store: &mut SqliteStore) -> Result<()> {
        use crate::exchange::{ExchangeOutcome, ExchangeState};
        use crate::turn::{TurnOutcome, TurnState};

        store.save_session(&session("session", "D:/work"))?;
        store.lock_session("session", "replacement")?;
        let mut exchange = running_exchange("baselined");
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
        let address = crate::turn::test_support::address(&exchange, "turn");
        seed_checkpoint_turn_start(store, &mut exchange, &address, 30)?;
        store.recover_event_work("session", 90_000)?;
        let recovered = store
            .load_exchange("baselined")?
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
                    .load_exchange("baselined")?
                    .context("lost recovered exchange")?
            )?,
            snapshot,
        );
        Ok(())
    }
}
