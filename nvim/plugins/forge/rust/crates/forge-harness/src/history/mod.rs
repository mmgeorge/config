pub(crate) mod check;
pub(crate) mod checkpoint;
pub(crate) mod compaction;
pub(crate) mod exchange;
pub(crate) mod exchange_close;
#[cfg(test)]
mod file_changes_test;
pub(crate) mod fork_handoff;
pub(crate) mod inspection;
pub(crate) mod interrupted_turn;
pub(crate) mod plan;
pub(crate) mod preferences;
mod pruning;
pub mod question;
pub(crate) mod question_cache;
pub(crate) mod rollback;
pub(crate) mod saved_timeline;
pub(crate) mod session;
pub(crate) mod session_cache;
pub(crate) mod session_lease;
mod settlement;
pub mod state;
pub(crate) mod task;
pub(crate) mod terminal;
pub mod thread;
pub(crate) mod transcript;
mod turn;
pub(crate) mod turn_start;
pub(crate) mod usage;
pub(crate) mod writer;

pub use checkpoint::IndexedCheckpointDiff;
pub(crate) use checkpoint::Role as ExchangeCheckpointRole;
use exchange::file_changes::record as record_host_file_change;
use forge_history::exchange::report::record as record_implementation_report;
pub(crate) use forge_history::compaction::RetainedCompaction;
pub use forge_history::database;
pub(crate) use forge_history::exchange::lifecycle::ExchangeCloseIntent;
pub(crate) use forge_history::layout;
pub(crate) use forge_history::model_jumplist;
pub(crate) use forge_history::model_pin;
pub use forge_history::objects;
pub(crate) use forge_history::pending_messages;
pub use forge_history::prompt::PromptId;
pub(crate) use forge_history::prompt::insert as insert_prompt;
#[cfg(test)]
use forge_history::state_code;
use forge_history::{activity, fork_lineage, notice};
pub use pruning::prune_history;
pub(crate) use session::ForkCheckpoints;
pub(crate) use session::SessionMetadata;
pub(crate) use session::{set_settings_overrides, settings_overrides};
pub(crate) use settlement::DeferredSteerRow;
pub(crate) use settlement::SettlementPayload;
pub(crate) use state::exclusive_file_lock;
pub(crate) use task::ClosingCheckpoint;
pub(crate) use task::ImplementationReportHistory;
pub(crate) use task::PlanAmendmentHistory;
pub(crate) use task::PlanSubmissionHistory;
pub(crate) use task::TaskFence;
pub(crate) use task::TaskRecords;
pub(crate) use terminal::ApprovedExecution;
pub(crate) use terminal::TerminalCommit;
pub(crate) use terminal::TerminalDisposition;

/// Child row and source checkpoint selected before a native fork.
pub(crate) type ForkRecord =
    forge_history::fork::SelectedFork<crate::task::Task, session::SessionSettings>;
pub type ReadStore = forge_history::backend::ReadStore<writer::HarnessHistoryBackend>;

use self::session_lease::SessionLease;
use crate::error::{Context, Result, ensure};
use crate::attachment::PromptDraft;
use crate::clock::{Clock as _, SystemClock};
use crate::plan::{PlanExecutionRecord, PlanFileStore, PlanLifecycleRecord, PlanRecord};
use crate::plan::implementation_report::{ImplementationReport, ReportStore};
use crate::task::{Task, TaskRevision};
use forge_exchange::agent::ChildHistoryKey;
use forge_exchange::node::ExchangeNode;
use forge_exchange::question::QuestionRecord;
use forge_history::exchange::current;
use forge_history::performance::{ModelPerformance, model_performance};
use forge_history::plan::execution_record;
use forge_history::timeline::children::{self, AgentDestination, SavedChild};
use forge_history::{artifact, prompt, steering, turn::TurnKey};
use forge_provider_api::{ExchangeId, QuestionReply, SubmissionId};
use session_cache::SessionCache;
use std::collections::BTreeMap;
use std::sync::Arc;
use crate::session_info::{HarnessPreference, SessionInfo};
use forge_checkpoint::CheckpointRecord;
use forge_exchange::Exchange;
use forge_exchange::timeline::SessionEventRecord;
use forge_history::exchange::agent::AgentRecord;
use rusqlite::{Connection, TransactionBehavior};
use serde::Serialize;
use std::fs;
use std::path::Path;

/// Saved conversation and its picker metadata.
#[derive(Debug, serde::Deserialize, Serialize)]
pub struct ListedSession {
    /// Saved conversation metadata.
    #[serde(flatten)]
    pub session: SessionInfo,
    /// When the latest exchange closed, or when the session was created.
    pub last_activity_at_ms: i64,
    /// Number of plan artifacts available in the session's artifact list.
    pub artifact_count: i64,
    /// Whether the session has an exchange, inherited history, or a pending prompt.
    #[serde(rename = "has_conversation")]
    pub has_content: bool,
    /// Whether the user pinned this session in the picker.
    pub pinned: bool,
    /// Whether the user archived this session in the picker.
    pub archived: bool,
}

/// Store session metadata, exchange history, and content-addressed objects.
pub struct HistoryStore {
    exchange_origin: Option<(String, forge_history::exchange::start::ExchangeOrigin)>,
    connection: database::HistoryConnection,
    writer: std::cell::OnceCell<writer::HistoryWriter>,
    session_caches: std::sync::Arc<session_cache::SessionCacheRegistry>,
    session_leases: std::collections::HashMap<String, std::sync::Arc<SessionLease>>,
    data_root: std::path::PathBuf,
    pub objects: objects::ObjectStore,
    /// Exchange evidence held in memory until settlement commits.
    pending_settlements: std::collections::HashMap<String, PendingSettlement>,
}

/// Facts collected for an exchange before its final transaction.
#[derive(Default)]
struct PendingSettlement {
    steers: Vec<DeferredSteerRow>,
    restarted_compaction_at: Option<i64>,
    pinned_diff: Option<(String, std::collections::BTreeMap<String, String>)>,
}

impl PendingSettlement {
    /// Borrow the staged facts independently of the store's connection.
    fn payload<'a>(
        pending: Option<&'a Self>,
        children: &'a [AgentRecord<'a>],
    ) -> SettlementPayload<'a> {
        SettlementPayload {
            children,
            deferred_steers: pending.map_or(&[], |pending| pending.steers.as_slice()),
            restarted_compaction_at: pending.and_then(|pending| pending.restarted_compaction_at),
            diff_revisions: pending
                .and_then(|pending| pending.pinned_diff.as_ref())
                .map(|(stream, revisions)| (stream.as_str(), revisions)),
        }
    }
}

impl HistoryStore {
    /// Read related records from one SQLite snapshot while writers continue.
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

    /// Create or open writable history. Reject a database that another schema revision wrote.
    #[expect(
        clippy::disallowed_methods,
        reason = "the session store owns the admitted database handle for its lifetime"
    )]
    pub fn open(data_root: &Path) -> Result<Self> {
        fs::create_dir_all(data_root)
            .with_context(|| format!("create Harness data directory {}", data_root.display()))?;
        let connection = database::HistoryConnection::open(data_root)?;
        Self::from_history(data_root, connection)
    }

    /// Open initialized storage without schema writes.
    #[expect(
        clippy::disallowed_methods,
        reason = "the session store owns the admitted database handle for its lifetime"
    )]
    pub fn read_only(data_root: &Path) -> Result<Self> {
        let connection = database::HistoryConnection::read_only(data_root)?;
        Self::from_history(data_root, connection)
    }

    fn from_history(data_root: &Path, connection: database::HistoryConnection) -> Result<Self> {
        Ok(Self {
            connection,
            writer: Default::default(),
            session_caches: session_cache::registry(&state::directory(data_root))?,
            session_leases: Default::default(),
            exchange_origin: None,
            data_root: data_root.to_owned(),
            objects: crate::history::objects::open(data_root)?,
            pending_settlements: Default::default(),
        })
    }

    /// Load the last model controls selected for one provider and workspace.
    pub fn load_preference(
        &self,
        workspace: &str,
        provider: &str,
    ) -> Result<Option<HarnessPreference>> {
        preferences::load_preference(&self.data_root, workspace, provider).map_err(Into::into)
    }

    /// Persist the last model controls selected for one provider and workspace.
    pub fn save_preference(
        &mut self,
        workspace: &str,
        provider: &str,
        preference: &HarnessPreference,
    ) -> Result<()> {
        preferences::save_preference(&self.data_root, workspace, provider, preference)
            .map_err(Into::into)
    }

    /// Get this root's writer, starting it on the first ordered write.
    fn writer(&self) -> Result<&writer::HistoryWriter> {
        if let Some(writer) = self.writer.get() {
            return Ok(writer);
        }
        let writer = writer::HistoryWriter::for_root(&self.data_root)?;
        Ok(self.writer.get_or_init(|| writer))
    }

    /// Get the unresolved failure that fenced this session's writes.
    pub(crate) fn history_write_failure(
        &self,
        session_id: &str,
    ) -> Option<writer::HistoryWriteError> {
        self.writer.get()?.failure(session_id)
    }

    /// Confirm the ordered history prefix before a committed exchange enters finalization.
    pub(crate) fn verify_committed_exchange(&self, exchange: &Exchange) -> Result<()> {
        if let Some(failure) = self.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        crate::error::ensure!(
            exchange.agent_id == forge_thread_identity::primary_agent_id(&exchange.session_id),
            "native completion has no committed exchange owner"
        );
        Ok(())
    }

    /// Borrow the store's SQLite connection.
    fn connection(&self) -> &Connection {
        &self.connection
    }

    /// Persist a timeline event without changing its admitted owner.
    pub(crate) fn save_session_event(&mut self, event: &SessionEventRecord) -> Result<()> {
        crate::error::ensure!(
            event.placement.session_id() == event.session_id,
            "timeline event crosses session ownership"
        );
        if let forge_exchange::timeline::SessionEventKind::Compaction { compaction } = &event.detail
        {
            return compaction::save_session(self, event, compaction);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        plan::write_task_notice(&transaction, event)?;
        transaction.commit()?;
        session_cache::cache_task_notice(self, event.clone())
    }

    pub(crate) fn load_session_event(
        &self,
        session_id: &str,
        id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        if let Some(event) = plan::read_task_notice(self, session_id, id)? {
            return Ok(Some(event));
        }
        compaction::load_session_item(self, session_id, id)
    }

    /// Confirm an approval's exchange belongs to the primary session timeline.
    pub(crate) fn is_root_exchange(&self, session_id: &str, exchange_id: &str) -> Result<bool> {
        forge_history::exchange::is_root_exchange(&self.connection, session_id, exchange_id)
            .map_err(Into::into)
    }

    /// Commit the initial checkpoint and check owner without rewriting exchange history.
    pub(crate) fn save_initial_checkpoint(
        &mut self,
        checkpoint: &CheckpointRecord,
        exchange: &Exchange,
        check_scope_id: &str,
    ) -> Result<String> {
        crate::error::ensure!(
            checkpoint.session_id == exchange.session_id && !exchange.is_finished(),
            "initial checkpoint has no open exchange owner"
        );

        if let Some(failure) = self.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        {
            let id = checkpoint::capture_initial(
                &transaction,
                &self.objects,
                exchange,
                checkpoint,
                check_scope_id,
            )?;
            transaction.commit()?;
            Ok(id)
        }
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
            self.read_snapshot(|| {
                checkpoint::load_for_exchange(&self.connection, &self.objects, exchange, role, id)
                    .map_err(Into::into)
            })
        }
    }

    /// Load saved session metadata in one read snapshot.
    pub fn load_session(&self, id: &str) -> Result<Option<SessionInfo>> {
        self.read_snapshot(|| {
            let client_id = self
                .session_leases
                .get(id)
                .map(|lease| lease.client_id.clone());
            session::load(&self.connection, id, client_id)
        })
    }

    /// List active root sessions with their provider resume points and local lease clients.
    #[cfg(any(test, feature = "test-fixtures"))]
    pub fn list_session(&self, workspace: Option<&str>) -> Result<Vec<SessionInfo>> {
        let workspace = workspace.map(session::repository::canonical_workspace);
        self.read_snapshot(|| {
            session::list(&self.connection, workspace.as_deref())?
                .into_iter()
                .map(|row| {
                    let client_id = self
                        .session_leases
                        .get(&row.id)
                        .map(|lease| lease.client_id.clone());
                    session::repository::load_session_row(&self.connection, row, client_id)
                })
                .collect()
        })
    }

    /// Insert a new session or update settings for a session with a local lease.
    ///
    /// Fresh admission holds the runtime lock for the insert. Existing saves leave name,
    /// task, overrides, and application evidence to their independent writers.
    pub fn save_session(&mut self, view: &SessionInfo) -> Result<()> {
        let has_local_lease = self.session_leases.contains_key(&view.id);
        let insert_lock = (!has_local_lease)
            .then(|| session_lease::lock_session_file(self, &view.id))
            .transpose()?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let created = if has_local_lease && let Some(row) = session::get(&transaction, &view.id)? {
            session::repository::save_session_settings(&transaction, &row, view)?;
            false
        } else {
            ensure!(
                view.purpose == crate::session_info::SessionPurpose::Chat,
                "discussion creation requires an opening reservation"
            );
            session::repository::admit_session(&transaction, view)?;
            true
        };
        transaction.commit()?;
        if created && let Some(lease) = self.session_leases.get(&view.id) {
            lease.initialize_name(&view.name);
        }
        drop(insert_lock);
        self.refresh_session_cache(&view.id)
    }

    /// Hide the session and its history from ordinary reads. Physical pruning is explicit.
    pub fn delete_session(&mut self, session_id: &str) -> Result<()> {
        let now_ms = SystemClock.now_ms();
        ensure!(
            !self.session_leases.contains_key(session_id),
            "cannot delete an owned session"
        );
        let _lock = session_lease::lock_session_file(self, session_id)?;
        pruning::mark_session_deleted(self, session_id, now_ms)
    }

    /// Hold the file lock until this session releases its lease.
    pub(crate) fn lock_session(&mut self, session_id: &str, client_id: &str) -> Result<()> {
        if let Some(lease) = session_lease::acquire_new_session_lease(self, session_id, client_id)? {
            self.session_leases
                .insert(session_id.to_owned(), std::sync::Arc::new(lease));
        }
        Ok(())
    }

    /// Release one session lease only when the requesting client still owns it.
    pub(crate) fn release_session_lease(&mut self, id: &str, client_id: &str) -> Result<()> {
        if self.session_leases.contains_key(id) {
            self.session_lease(id, client_id)?;
            self.session_leases.remove(id);
        }
        Ok(())
    }

    /// Get the session lease held by the requesting client.
    fn session_lease(
        &self,
        session_id: &str,
        client_id: &str,
    ) -> Result<&std::sync::Arc<SessionLease>> {
        self.session_leases
            .get(session_id)
            .filter(|lease| lease.client_id == client_id)
            .context("session requires current runtime ownership")
    }

    pub(crate) fn session_cache(&self, session_id: &str) -> Result<Arc<SessionCache>> {
        self.session_caches.bind(Some(self), session_id)
    }

    pub(crate) fn new_session_cache(&self, session_id: &str) -> Result<Arc<SessionCache>> {
        self.session_caches.bind(None, session_id)
    }

    fn existing_session_cache(
        &self,
        session_id: &str,
    ) -> Result<Option<Arc<SessionCache>>> {
        self.session_caches.find_session_cache(session_id)
    }

    /// Refresh the session cache from committed history.
    /// Call after the transaction commits. An error blocks reads until the next successful refresh.
    fn refresh_session_cache(&self, session_id: &str) -> Result<()> {
        self.session_caches.refresh(self, session_id, false)
    }

    fn refresh_cached_exchanges(&self, session_id: &str) -> Result<()> {
        self.session_caches.refresh(self, session_id, true)
    }

    /// Write one immutable workspace checkpoint record and return its database identity.
    #[cfg(any(test, feature = "test-fixtures"))]
    pub fn save_checkpoint(&mut self, checkpoint: &CheckpointRecord) -> Result<String> {
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let checkpoint_id = artifact::checkpoint_put(&transaction, &self.objects, checkpoint)?;
        transaction.commit()?;
        Ok(checkpoint_id)
    }

    /// Load one workspace checkpoint by content digest.
    pub fn load_checkpoint(&self, id: &str) -> Result<Option<CheckpointRecord>> {
        self.read_snapshot(|| {
            let mut manifest = artifact::checkpoint_get(&self.connection, &self.objects, id)?;
            if let Some(manifest) = &mut manifest {
                manifest.id = id.to_owned();
            }
            Ok(manifest)
        })
    }

    /// Admit a root exchange whose ID the fixture has already assigned.
    #[cfg(test)]
    pub(crate) fn save_exchange_opening(&mut self, exchange: &Exchange) -> Result<()> {
        ensure!(
            exchange.agent_id == forge_thread_identity::primary_agent_id(&exchange.session_id),
            "exchange must belong to its session's own runtime"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        exchange::writes::insert_exchange(&transaction, exchange)?;
        transaction.commit()?;
        session_cache::update_exchange_cache(self, exchange)
    }

    /// Allocate and commit a staged exchange with the saved prompt and authorizing revision.
    pub(crate) fn save_allocated_exchange_opening(
        &mut self,
        exchange: &mut Exchange,
        prompt_id: Option<PromptId>,
        review_decision: Option<&str>,
    ) -> Result<()> {
        ensure!(
            exchange.agent_id == forge_thread_identity::primary_agent_id(&exchange.session_id),
            "exchange must belong to its session's own runtime"
        );
        exchange::writes::allocate_opening(self, exchange, prompt_id, review_decision)?;
        session_cache::update_exchange_cache(self, exchange)
    }

    /// Test whether this session has a settled summary for the exact exchange.
    pub fn has_exchange_summary(&self, session_id: &str, exchange_id: &str) -> Result<bool> {
        forge_history::exchange_summary::has_exchange_summary(
            &self.connection,
            session_id,
            exchange_id,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Load interactions in their admitted user-action order.
    pub fn list_exchange(&self, session: &str) -> Result<Vec<Exchange>> {
        self.read_snapshot(|| {
            forge_history::exchange::list(&self.connection, session, &self.data_root)
                .map_err(crate::HarnessError::from)
        })
    }

    /// Load one exchange with its retained tool output.
    pub fn load_exchange(&self, id: &str) -> Result<Option<Exchange>> {
        self.read_snapshot(|| {
            forge_history::exchange::load(&self.connection, id, Some(&self.data_root), true)
                .map_err(crate::HarnessError::from)
        })
    }

    /// Read lifecycle and tool facts without opening message bodies.
    pub(crate) fn load_exchange_metadata(&self, id: &str) -> Result<Option<Exchange>> {
        self.read_snapshot(|| {
            forge_history::exchange::load(&self.connection, id, Some(&self.data_root), false)
                .map_err(crate::HarnessError::from)
        })
    }

    /// Read the saved exchange opened by the requested input.
    pub(crate) fn load_input_exchange(
        &self,
        session: &str,
        input: &str,
    ) -> Result<Option<Exchange>> {
        self.read_snapshot(|| {
            forge_history::exchange::input_exchange(&self.connection, session, input, &self.data_root)
                .map_err(crate::HarnessError::from)
        })
    }

    /// Inspect the latest committed read of each source kind and path in a session's visible history.
    ///
    /// Use a caller-owned read snapshot to keep lineage, openings, and reads consistent.
    pub(crate) fn context_reads(
        &self,
        session_id: &str,
    ) -> Result<Vec<forge_history::exchange::read::ContextRead>> {
        forge_history::exchange::read::context_reads(&self.connection, session_id).map_err(crate::HarnessError::from)
    }

    pub(crate) fn latest_exchange(&self, session_id: &str) -> Result<Option<Exchange>> {
        let read = || {
            let id = self.latest_exchange_id(session_id)?;
            match id {
                Some(id) => self.load_exchange(&id),
                None => Ok(None),
            }
        };
        if self.connection.is_autocommit() {
            self.read_snapshot(read)
        } else {
            read()
        }
    }

    /// Read the latest visible exchange ID in this session's history order.
    pub(crate) fn latest_exchange_id(&self, session_id: &str) -> Result<Option<String>> {
        current::latest_exchange_id(&self.connection, session_id).map_err(crate::HarnessError::from)
    }

    /// Check automatic naming eligibility without loading root content or output.
    pub(crate) fn has_current_root_exchange(&self, session_id: &str) -> Result<bool> {
        current::has_current_root_exchange(&self.connection, session_id)
            .map_err(crate::HarnessError::from)
    }

    pub(crate) fn follow_up_check_setup(&self, session_id: &str) -> Result<Option<i64>> {
        Ok(current::follow_up_check_setup(
            &self.connection,
            session_id,
        )?)
    }

    /// Check the exact saved decision authorized for explicit continuation.
    pub(crate) fn check_required_answer_resume(
        &mut self,
        session_id: &str,
        exchange_id: &str,
        answer: &QuestionRecord,
        reply: &QuestionReply,
    ) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        question::verify_required_answer(&transaction, session_id, exchange_id, answer, reply)?;
        transaction.commit()?;
        Ok(())
    }

    /// List the saved child destinations visible to this session.
    pub(crate) fn child_destinations(&self, session: &str) -> Result<Vec<AgentDestination>> {
        Ok(children::destinations(&self.connection, session)?)
    }

    /// Load one visible child's rows from a read snapshot.
    pub(crate) fn load_child(
        &self,
        viewer: &str,
        key: &ChildHistoryKey,
        exchange: &ExchangeId,
    ) -> Result<SavedChild> {
        Ok(children::load(
            &self.connection,
            viewer,
            &key.0,
            exchange.as_str(),
        )?)
    }

    /// Read the Git revisions pinned by the response writer for this display block.
    pub(crate) fn diff_revisions(
        &self,
        exchange: &str,
        block: &str,
    ) -> Result<BTreeMap<String, String>> {
        forge_history::message::diff_revisions(&self.connection, exchange, block)
            .map_err(Into::into)
    }

    /// Compare the selected session and subagents with the last day, week, and 30 days.
    pub(crate) fn model_performance(
        &self,
        session_id: &str,
        now_ms: i64,
    ) -> Result<Vec<ModelPerformance>> {
        model_performance(&self.connection, session_id, now_ms).map_err(crate::HarnessError::from)
    }

    /// Resolve a report through its owning session's visible notice, including in saved history.
    pub(crate) fn execution_report(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<ImplementationReport> {
        let (_, node) = forge_history::exchange::report::visible(
            &self.connection,
            exchange::ExchangeKey {
                session_id,
                exchange_id,
            },
        )?
        .context("execution report is unavailable in this session")?;
        let ExchangeNode::ImplementationReport { reference, .. } = node else {
            crate::error::bail!("wrong report notice");
        };
        ImplementationReport::load(&self.objects, &reference)
    }

    /// Save a user prompt and its attachments for global recall.
    pub(crate) fn record_prompt_history(
        &mut self,
        session: &str,
        workspace: &Path,
        draft: &PromptDraft,
    ) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        prompt::insert(&transaction, session, workspace, draft)?;
        Ok(transaction.commit()?)
    }

    /// Read one retained submission using the global exclusive recall cursor.
    pub(crate) fn recall_prompt(&self, before: Option<i64>) -> Result<Option<(i64, PromptDraft)>> {
        self.read_snapshot(|| {
            Ok(prompt::recall(&self.connection, before)?.map(|(id, draft)| (id.get(), draft)))
        })
    }

    /// Save the accepted input and retire its pending row in one transaction.
    pub(crate) fn save_accepted_input(
        &mut self,
        turn: TurnKey<'_>,
        input_id: &str,
        authored_prompt: Option<PromptId>,
        submission: &SubmissionId,
        consumed: bool,
        display_at_ms: i64,
    ) -> Result<()> {
        self.writer()?
            .commit_session(turn.session_id, |transaction| {
                if let Some(prompt) = authored_prompt {
                    steering::retain_row(
                        transaction,
                        turn,
                        prompt,
                        input_id,
                        Some(submission.as_str()),
                        consumed,
                        display_at_ms,
                    )?;
                }
                transaction.remove_pending(turn.session_id, input_id)
            })
            .map_err(crate::HarnessError::from)
    }

    /// Retain a consumed steer for exchange settlement.
    pub(crate) fn stage_steer(&mut self, exchange_id: &str, steer: DeferredSteerRow) {
        self.pending_settlements
            .entry(exchange_id.to_owned())
            .or_default()
            .steers
            .push(steer);
    }

    /// Retain steering accepted at a turn boundary for exchange settlement.
    pub(crate) fn stage_steers(&mut self, exchange_id: &str, steers: Vec<DeferredSteerRow>) {
        if !steers.is_empty() {
            self.pending_settlements
                .entry(exchange_id.to_owned())
                .or_default()
                .steers
                .extend(steers);
        }
    }

    pub(crate) fn stage_diff_revisions(
        &mut self,
        pinned: forge_exchange::change::PinnedDiffRevisions,
    ) {
        self.pending_settlements
            .entry(pinned.exchange_id)
            .or_default()
            .pinned_diff = Some((pinned.stream_id, pinned.revisions));
    }

    /// Commit a task change while its selected revision remains current.
    pub(crate) fn commit_task_change<Output>(
        &mut self,
        session_id: &str,
        expected: Option<&TaskRevision>,
        now_ms: i64,
        change: impl FnOnce(&mut Option<Task>) -> Result<Output>,
    ) -> Result<Output> {
        self.commit_task(session_id, TaskFence::Revision(expected), now_ms, |task| {
            Ok((change(task)?, TaskRecords::default()))
        })
    }

    /// Commit the task and its related records under the captured task condition.
    pub(crate) fn commit_task<'exchange, Output>(
        &mut self,
        session_id: &str,
        fence: TaskFence<'_>,
        now_ms: i64,
        change: impl FnOnce(&mut Option<Task>) -> Result<(Output, TaskRecords<'exchange>)>,
    ) -> Result<Output> {
        self.commit_task_and_publish(session_id, fence, now_ms, change, std::convert::identity)
    }

    /// Apply a change, then publish its result after the task cache reflects the commit.
    pub(crate) fn commit_task_and_publish<'exchange, Staged, Output>(
        &mut self,
        session_id: &str,
        fence: TaskFence<'_>,
        now_ms: i64,
        change: impl FnOnce(&mut Option<Task>) -> Result<(Staged, TaskRecords<'exchange>)>,
        publish: impl FnOnce(Staged) -> Output,
    ) -> Result<Output> {
        let cache = self.session_cache(session_id)?;
        cache.with_task_mutation(|| {
            task::write_task(self, &cache, session_id, fence, now_ms, change, publish)
                .map(|output| output.expect("only an exchange close can reuse its result"))
        })
    }

    /// Load a plan by stable Harness identifier.
    pub fn load_plan(&self, id: &str) -> Result<Option<PlanRecord>> {
        let files = self.plan_files()?;
        self.read_snapshot(|| plan::read_plan(&self.connection, &files, id))
    }

    /// Load every plan artifact for one session in creation order.
    pub fn list_plan(&self, session_id: &str) -> Result<Vec<PlanRecord>> {
        let files = self.plan_files()?;
        self.read_snapshot(|| plan::list_plans(&self.connection, &files, session_id))
    }

    /// Load plan lifecycle events in their insertion order.
    pub fn list_plan_lifecycle(&self, session_id: &str) -> Result<Vec<PlanLifecycleRecord>> {
        forge_history::plan::runtime::lifecycle(&self.connection, session_id).map_err(crate::HarnessError::from)
    }

    /// Load every accepted-plan execution for one session.
    pub fn list_plan_execution(&self, session_id: &str) -> Result<Vec<PlanExecutionRecord>> {
        execution_record::list(&self.connection, session_id).map_err(crate::HarnessError::from)
    }

    /// Keep plan files under the same disposable directory as this history handle.
    fn plan_files(&self) -> Result<PlanFileStore> {
        PlanFileStore::with_state(
            self.data_root.clone(),
            std::path::PathBuf::new(),
            state::directory(&self.data_root),
            state::StateLease::open(&self.data_root)?,
        )
    }

    #[cfg(any(test, feature = "test-fixtures"))]
    /// Seed a plan without a task transition and refresh the session cache after commit.
    pub fn save_plan(&mut self, record: &PlanRecord) -> Result<()> {
        let files = self.plan_files()?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        plan::write_plan(&transaction, &files, record, &[])?;
        transaction.commit()?;
        self.refresh_session_cache(&record.session_id)
    }

    #[cfg(any(test, feature = "test-fixtures"))]
    /// Seed an accepted-plan execution and refresh the session cache after commit.
    pub fn save_plan_execution(&mut self, execution: &PlanExecutionRecord) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let previous = execution_record::get(&transaction, &execution.id)?;
        execution_record::commit(&transaction, execution, previous.as_ref())?;
        transaction.commit()?;
        self.refresh_session_cache(&execution.session_id)
    }
}

#[cfg(test)]
pub(crate) mod test {
    use super::*;

    /// Close a fixture exchange that has no task, checkpoint or child agents.
    pub(crate) fn close_exchange(store: &mut HistoryStore, exchange: &Exchange) -> Result<()> {
        task::close_exchange(store, exchange, None, &[], |_, _| Ok(Default::default()))
            .map(drop)
    }

    /// Open the saved transcript, then each heading in display order by its block ID or text.
    pub(crate) fn open_headings(
        store: &HistoryStore,
        session_id: &str,
        headings: &[&str],
    ) -> Result<Vec<forge_buffer::block::BufferBlock>> {
        use crate::session::timeline::{SessionTimeline, ViewRequest};
        use forge_buffer::identity::{DocumentId, ViewId};
        use forge_transcript::nodes::{NodeAction, NodeRequest};

        let document = DocumentId("transcript".into());
        let view = ViewId("view".into());
        let width = forge_buffer::width::WidthProfile::default();
        let mut timeline = SessionTimeline::new(session_id.into());
        let opened =
            timeline.open_with_history(store, document.clone(), view.clone(), width.clone())?;
        let mut blocks = opened.transcript.block;
        let timeline = std::sync::Mutex::new(timeline);
        let mut next = 0;
        for (sequence, heading) in (1..).zip(headings) {
            let (position, node) = blocks
                .iter()
                .enumerate()
                .skip(next)
                .filter(|(_, block)| {
                    block.id.0 == *heading || block.text.rows().any(|row| row.contains(heading))
                })
                .find_map(|(index, block)| Some((index, block.metadata.node.as_ref()?)))
                .with_context(|| format!("missing heading {heading}"))?;
            next = position + 1;
            let request = NodeRequest {
                document: document.clone(),
                view: view.clone(),
                sequence,
                node: node.id.0.clone(),
                generation: node.generation,
                action: NodeAction::SetExpansion { expanded: true },
                rows: 200,
                width: width.clone(),
            };
            SessionTimeline::apply_request(&timeline, ViewRequest::Node { request })?;
            let mut timeline = SessionTimeline::lock(&timeline)?;
            timeline.flush_document()?;
            blocks = timeline.snapshot(&document)?.block;
        }
        Ok(blocks)
    }

    /// Set up connection-local witnesses without changing the committed schema.
    pub(crate) fn execute_fixture_sql(store: &HistoryStore, sql: &str) -> rusqlite::Result<()> {
        store.connection().execute_batch(sql)
    }

    /// Access the current storage connection for SQLite instrumentation in host tests.
    pub(crate) fn fixture_connection(store: &HistoryStore) -> &rusqlite::Connection {
        store.connection()
    }

    /// Build a normalized fixture address for the requested SQLite row ID.
    pub(crate) fn indexed_turn_address(
        exchange: &Exchange,
        id: &str,
    ) -> crate::session::provider::TurnAddress {
        let mut address = crate::session::turn_fixtures::address(exchange, id);
        let turn_id = forge_provider_api::TurnId::new(id).expect("fixture turn ID");
        address.scope.turn_id = turn_id.clone();
        address.turn_id = turn_id;
        address
    }

    /// Select the next SQLite turn ID before testing its request or start.
    pub(crate) fn next_indexed_turn_address(
        store: &HistoryStore,
        exchange: &Exchange,
    ) -> Result<crate::session::provider::TurnAddress> {
        let next: i64 = store.connection.query_row(
            "SELECT coalesce((SELECT seq FROM sqlite_sequence WHERE name = 'turn'), 0) + 1",
            [],
            |row| row.get(0),
        )?;
        Ok(indexed_turn_address(exchange, &next.to_string()))
    }

    /// Seed a dispatched turn in a fixture whose provider runtime uses the active schema.
    pub(crate) fn seed_turn_request(
        store: &HistoryStore,
        scope: &crate::session::provider::InvocationScope,
        now: i64,
    ) -> Result<()> {
        let transaction = store.connection.unchecked_transaction()?;
        turn_start::seed_turn_request(&transaction, scope, now)?;
        transaction.commit()?;
        Ok(())
    }

    /// Admit and address a fixture turn using the same row allocator as native dispatch.
    pub(crate) fn allocate_fixture_turn(
        store: &HistoryStore,
        exchange: &Exchange,
        now_ms: i64,
    ) -> Result<crate::session::provider::TurnAddress> {
        let transaction = store.connection.unchecked_transaction()?;
        let scope = turn_start::allocate_fixture_turn(&transaction, exchange, now_ms)?;
        transaction.commit()?;
        Ok(crate::session::provider::test_support::address(&scope))
    }

    /// Open a second, unmanaged connection to a root's history database.
    ///
    /// Tests use it to install a trigger that makes one statement fail, to seed rows a
    /// production path never writes, and to observe committed state from outside the writer.
    /// It is the only raw history connection the test suites open.
    pub(crate) fn raw_connection(root: &Path) -> rusqlite::Result<rusqlite::Connection> {
        rusqlite::Connection::open(state::database(root))
    }

    /// Commit a fixture notice through the task timeline writer in the caller's transaction.
    pub(crate) fn write_task_notice(
        connection: &Connection,
        event: &SessionEventRecord,
    ) -> Result<()> {
        plan::write_task_notice(connection, event)
    }

    pub(crate) fn session(id: &str, workspace: &str) -> SessionInfo {
        SessionInfo {
            aside: None,
            git_checkpoints_disabled: false,
            purpose: crate::session_info::SessionPurpose::Chat,
            id: id.into(),
            primary_agent_id: forge_thread_identity::primary_agent_id(id),
            name: id.into(),
            workspace: workspace.into(),
            provider: "fixture-beta".into(),
            provider_session_id: None,
            provider_checkpoint_id: None,
            model: "default".into(),
            model_label: None,
            provider_label: "Fixture Beta".into(),
            resolved_model: None,
            effort: "medium".into(),
            plan_executor: Default::default(),
            approval_timeout: Default::default(),
            tool_timeout: Default::default(),
            context_window: None,
            service_tier: crate::session::provider::ServiceTier::Standard,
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
        }
    }

    #[test]
    fn addressed_initial_checkpoint_preserves_history_and_rolls_back_rejections() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = HistoryStore::open(root.path())?;

        store.save_session(&session("session", "D:/work"))?;
        let exchange = running_exchange("1");
        store.save_exchange_opening(&exchange)?;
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
        let checkpoint_id = forge_history::artifact::checkpoint_identity(&checkpoint)?;
        execute_fixture_sql(&store, {
            "CREATE TEMP TRIGGER freeze_history BEFORE UPDATE ON exchange_text
             BEGIN SELECT RAISE(ABORT,'initial checkpoint rewrote retained history'); END;
             CREATE TEMP TRIGGER reject_initial_checkpoint BEFORE UPDATE OF baseline_checkpoint_id ON exchange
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
        assert!(loaded.check_scope_id.is_none());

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
        assert_eq!(loaded.check_scope_id.as_deref(), Some("check-owner"));
        assert_eq!(loaded.prompt, exchange.prompt);
        assert!(store.load_checkpoint(&checkpoint_id)?.is_some());

        checkpoint.id = "stale-capture".into();
        checkpoint.head = "different snapshot".into();
        let stale_id = forge_history::artifact::checkpoint_identity(&checkpoint)?;
        let error = store
            .save_initial_checkpoint(&checkpoint, &exchange, "stale-owner")
            .expect_err("stale baseline must fail");
        let expected = "initial checkpoint conflicts with the committed owner or baseline";
        assert!(format!("{error:#}").contains(expected), "{error}");
        assert!(store.load_checkpoint(&stale_id)?.is_none());
        Ok(())
    }

    pub(crate) use forge_exchange::test_support::running_exchange;
}
