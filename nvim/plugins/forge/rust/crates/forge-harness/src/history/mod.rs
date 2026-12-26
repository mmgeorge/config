pub mod agents;
mod artifact;
mod check;
mod checkpoint;
mod compaction;
mod current;
mod exchange;
mod exchange_close;
#[cfg(test)]
mod file_changes_test;
mod fork_handoff;
pub(crate) mod inspection;
mod interrupted_turn;
mod messages;
mod performance;
mod plan;
pub(crate) mod preferences;
mod prompt;
mod pruning;
pub mod question;
pub(crate) mod question_cache;
mod rollback;
mod saved_timeline;
mod session;
pub(crate) mod session_cache;
pub(crate) mod session_lease;
mod settlement;
pub mod state;
mod steering;
mod task;
mod terminal;
pub mod thread;
mod transcript;
mod turn;
mod turn_start;
mod usage;
pub(crate) mod writer;

pub use checkpoint::IndexedCheckpointDiff;
pub(crate) use checkpoint::Role as ExchangeCheckpointRole;
use exchange::file_changes::record as record_host_file_change;
use exchange::report::record as record_implementation_report;
use forge_history::artifact::checkpoint_identity;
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
use crate::error::{Context, Result};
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
            return self.save_session_compaction(event, compaction);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        Self::write_task_notice(&transaction, event)?;
        transaction.commit()?;
        self.cache_task_notice(event.clone())
    }

    pub(crate) fn load_session_event(
        &self,
        session_id: &str,
        id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        if let Some(event) = self.read_task_notice(session_id, id)? {
            return Ok(Some(event));
        }
        self.load_session_compaction_item(session_id, id)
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

    /// Resolve the checkpoint identity the active store will save for this capture.
    pub(crate) fn checkpoint_identity(&self, checkpoint: &CheckpointRecord) -> Result<String> {
        checkpoint_identity(checkpoint).map_err(Into::into)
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
}

#[cfg(test)]
pub(crate) mod test {
    use super::*;

    /// Close a fixture exchange that has no task, checkpoint or child agents.
    pub(crate) fn close_exchange(store: &mut HistoryStore, exchange: &Exchange) -> Result<()> {
        store
            .close_exchange(exchange, None, &[], |_, _| Ok(Default::default()))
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
        HistoryStore::write_task_notice(connection, event)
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
        let checkpoint_id = { store.checkpoint_identity(&checkpoint)? };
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
        let stale_id = {
            checkpoint.head = "different snapshot".into();
            store.checkpoint_identity(&checkpoint)?
        };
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
