use anyhow::{Context, Result, ensure};
use forge_provider_api::CheckpointId;
use rusqlite::{Connection, OptionalExtension, TransactionBehavior};

use crate::{
    session::{ForkCreation, HarnessPreference, HarnessSession, ProviderForkPoint},
    storage::{ListedSession, SqliteStore, configuration::ConfigurationIntent, preferences},
    task::Task,
};

use super::super::{configuration, fork, session};
use super::{NativeForkOutcome, SessionParent, SessionRow, SessionSettings, observation, record};

/// Carry a provider translation for an older inherited fork boundary.
pub(crate) struct InheritedForkCheckpoint<'checkpoint> {
    pub(crate) event_id: i64,
    pub(crate) thread_id: &'checkpoint str,
    pub(crate) checkpoint_id: &'checkpoint CheckpointId,
}

impl SqliteStore {
    /// Load the event-store runtime view in one read snapshot.
    pub(in crate::storage) fn event_session_load(
        &self,
        id: &str,
    ) -> Result<Option<HarnessSession>> {
        self.read_snapshot(|| {
            let owner = self
                .session_lock
                .get(id)
                .map(|owner| owner.client_id.clone());
            load(&self.connection, id, owner)
        })
    }

    /// List saved Background conversations without reading operational observations.
    pub(crate) fn background_catalog(
        &self,
        workspace: &str,
    ) -> Result<Vec<record::BackgroundSession>> {
        record::background_catalog(&self.connection, &canonical_workspace(workspace))
    }

    /// List active root sessions with current observations and any local lease owner.
    pub(in crate::storage) fn event_session_list(
        &self,
        workspace: Option<&str>,
    ) -> Result<Vec<HarnessSession>> {
        let workspace = workspace.map(canonical_workspace);
        self.read_snapshot(|| {
            session::list(&self.connection, workspace.as_deref())?
                .into_iter()
                .filter(|row| !matches!(&row.parent, SessionParent::Subagent(_)))
                .map(|row| {
                    let owner = self
                        .session_lock
                        .get(&row.id)
                        .map(|owner| owner.client_id.clone());
                    project(&self.connection, row, owner)
                })
                .collect()
        })
    }

    /// List user conversations with plan counts and shared pin preferences.
    pub(in crate::storage) fn event_user_session_list(
        &self,
        workspace: Option<&str>,
    ) -> Result<Vec<ListedSession>> {
        let workspace = workspace.map(canonical_workspace);
        let pins = preferences::SessionListPreference::Pinned.load(&self.data_root)?;
        let archives = preferences::SessionListPreference::Archived.load(&self.data_root)?;
        self.read_snapshot(|| {
            let counts = super::super::plan::record::counts(&self.connection)?;
            let mut sessions = session::list(&self.connection, workspace.as_deref())?;
            sessions.retain(|row| matches!(&row.parent,
                SessionParent::Conversation | SessionParent::Fork(_) | SessionParent::Aside(_)));
            sessions.sort_by_key(|row| std::cmp::Reverse(row.created_at_ms));
            let mut conversation_query = self.connection.prepare_cached(
                "SELECT EXISTS(SELECT 1 FROM exchange
                               WHERE session_id = ?1 AND history_disposition = 0 AND retracted_at_ms IS NULL),
                  (SELECT max(closed_at_ms) FROM exchange WHERE session_id = ?1)",
            )?;
            sessions
                .into_iter()
                .filter_map(|row| match record::inherited_context(&self.connection, &row.id) {
                    Ok(context) if context.background => None,
                    Ok(_) => Some(Ok(row)),
                    Err(error) => Some(Err(error)),
                })
                .map(|row| {
                    let row = row?;
                    let owner = self
                        .session_lock
                        .get(&row.id)
                        .map(|owner| owner.client_id.clone());
                    let (has_conversation, last_exchange_closed_at_ms): (bool, Option<i64>) =
                        conversation_query.query_row([&row.id], |row| Ok((row.get(0)?, row.get(1)?)))?;
                    Ok(ListedSession {
                        last_activity_at_ms: last_exchange_closed_at_ms.unwrap_or(row.created_at_ms),
                        artifact_count: counts.get(&row.id).copied().unwrap_or_default(),
                        has_conversation: has_conversation
                            || row.fork.as_ref().is_some_and(|fork| fork.event_id.is_some()),
                        pinned: pins.contains(&row.id),
                        archived: archives.contains(&row.id),
                        session: project(&self.connection, row, owner)?,
                    })
                })
                .collect()
        })
    }

    /// Identify a still-retained fork edge without walking its history.
    pub(in crate::storage) fn event_session_has_lineage(&self, id: &str) -> Result<bool> {
        Ok(self.connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM session JOIN fork ON fork.session_id = session.id WHERE session.id = ?1 AND session.deleted = 0)",
            [id],
            |row| row.get(0),
        )?)
    }

    /// Detect a completed native fork that inherited a provider turn.
    pub(crate) fn event_session_inherited_history(&self, id: &str) -> Result<bool> {
        Ok(self.connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM session JOIN fork ON fork.session_id = session.id
                WHERE session.id = ?1 AND session.deleted = 0 AND fork.source_turn_id IS NOT NULL AND fork.state = 0)",
            [id],
            |row| row.get(0),
        )?)
    }

    /// Load the active task without decoding unrelated session metadata.
    pub(in crate::storage) fn event_session_task_load(&self, id: &str) -> Result<Option<Task>> {
        let payload: Option<String> = self
            .connection
            .query_row(
                "SELECT task FROM session WHERE id = ?1 AND deleted = 0",
                [id],
                |row| row.get(0),
            )
            .optional()?
            .context("task session is unavailable")?;
        payload
            .map(|value| serde_json::from_str(&value).context("decode session task"))
            .transpose()
    }

    /// List tombstones for restart cleanup in stable identity order.
    pub(in crate::storage) fn event_session_tombstones(&self) -> Result<Vec<String>> {
        let mut statement = self
            .connection
            .prepare("SELECT id FROM session WHERE deleted = 1 ORDER BY id")?;
        Ok(statement
            .query_map([], |row| row.get(0))?
            .collect::<rusqlite::Result<_>>()?)
    }

    /// Acquire the runtime lock before opening its committed metadata and observations.
    pub(in crate::storage) fn event_session_acquire(
        &mut self,
        id: &str,
        client_id: &str,
    ) -> Result<HarnessSession> {
        let owner = self.prepare_session_owner(id, client_id)?;
        let session = self
            .read_snapshot(|| load(&self.connection, id, Some(client_id.to_owned())))?
            .with_context(|| format!("session {id} is unavailable"))?;
        if let Some(owner) = owner {
            self.session_lock
                .insert(id.to_owned(), std::sync::Arc::new(owner));
        }
        Ok(session)
    }

    /// Release the same owner that holds the runtime lock.
    pub(in crate::storage) fn event_session_release(
        &mut self,
        id: &str,
        client_id: &str,
    ) -> Result<()> {
        if self.session_lock.contains_key(id) {
            self.session_owner(id, client_id)?;
            self.session_lock.remove(id);
        }
        Ok(())
    }

    /// Create a fresh session or save an existing session under the current local owner.
    ///
    /// Fresh admission holds the runtime lock for the insert. Existing saves leave name,
    /// task, overrides, fork state, and application evidence to their independent writers.
    pub(in crate::storage) fn event_session_save(&mut self, view: &HarnessSession) -> Result<()> {
        let owner_holds_lock = self.session_lock.contains_key(&view.id);
        let _admission = (!owner_holds_lock)
            .then(|| self.acquire_runtime_lock(&view.id))
            .transpose()?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if owner_holds_lock && let Some(row) = session::get(&transaction, &view.id)? {
            save_owned(&transaction, &row, view)?;
        } else {
            admit_session(&transaction, view)?;
        }
        transaction.commit()?;
        Ok(())
    }

    /// Publish owner settings and changed observations without replacing other row members.
    pub(in crate::storage) fn event_session_save_owned(
        &mut self,
        view: &HarnessSession,
        client_id: &str,
    ) -> Result<()> {
        self.session_owner(&view.id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let row = session::get(&transaction, &view.id)?.context("session is unavailable")?;
        save_owned(&transaction, &row, view)?;
        transaction.commit()?;
        Ok(())
    }

    /// Rename the current owner's session, checking the generation's original name if supplied.
    pub(in crate::storage) fn event_session_rename(
        &mut self,
        id: &str,
        client_id: &str,
        name: &str,
        expected_name: Option<&str>,
        now_ms: i64,
    ) -> Result<HarnessSession> {
        self.session_owner(id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let mut row = session::get(&transaction, id)?.context("session is unavailable")?;
        ensure!(
            !matches!(&row.parent, SessionParent::Subagent(_)),
            "subagent task names are fixed at admission"
        );
        ensure!(
            expected_name.is_none_or(|expected| expected == row.name),
            "Session name changed during generation"
        );
        session::rename(&transaction, id, name, now_ms)?;
        row.name = name.to_owned();
        row.updated_at_ms = row.updated_at_ms.max(now_ms);
        let view = project(&transaction, row, Some(client_id.to_owned()))?;
        transaction.commit()?;
        Ok(view)
    }

    /// Update an automatically derived name only while its previous value is still eligible.
    pub(in crate::storage) fn event_session_change_automatic_name(
        &mut self,
        id: &str,
        client_id: &str,
        name: &str,
        can_change: impl FnOnce(&str) -> bool,
    ) -> Result<HarnessSession> {
        self.session_owner(id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let mut row = session::get(&transaction, id)?.context("session is unavailable")?;
        if !matches!(&row.parent, SessionParent::Subagent(_)) && can_change(&row.name) {
            session::rename(&transaction, id, name, row.updated_at_ms)?;
            row.name = name.to_owned();
        }
        let view = project(&transaction, row, Some(client_id.to_owned()))?;
        transaction.commit()?;
        Ok(view)
    }

    /// Save or clear the current owner's workflow.
    pub(in crate::storage) fn event_session_task(
        &mut self,
        id: &str,
        client_id: &str,
        task: Option<&Task>,
        now_ms: i64,
    ) -> Result<()> {
        self.session_owner(id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if let Some(task) = task {
            validate_task(&transaction, id, task)?;
        }
        session::set_task(&transaction, id, task, now_ms)?;
        transaction.commit()?;
        Ok(())
    }

    /// Hide a session before cleanup while keeping the runtime lock across both operations.
    pub(in crate::storage) fn event_session_delete(
        &mut self,
        id: &str,
        now_ms: i64,
        cleanup: impl FnOnce() -> Result<()>,
    ) -> Result<()> {
        ensure!(
            !self.session_lock.contains_key(id),
            "cannot delete an owned session"
        );
        let _lock = self.acquire_runtime_lock(id)?;
        session::mark_deleted(&self.connection, id, now_ms)?;
        let has_descendant: bool = self.connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM session WHERE parent_id = ?1)",
            [id],
            |row| row.get(0),
        )?;
        if has_descendant {
            return Ok(());
        }
        cleanup().with_context(|| format!("clean up deleting Harness session {id}"))
    }

    /// Commit the explicitly selected native checkpoint for a rollback or resume repair.
    pub(in crate::storage) fn event_session_resume_checkpoint(
        &mut self,
        id: &str,
        client_id: &str,
        checkpoint: Option<CheckpointId>,
        now_ms: i64,
    ) -> Result<()> {
        self.session_owner(id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        observation::set_checkpoint(&transaction, id, checkpoint, now_ms)?;
        transaction.commit()?;
        Ok(())
    }

    /// Commit configuration and its replay intent under live owner authority.
    pub(in crate::storage) fn event_session_configure(
        &mut self,
        view: &HarnessSession,
        client_id: &str,
        intent: ConfigurationIntent,
        preference: Option<HarnessPreference>,
    ) -> Result<()> {
        self.session_owner(&view.id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        configuration::commit_effect(&transaction, view, intent, preference)?;
        observation::retain(&transaction, view)?;
        transaction.commit()?;
        Ok(())
    }

    /// Replay cross-store settings using a writable settings attachment opened after owner admission.
    pub(in crate::storage) fn event_session_recover_configuration(
        &self,
        id: &str,
        client_id: &str,
        now_ms: i64,
    ) -> Result<bool> {
        self.session_owner(id, client_id)?;
        if configuration::pending_intent(&self.connection, id)?.is_none() {
            return Ok(false);
        }
        let mut connection = crate::storage::database::HistoryConnection::open_attaching(
            &self.data_root,
            crate::storage::preferences::attach_writable,
        )?;
        configuration::recover_effect(&mut connection, &self.data_root, id, now_ms)
    }

    /// Load the current replay intent without opening the writable settings attachment.
    pub(in crate::storage) fn event_session_pending_configuration(
        &self,
        id: &str,
    ) -> Result<Option<ConfigurationIntent>> {
        configuration::pending_intent(&self.connection, id)
    }

    /// Read only the names needed to choose a name for a new fork.
    pub(crate) fn event_fork_names(
        &self,
        workspace: &str,
    ) -> Result<std::collections::HashSet<String>> {
        let workspace = canonical_workspace(workspace);
        let mut statement = self
            .connection
            .prepare_cached("SELECT name FROM session WHERE workspace_path = ?1 AND deleted = 0")?;
        Ok(statement
            .query_map([workspace], |row| row.get(0))?
            .collect::<rusqlite::Result<_>>()?)
    }

    /// Find a checkpoint whose membership the selected native binding must establish.
    pub(crate) fn event_inherited_fork_candidate(
        &self,
        source_id: &str,
        exchange_id: &str,
        turn_id: &str,
        configured_provider: &str,
    ) -> Result<Option<fork::InheritedForkCandidate>> {
        self.read_snapshot(|| {
            fork::inherited_candidate(
                &self.connection,
                source_id,
                exchange_id,
                turn_id,
                configured_provider,
            )
        })
    }

    /// Admit a child from the current committed source boundary.
    ///
    /// The live-head option requires the caller to hold the source controller's idle permit.
    /// Pinned boundaries can proceed while another host owns the source.
    pub(crate) fn event_session_fork(
        &mut self,
        source_id: &str,
        child: &HarnessSession,
        creation: ForkCreation,
        selected_turn: Option<(&str, &str, bool)>,
        reserve_live_head: impl FnOnce() -> Result<()>,
        inherited: Option<InheritedForkCheckpoint<'_>>,
    ) -> Result<HarnessSession> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let has_managed_work: bool = transaction.query_row(
            "SELECT EXISTS (
                 SELECT 1 FROM exchange AS parent
                 JOIN exchange AS child ON child.assigning_exchange_id = parent.id
                 WHERE parent.session_id = ?1 AND child.state IN (0, 1, 2)
             )",
            [source_id],
            |row| row.get(0),
        )?;
        ensure!(
            !has_managed_work,
            "cannot fork while child agents are running; wait for them to finish or interrupt them"
        );
        let boundary = selected_turn.map_or(
            fork::Boundary::Latest,
            |(exchange_id, turn_id, stops_at_compaction)| fork::Boundary::Turn {
                exchange_id,
                turn_id,
                stops_at_compaction,
            },
        );
        let inherited = inherited.map(|point| fork::ResolvedInheritedCheckpoint {
            finish_event_id: point.event_id,
            source_thread_id: point.thread_id,
            checkpoint_id: point.checkpoint_id,
        });
        let mut child = SessionRow::from_session(child, None);
        child.workspace_path = canonical_workspace(&child.workspace_path);
        child.parent = match creation {
            ForkCreation::Fork => SessionParent::Fork(source_id.to_owned()),
            ForkCreation::Aside => SessionParent::Aside(source_id.to_owned()),
            ForkCreation::PlanViewThread => SessionParent::PlanViewThread(source_id.to_owned()),
        };
        let row = fork::admit(
            &transaction,
            &self.objects,
            source_id,
            child,
            boundary,
            inherited,
        )?;
        if row.fork.as_ref().is_some_and(|fork| {
            matches!(&fork.state, Some(session::ForkState::Preparing { point })
                if point.checkpoint_id.is_none())
        }) {
            reserve_live_head()?;
        }
        let view = project(&transaction, row, None)?;
        transaction.commit()?;
        Ok(view)
    }

    /// Publish a selected turn's durable cutoff under the child's current owner.
    pub(crate) fn event_session_advance_fork(
        &mut self,
        id: &str,
        client_id: &str,
        now_ms: i64,
    ) -> Result<HarnessSession> {
        self.session_owner(id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let row = fork::advance_waiting(&transaction, &self.objects, id, now_ms)?;
        let view = project(&transaction, row, Some(client_id.to_owned()))?;
        transaction.commit()?;
        Ok(view)
    }

    /// Commit a native fork result only for the matching saved preparation.
    pub(crate) fn event_session_settle_fork(
        &mut self,
        id: &str,
        client_id: &str,
        point: &ProviderForkPoint,
        outcome: Result<&str, String>,
        now_ms: i64,
    ) -> Result<HarnessSession> {
        self.session_owner(id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let outcome = match outcome {
            Ok(provider_thread_id) => NativeForkOutcome::Ready { provider_thread_id },
            Err(message) => NativeForkOutcome::Failed { message },
        };
        session::settle_native_fork(&transaction, id, point, outcome, now_ms)?;
        let view = load(&transaction, id, Some(client_id.to_owned()))?
            .context("fork child is unavailable")?;
        transaction.commit()?;
        Ok(view)
    }
}

/// Load a stored session projection on an existing read snapshot.
pub(in crate::storage) fn load(
    connection: &Connection,
    id: &str,
    owner: Option<String>,
) -> Result<Option<HarnessSession>> {
    session::get(connection, id)?
        .map(|row| project(connection, row, owner))
        .transpose()
}

/// List active projections without attaching live owner authority.
pub(in crate::storage) fn list_unowned(connection: &Connection) -> Result<Vec<HarnessSession>> {
    session::list(connection, None)?
        .into_iter()
        .map(|row| project(connection, row, None))
        .collect()
}

fn project(
    connection: &Connection,
    row: SessionRow,
    owner: Option<String>,
) -> Result<HarnessSession> {
    if let Some(task) = &row.task {
        validate_task(connection, &row.id, task)?;
    }
    let observations = observation::load(connection, &row.id, owner)?;
    let context = record::inherited_context(connection, &row.id)?;
    Ok(row.into_session(observations, context))
}

fn validate_task(connection: &Connection, id: &str, task: &Task) -> Result<()> {
    use crate::task::WorkflowSnapshot;

    let (task_session, plan_id) = match &task.workflow {
        WorkflowSnapshot::Goal { .. } => return Ok(()),
        WorkflowSnapshot::Plan { plan } => (&plan.artifact.session_id, &plan.artifact.id),
        WorkflowSnapshot::Implement { execution } => {
            (&execution.record.session_id, &execution.record.plan_id)
        }
    };
    ensure!(task_session == id, "active task belongs to another session");
    let plan =
        super::super::plan::get(connection, plan_id)?.context("active task plan is missing")?;
    ensure!(
        plan.session_id == id,
        "active task plan belongs to another session"
    );
    Ok(())
}

fn admit_session(transaction: &Connection, view: &HarnessSession) -> Result<()> {
    let mut row = SessionRow::from_session(view, None);
    row.workspace_path = canonical_workspace(&view.workspace);
    ensure!(
        view.primary_agent_id == HarnessSession::primary_agent_id(&view.id),
        "session primary agent identity does not belong to this session"
    );
    ensure!(
        view.provider_fork_state == crate::session::ProviderForkState::Ready
            && view.purpose == crate::session::SessionPurpose::Conversation
            && view.aside.is_none(),
        "fork creation requires an admitted boundary"
    );
    session::create(transaction, &row)
}

fn save_owned(connection: &Connection, row: &SessionRow, view: &HarnessSession) -> Result<()> {
    configuration::ensure_no_pending_effect(connection, &view.id)?;
    ensure!(
        view.provider == row.provider
            && canonical_workspace(&view.workspace) == row.workspace_path
            && view.primary_agent_id == HarnessSession::primary_agent_id(&view.id),
        "session identity or workspace changed"
    );
    session::set_settings(
        connection,
        &view.id,
        &SessionSettings::from(view),
        view.provider_session_id.as_deref(),
        view.updated_at_ms,
    )?;
    observation::retain(connection, view)
}

fn canonical_workspace(path: &str) -> String {
    dunce::canonicalize(path)
        .ok()
        .and_then(|path| path.into_os_string().into_string().ok())
        .unwrap_or_else(|| path.to_owned())
}
