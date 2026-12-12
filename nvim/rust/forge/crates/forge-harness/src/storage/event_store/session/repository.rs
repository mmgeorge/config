use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    exchange::rollback::ForkCheckpoints,
    session::{ForkCreation, HarnessPreference, HarnessSession, ProviderForkPoint},
    storage::{ListedSession, SqliteStore, configuration::ConfigurationIntent, preferences},
    task::Task,
};

use super::super::{configuration, continuation, fork, fork_lineage, session};
use super::{NativeForkOutcome, SessionParent, SessionRow, SessionSettings, observation, record};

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
                SessionParent::Conversation | SessionParent::Fork(_) | SessionParent::Aside(_)
                    | SessionParent::InlineDiscussion(_)));
            sessions.sort_by_key(|row| std::cmp::Reverse(row.created_at_ms));
            let mut conversation_query = self.connection.prepare_cached(
                "SELECT EXISTS(SELECT 1 FROM exchange
                               WHERE session_id = ?1 AND history_disposition = 0 AND retracted_at_ms IS NULL),
                  (SELECT max(closed_at_ms) FROM exchange WHERE session_id = ?1)",
            )?;
            sessions
                .into_iter()
                .filter_map(|row| {
                    let include = match &row.parent {
                        SessionParent::InlineDiscussion(_) => self.thread_has_opening(&row.id),
                        _ => record::inherited_context(&self.connection, &row.id)
                            .map(|context| !context.background),
                    };
                    match include {
                        Ok(true) => Some(Ok(row)),
                        Ok(false) => None,
                        Err(error) => Some(Err(error)),
                    }
                })
                .map(|row| {
                    let row = row?;
                    let owner = self
                        .session_lock
                        .get(&row.id)
                        .map(|owner| owner.client_id.clone());
                    let (has_conversation, last_exchange_closed_at_ms): (bool, Option<i64>) =
                        conversation_query.query_row([&row.id], |row| Ok((row.get(0)?, row.get(1)?)))?;
                    let has_conversation = match &row.fork {
                        Some(fork) => {
                            has_conversation
                                || fork.source_turn_id.is_some()
                                || fork.copied_native_history
                                || !fork_lineage::inherited_exchange_ids(&self.connection, &row.id)?
                                    .is_empty()
                        }
                        None => has_conversation,
                    };
                    Ok(ListedSession {
                        last_activity_at_ms: last_exchange_closed_at_ms.unwrap_or(row.created_at_ms),
                        artifact_count: counts.get(&row.id).copied().unwrap_or_default(),
                        has_conversation,
                        pinned: pins.contains(&row.id),
                        archived: archives.contains(&row.id),
                        session: project(&self.connection, row, owner)?,
                    })
                })
                .collect()
        })
    }

    /// Read the fork picker's history in transcript order, including retained ancestor rows.
    pub(crate) fn fork_exchanges(&self, id: &str) -> Result<Vec<crate::exchange::Exchange>> {
        use crate::exchange::HistoryDisposition;

        let mut exchanges = Vec::new();
        for (_, exchange) in fork_lineage::inherited_exchanges(&self.connection, id)? {
            exchanges.push(
                self.load_exchange_metadata(&exchange.to_string())?
                    .context("inherited exchange is missing")?,
            );
        }
        exchanges.extend(
            self.list_exchange_metadata(id)?
                .into_iter()
                .filter(|exchange| exchange.disposition() == HistoryDisposition::Current),
        );
        Ok(exchanges)
    }

    /// Check compactions in the conversation that will supply the native copy.
    pub(crate) fn fork_checkpoints(
        &self,
        session: &str,
        exchange: &crate::exchange::Exchange,
        provider: &str,
        capability: &crate::provider::ProviderCapability,
    ) -> Result<ForkCheckpoints> {
        if !capability.native_fork {
            return Ok(ForkCheckpoints::Unavailable(
                "The current provider does not support session fork",
            ));
        }
        let id = fork_lineage::checkpoint_source(&self.connection, session, &exchange.session_id)?;
        if id == exchange.session_id
            && exchange.disposition() != crate::exchange::HistoryDisposition::Current
        {
            return Ok(ForkCheckpoints::Unavailable(
                "Undo removed this checkpoint from the source conversation",
            ));
        }
        let owner = self
            .connection
            .prepare_cached(
                "SELECT provider, provider_thread_id IS NOT NULL FROM session
                 WHERE id = ?1 AND deleted = 0",
            )?
            .query_row([id], |row| {
                Ok((row.get::<_, String>(0)?, row.get::<_, bool>(1)?))
            })
            .optional()?;
        Ok(match owner {
            None => {
                ForkCheckpoints::Unavailable("The session that owns this exchange is unavailable")
            }
            Some((kind, _)) if kind != provider => {
                ForkCheckpoints::Unavailable("This exchange uses a different provider")
            }
            Some((_, false)) => {
                ForkCheckpoints::Unavailable("The selected turn has no recorded provider checkpoint")
            }
            Some((_, true)) => ForkCheckpoints::Available {
                newest_compaction_ms: if capability.conversation_rewind_stops_at_compaction {
                    fork::newest_compaction(&self.connection, id)?
                } else {
                    None
                },
            },
        })
    }

    /// Detect a completed native fork that inherited a provider turn.
    pub(crate) fn event_session_inherited_history(&self, id: &str) -> Result<bool> {
        Ok(self.connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM session JOIN fork ON fork.session_id = session.id
                WHERE session.id = ?1 AND session.deleted = 0 AND fork.state = ?2)",
            rusqlite::params![
                id,
                super::super::state_code::StateCode(record::ForkState::ReadyCopied)
            ],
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
        self.session_owner(id, client_id)?
            .initialize_name(&session.name);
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
        let created = if owner_holds_lock && let Some(row) = session::get(&transaction, &view.id)? {
            save_owned(&transaction, &row, view)?;
            false
        } else {
            ensure!(
                view.purpose == crate::session::SessionPurpose::Conversation,
                "discussion creation requires an opening reservation"
            );
            admit_session(&transaction, view)?;
            true
        };
        transaction.commit()?;
        if created && let Some(owner) = self.session_lock.get(&view.id) {
            owner.initialize_name(&view.name);
        }
        Ok(())
    }

    /// Reserve a fresh discussion and its opening under the same session owner and transaction.
    pub(crate) fn event_standalone_discussion_create(
        &mut self,
        view: &HarnessSession,
        reservation: &crate::storage::thread::Reservation,
    ) -> Result<()> {
        let owner = self
            .session_lock
            .get(&view.id)
            .context("discussion has no owner")?;
        ensure!(
            view.purpose == crate::session::SessionPurpose::InlineDiscussion
                && !view.background
                && view.access.write_access == crate::session::WriteScope::Off,
            "standalone discussion must be read-only and interactive"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        admit_session(&transaction, view)?;
        crate::storage::thread::reserve(
            &transaction,
            &view.id,
            &reservation.scope,
            &reservation.anchor,
            &reservation.opening_input_id,
        )?;
        transaction.commit()?;
        owner.initialize_name(&view.name);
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
        let owner = self.session_owner(id, client_id)?;
        self.connection
            .writer(&self.data_root)?
            .commit_borrowed_then(
                None,
                |transaction| {
                    let mut row =
                        session::get(transaction, id)?.context("session is unavailable")?;
                    ensure!(
                        !matches!(&row.parent, SessionParent::Subagent(_)),
                        "subagent task names are fixed at admission"
                    );
                    ensure!(
                        expected_name.is_none_or(|expected| expected == row.name),
                        "Session name changed during generation"
                    );
                    session::rename(transaction, id, name, now_ms)?;
                    row.name = name.to_owned();
                    row.updated_at_ms = row.updated_at_ms.max(now_ms);
                    project(transaction, row, Some(client_id.to_owned()))
                },
                |view| owner.publish_name(&view.name),
            )
    }

    /// Update an automatically derived name only while its previous value is still eligible.
    pub(crate) fn change_automatic_session_name(
        &self,
        id: &str,
        client_id: &str,
        expected_name: &str,
        name: &str,
        now_ms: i64,
    ) -> Result<(String, i64)> {
        let owner = self.session_owner(id, client_id)?;
        self.connection
            .writer(&self.data_root)?
            .commit_borrowed_then(
                Some(crate::storage::writer::WriteScope::Session(id.to_owned())),
                |transaction| {
                    record::change_automatic_name(transaction, id, expected_name, name, now_ms)
                },
                |(stored_name, _)| owner.publish_name(stored_name),
            )
    }

    /// Commit this session's once-per-turn automatic compaction guard before dispatch.
    pub(crate) fn save_auto_compaction_attempt(
        &mut self,
        id: &str,
        client_id: &str,
        turn_id: &str,
    ) -> Result<()> {
        self.session_owner(id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        observation::set_compaction_attempt(&transaction, id, Some(turn_id))?;
        transaction.commit()?;
        Ok(())
    }

    /// Save a confirmed provider model without reloading the session or its history.
    pub(crate) fn save_resolved_session_model(
        &self,
        id: &str,
        client_id: &str,
        model: Option<&str>,
        now_ms: i64,
    ) -> Result<()> {
        self.session_owner(id, client_id)?;
        if let Some(failure) = self.history_write_failure(id) {
            return Err(failure.into());
        }
        let updated = self.connection.execute(
            "UPDATE session SET settings = json_set(settings, '$.applied.resolved_model', ?2),
                                updated_at_ms = max(updated_at_ms, ?3)
             WHERE id = ?1 AND deleted = 0 AND configuration_operation_json IS NULL",
            params![id, model, now_ms],
        )?;
        ensure!(
            updated == 1,
            "session {id} is unavailable or requires configuration recovery"
        );
        Ok(())
    }

    /// Commit the native capabilities confirmed by the session's provider.
    pub(crate) fn save_session_native_capabilities(
        &self,
        id: &str,
        client_id: &str,
        capability: &forge_provider_api::ProviderCapability,
        now_ms: i64,
    ) -> Result<(String, i64)> {
        self.session_owner(id, client_id)?;
        self.connection.writer(&self.data_root)?.commit_borrowed(
            crate::storage::writer::WriteScope::Session(id.to_owned()),
            |transaction| {
                transaction
                    .query_row(
                        "UPDATE session SET settings = json_set(settings,
                         '$.applied.native_fork', json(?2), '$.applied.native_compact', json(?3)),
                         updated_at_ms = max(updated_at_ms, ?4)
                     WHERE id = ?1 AND deleted = 0 AND configuration_operation_json IS NULL
                     RETURNING name, updated_at_ms",
                        params![
                            id,
                            capability.native_fork.to_string(),
                            capability.native_compact.to_string(),
                            now_ms
                        ],
                        |row| Ok((row.get(0)?, row.get(1)?)),
                    )
                    .optional()?
                    .context("session is unavailable or requires configuration recovery")
            },
        )
    }

    /// Persist the session-owned label, approval timeout, and activity time after an exchange.
    pub(crate) fn save_completed_session_metadata(
        &self,
        id: &str,
        client_id: &str,
        provider_label: &str,
        approval_timeout: crate::session::InputTimeout,
        now_ms: i64,
    ) -> Result<(String, i64)> {
        self.session_owner(id, client_id)?;
        let approval_timeout = serde_json::to_string(&approval_timeout)?;
        self.connection.writer(&self.data_root)?.commit_borrowed(
            crate::storage::writer::WriteScope::Session(id.to_owned()),
            |transaction| {
                transaction
                    .query_row(
                        "UPDATE session SET settings = json_set(settings,
                         '$.applied.provider_label', ?2, '$.applied.approval_timeout', json(?3)),
                         updated_at_ms = max(updated_at_ms, ?4)
                     WHERE id = ?1 AND deleted = 0 AND configuration_operation_json IS NULL
                     RETURNING name, updated_at_ms",
                        params![id, provider_label, approval_timeout, now_ms],
                        |row| Ok((row.get(0)?, row.get(1)?)),
                    )
                    .optional()?
                    .context("session is unavailable or requires configuration recovery")
            },
        )
    }

    /// Bind the first native conversation under the established runtime owner.
    pub(crate) fn bind_initial_native_session(
        &self,
        id: &str,
        client_id: &str,
        native: &forge_provider_api::ProviderSessionId,
        now_ms: i64,
    ) -> Result<()> {
        self.session_owner(id, client_id)?;
        if let Some(failure) = self.history_write_failure(id) {
            return Err(failure.into());
        }
        let changed = self.connection.execute(
            "UPDATE session SET provider_thread_id = ?2, updated_at_ms = max(updated_at_ms, ?3)
             WHERE id = ?1 AND deleted = 0 AND configuration_operation_json IS NULL
               AND (provider_thread_id IS NULL OR provider_thread_id = ?2)",
            params![id, native.as_str(), now_ms],
        )?;
        ensure!(
            changed == 1,
            "session {id} is unavailable or has a different native conversation"
        );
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
        transaction.commit()?;
        Ok(())
    }

    /// Replay cross-store settings using a writable settings attachment opened after owner admission.
    pub(in crate::storage) fn event_session_recover_configuration(
        &self,
        id: &str,
        client_id: &str,
    ) -> Result<bool> {
        self.session_owner(id, client_id)?;
        if configuration::pending_intent(&self.connection, id)?.is_none() {
            return Ok(false);
        }
        let mut connection = crate::storage::database::HistoryConnection::open_attaching(
            &self.data_root,
            crate::storage::preferences::attach_writable,
        )?;
        configuration::recover_effect(&mut connection, &self.data_root, id)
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
    ) -> Result<HarnessSession> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if matches!(creation, ForkCreation::Continuation) {
            // The durable half of "completely idle"; the service checks the live queue and permit.
            // Native forks copy a finished turn's checkpoint, so running child agents never
            // block them; only a continuation needs the whole source to be idle.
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
                "cannot fork to another provider while child agents are running; wait for them to finish or interrupt them"
            );
            ensure!(
                selected_turn.is_none(),
                "a provider continuation selects its latest completed turn"
            );
            ensure!(
                !continuation::source_has_open_exchange(&transaction, source_id)?,
                "cannot fork to another provider while the chat is working; wait for it to finish or stop it"
            );
            ensure!(
                !continuation::source_has_active_check(&transaction, source_id)?,
                "cannot fork to another provider while checks are running; wait for them to finish or cancel them"
            );
        }
        let default_boundary = match &creation {
            ForkCreation::Continuation => fork::Boundary::Continuation,
            ForkCreation::InlineDiscussion {
                native_fork: true,
                stops_at_compaction,
                ..
            } => fork::Boundary::LatestCommitted {
                stops_at_compaction: *stops_at_compaction,
            },
            ForkCreation::InlineDiscussion {
                native_fork: false, ..
            } => fork::Boundary::Fresh,
            ForkCreation::Aside {
                stops_at_compaction,
            }
            | ForkCreation::Fork {
                stops_at_compaction,
            } => fork::Boundary::Latest {
                stops_at_compaction: *stops_at_compaction,
            },
        };
        let boundary = selected_turn.map_or(
            default_boundary,
            |(exchange_id, turn_id, stops_at_compaction)| fork::Boundary::FinishedExchange {
                exchange_id,
                turn_id,
                stops_at_compaction,
            },
        );
        let mut child = SessionRow::from_session(child, None);
        child.workspace_path = canonical_workspace(&child.workspace_path);
        child.parent = match &creation {
            ForkCreation::Fork { .. } | ForkCreation::Continuation => {
                SessionParent::Fork(source_id.to_owned())
            }
            ForkCreation::Aside { .. } => SessionParent::Aside(source_id.to_owned()),
            ForkCreation::InlineDiscussion { .. } => {
                SessionParent::InlineDiscussion(Some(source_id.to_owned()))
            }
        };
        let row = fork::admit(&transaction, source_id, child, boundary)?;
        if let ForkCreation::InlineDiscussion { reservation, .. } = creation {
            crate::storage::thread::reserve(
                &transaction, &row.id, &reservation.scope, &reservation.anchor, &reservation.opening_input_id,
            )?;
        }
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

    /// Publish the selected turn's native boundary under the child's current owner.
    pub(crate) fn event_session_advance_fork(
        &mut self,
        id: &str,
        client_id: &str,
        now_ms: i64,
        stops_at_compaction: bool,
    ) -> Result<HarnessSession> {
        self.session_owner(id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let row = fork::advance_waiting(&transaction, id, now_ms, stops_at_compaction)?;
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
    )
}

fn canonical_workspace(path: &str) -> String {
    dunce::canonicalize(path)
        .ok()
        .and_then(|path| path.into_os_string().into_string().ok())
        .unwrap_or_else(|| path.to_owned())
}
