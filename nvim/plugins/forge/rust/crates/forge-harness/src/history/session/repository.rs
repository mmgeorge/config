use crate::error::{Context, Result, ensure};
use forge_history::fork;
use forge_history::session::{metadata, row::SessionConfiguration};
use rusqlite::{Connection, TransactionBehavior};
use std::path::Path;

use crate::{
    history::{ForkRecord, HistoryStore, ListedSession, preferences},
    protocol::session::SessionScope,
    session_info::{ForkCreation, SessionInfo},
    settings::{PortableSettings, SessionOverrides},
    task::Task,
};

use super::super::{fork_lineage, session};
use super::{SessionParent, SessionRow, SessionSettings, record, resume};

/// Describe the native checkpoints available from one owner in the fork picker.
pub(crate) enum ForkCheckpoints {
    Unavailable(&'static str),
    Available { newest_compaction_ms: Option<i64> },
}

impl ForkCheckpoints {
    /// Get the reason this specific finished turn cannot supply a native fork boundary.
    pub(crate) fn unavailable(&self, turn: &forge_exchange::turn::Turn) -> Option<&'static str> {
        let newest_compaction_ms = match self {
            Self::Unavailable(reason) => return Some(reason),
            Self::Available {
                newest_compaction_ms,
            } => newest_compaction_ms,
        };
        let Some(finished_at) = turn.completed_at_ms() else {
            return Some("The selected turn has not finished");
        };
        if turn.provider_boundary().is_none() {
            return Some("The selected turn has no recorded provider checkpoint");
        }
        if newest_compaction_ms.is_some_and(|time| time >= finished_at) {
            return Some("The provider cannot fork before its context was compacted");
        }
        None
    }
}

/// Session metadata and settings at startup.
pub(crate) struct SessionMetadata {
    /// Session and its runtime identity.
    pub(crate) session: SessionInfo,
    /// Explicit portable settings for this session.
    pub(crate) overrides: Option<crate::settings::PortableSettings>,
    /// Repository last recorded for the conversation.
    pub(crate) repository_id: Option<String>,
    /// Whether the transcript starts with this conversation.
    pub(crate) root_history: bool,
    /// Current question revision.
    pub(crate) question_revision: u64,
}

impl SessionMetadata {
    /// Assemble the opening metadata before the session has a saved row.
    pub(crate) fn new(
        session: SessionInfo,
        overrides: Option<crate::settings::PortableSettings>,
        root_history: bool,
    ) -> Self {
        Self {
            session,
            overrides,
            repository_id: None,
            root_history,
            question_revision: 0,
        }
    }
}

/// Default selection learns the lease key from the row. Recheck under the lease
/// if another connection committed between choosing the row and taking ownership.
pub(crate) fn acquire_latest_session(
    store: &mut HistoryStore,
    workspace: &str,
    provider: &str,
    client_id: &str,
) -> Result<Option<SessionMetadata>> {
    let version = store.connection.data_version()?;
    let selected = store.read_snapshot(|| {
        session::latest_session(&store.connection, &canonical_workspace(workspace), provider)?
            .map(|(row, revision)| open_metadata(store, row, revision, client_id))
            .transpose()
    })?;
    let Some(selected) = selected else {
        return Ok(None);
    };
    let id = &selected.session.id;
    store.lock_session(id, client_id)?;
    let current = store.connection.data_version()?;
    if version != current {
        return acquire_session_settings(store, id, client_id).map(Some);
    }
    store.session_lease(id, client_id)?
        .initialize_name(&selected.session.name);
    Ok(Some(selected))
}

fn open_metadata(
    store: &HistoryStore,
    mut row: SessionRow,
    question_revision: u64,
    client_id: &str,
) -> Result<SessionMetadata> {
    let root_history = row.parent.history_source().is_none();
    let overrides = row.settings.overrides.take();
    let repository_id = row.repository_id.take();
    let session = load_session_row(&store.connection, row, Some(client_id.to_owned()))?;
    Ok(SessionMetadata {
        session,
        overrides,
        repository_id,
        root_history,
        question_revision,
    })
}

/// List the sessions a user resumes or switches to, newest created first.
///
/// The forked sessions that answer plan review questions are internal until they have
/// an opening message, so they never appear beside the conversations they serve.
pub(crate) fn list_user_session(
    store: &HistoryStore,
    scope: SessionScope,
    workspace: &Path,
) -> Result<Vec<ListedSession>> {
    // Resolve the requested scope before loading any saved conversations.
    let (worktree, repository) = match scope {
        SessionScope::Worktree => {
            let path = match crate::workspace::resolve(workspace)? {
                crate::workspace::WorkspaceKind::Git(path)
                | crate::workspace::WorkspaceKind::Untracked(path) => path,
            };
            (Some(canonical_workspace(&path.to_string_lossy())), None)
        }
        SessionScope::Repo => {
            let Some(repository) = worktree_repository_id(workspace)? else {
                return Ok(Vec::new());
            };
            (None, Some(repository))
        }
        SessionScope::All => (None, None),
    };
    // Skip out-of-scope rows before loading conversation activity and plan metadata.
    let pins = preferences::SessionListPreference::Pinned.load(&store.data_root)?;
    let archives = preferences::SessionListPreference::Archived.load(&store.data_root)?;
    store.read_snapshot(|| {
        let counts = forge_history::plan::record::counts(&store.connection)?;
        let mut sessions = session::list(&store.connection, worktree.as_deref())?;
        if let Some(repository) = repository.as_deref() {
            sessions.retain(|row| row.repository_id.as_deref() == Some(repository));
        }
        sessions.sort_by_key(|row| std::cmp::Reverse(row.created_at_ms));
        let mut activity_query = metadata::SessionActivity::prepare(&store.connection)?;
        sessions
            .into_iter()
            .filter_map(|row| {
                if !matches!(&row.parent, SessionParent::InlineDiscussion(_)) {
                    return Some(Ok(row));
                }
                match crate::history::thread::has_opening(store, &row.id) {
                    Ok(opened) => opened.then_some(Ok(row)),
                    Err(error) => Some(Err(error)),
                }
            })
            .map(|row| {
                let row = row?;
                let client_id = store
                    .session_leases
                    .get(&row.id)
                    .map(|lease| lease.client_id.clone());
                let (has_content, last_exchange_closed_at_ms): (bool, Option<i64>) =
                    activity_query.get(&row.id)?;
                let has_content = has_content
                    || row.source_turn_id.is_some()
                    || (row.parent.history_source().is_some()
                        && !fork_lineage::inherited_exchange_window(
                            &store.connection,
                            &row.id,
                            None,
                            1,
                        )?
                        .is_empty());
                Ok(ListedSession {
                    last_activity_at_ms: last_exchange_closed_at_ms
                        .unwrap_or(row.created_at_ms),
                    artifact_count: counts.get(&row.id).copied().unwrap_or_default(),
                    has_content,
                    pinned: pins.contains(&row.id),
                    archived: archives.contains(&row.id),
                    session: load_session_row(&store.connection, row, client_id)?,
                })
            })
            .collect()
    })
}

/// Read the fork picker's history in transcript order, including retained ancestor rows.
pub(crate) fn fork_exchanges(store: &HistoryStore, id: &str) -> Result<Vec<forge_exchange::Exchange>> {
    use forge_exchange::HistoryDisposition;

    let mut exchanges = Vec::new();
    for (_, exchange) in fork_lineage::inherited_exchanges(&store.connection, id)? {
        exchanges.push(
            store.load_exchange_metadata(&exchange.to_string())?
                .context("inherited exchange is missing")?,
        );
    }
    exchanges.extend(
        store.list_exchange(id)?
            .into_iter()
            .filter(|exchange| exchange.disposition() == HistoryDisposition::Current),
    );
    Ok(exchanges)
}

/// Check compactions in the conversation that will supply the native copy.
pub(crate) fn fork_checkpoints(
    store: &HistoryStore,
    session: &str,
    exchange: &forge_exchange::Exchange,
    provider: &str,
    capability: &forge_provider_api::ProviderCapability,
) -> Result<ForkCheckpoints> {
    if !capability.native_fork {
        return Ok(ForkCheckpoints::Unavailable(
            "The current provider does not support session fork",
        ));
    }
    let id = fork_lineage::checkpoint_source(&store.connection, session, &exchange.session_id)?;
    if id != session {
        return Ok(ForkCheckpoints::Unavailable(
            "This exchange has no checkpoint in the source provider conversation",
        ));
    }
    if id == exchange.session_id
        && exchange.disposition() != forge_exchange::HistoryDisposition::Current
    {
        return Ok(ForkCheckpoints::Unavailable(
            "Undo removed this checkpoint from the source conversation",
        ));
    }
    let binding = metadata::provider_binding(&store.connection, id)?;
    Ok(match binding {
        None => {
            ForkCheckpoints::Unavailable("The session that owns this exchange is unavailable")
        }
        Some((kind, _)) if kind != provider => {
            ForkCheckpoints::Unavailable("This exchange uses a different provider")
        }
        Some((_, false)) => ForkCheckpoints::Unavailable(
            "The selected turn has no recorded provider checkpoint",
        ),
        Some((_, true)) => ForkCheckpoints::Available {
            newest_compaction_ms: if capability.thread_rewind_stops_at_compaction {
                fork::newest_compaction(&store.connection, id)?
            } else {
                None
            },
        },
    })
}

/// Detect a completed native fork that inherited a provider turn.
pub(crate) fn has_inherited_history(store: &HistoryStore, id: &str) -> Result<bool> {
    metadata::inherited_history(&store.connection, id).map_err(crate::HarnessError::from)
}

/// Acquire the session's file lock and load its saved settings.
pub(crate) fn acquire_session_settings(
    store: &mut HistoryStore,
    id: &str,
    client_id: &str,
) -> Result<SessionMetadata> {
    let lease = crate::history::session_lease::acquire_new_session_lease(store, id, client_id)?;
    let selected = crate::error::SessionNotFoundError::require(
        store.read_snapshot(|| {
            forge_history::session::row::for_open::<Task, SessionSettings>(
                &store.connection,
                id,
            )?
            .map(|(row, revision)| open_metadata(store, row, revision, client_id))
            .transpose()
        })?,
        id,
    )?;
    if let Some(lease) = lease {
        store.session_leases
            .insert(id.to_owned(), std::sync::Arc::new(lease));
    }
    store.session_lease(id, client_id)?
        .initialize_name(&selected.session.name);
    Ok(selected)
}

/// Move an explicitly resumed conversation under its exclusive session lease.
/// Keep the original workspace for the provider until the next exchange starts.
pub(crate) fn resume_workspace(
    store: &mut HistoryStore,
    view: &SessionInfo,
    client_id: &str,
    previous: &str,
    repository: Option<&str>,
) -> Result<()> {
    store.session_lease(&view.id, client_id)?;
    let transaction = store
        .connection
        .transaction_with_behavior(TransactionBehavior::Immediate)?;
    let mut row = session::get(&transaction, &view.id)?.context("session not found")?;
    ensure!(
        row.workspace_path == previous,
        "session changed during resume"
    );
    let mut settings = SessionSettings::from(view);
    settings.overrides =
        row.settings.overrides.take().map(|settings| {
            crate::settings::SessionOverrides::read(settings).for_destination()
        });
    forge_history::session::row::move_workspace(
        &transaction,
        &view.id,
        &view.workspace,
        repository,
        &settings,
    )?;
    if row.task.is_some() && view.active_task.is_none() {
        session::set_task(&transaction, &view.id, None, view.updated_at_ms)?;
    }
    row.workspace_path.clone_from(&view.workspace);
    save_session_settings(&transaction, &row, view)?;
    transaction.commit()?;
    store.refresh_session_cache(&view.id)
}

/// Cache the workspace and repository for the first exchange of a new session.
pub(crate) fn cache_new_exchange_origin(store: &mut HistoryStore, session: &SessionInfo) -> Result<()> {
    let workspace = canonical_workspace(&session.workspace);
    let repository = forge_history::session::row::repository_id(&workspace)?;
    store.exchange_origin = Some((
        session.id.clone(),
        forge_history::exchange::start::ExchangeOrigin {
            workspace,
            repository,
            previous_workspace: None,
        },
    ));
    Ok(())
}

/// Insert a new session while the requesting client holds its lease.
pub(crate) fn insert_session(store: &HistoryStore, session: &SessionInfo, client_id: &str) -> Result<()> {
    let lease = store.session_lease(&session.id, client_id)?;
    let transaction = store.connection.unchecked_transaction()?;
    admit_session(&transaction, session)?;
    transaction.commit()?;
    lease.initialize_name(&session.name);
    Ok(())
}

/// Cache the session's exchange origin and return its previous workspace, if moved.
pub(crate) fn load_exchange_origin(store: &mut HistoryStore, id: &str) -> Result<Option<String>> {
    let origin = forge_history::exchange::start::ExchangeOrigin::load(&store.connection, id)?;
    let previous = origin.previous_workspace.clone();
    store.exchange_origin = Some((id.to_owned(), origin));
    Ok(previous)
}

/// Save a fresh discussion and its opening together while holding the session lease.
pub(crate) fn create_standalone_discussion(
    store: &mut HistoryStore,
    view: &SessionInfo,
    reservation: &crate::history::thread::Reservation,
) -> Result<()> {
    let lease = store
        .session_leases
        .get(&view.id)
        .context("discussion has no owner")?;
    ensure!(
        view.purpose == crate::session_info::SessionPurpose::InlineDiscussion
            && view.access.write_access == forge_provider_api::access::WriteScope::Off,
        "standalone discussion must be read-only and interactive"
    );
    let transaction = store
        .connection
        .transaction_with_behavior(TransactionBehavior::Immediate)?;
    admit_session(&transaction, view)?;
    crate::history::thread::reserve(
        &transaction,
        &view.id,
        &reservation.scope,
        &reservation.anchor,
        &reservation.opening_input_id,
    )?;
    transaction.commit()?;
    lease.initialize_name(&view.name);
    Ok(())
}

/// Save session metadata while the requesting client holds the session lease.
pub(crate) fn save_leased_session(
    store: &mut HistoryStore,
    view: &SessionInfo,
    client_id: &str,
) -> Result<()> {
    save_configured_session(store, view, client_id, None)
}

/// Save session metadata and merge explicit session overrides in one transaction.
pub(crate) fn save_configured_session(
    store: &mut HistoryStore,
    view: &SessionInfo,
    client_id: &str,
    overrides: Option<&PortableSettings>,
) -> Result<()> {
    store.session_lease(&view.id, client_id)?;
    let transaction = store
        .connection
        .transaction_with_behavior(TransactionBehavior::Immediate)?;
    let row = session::get(&transaction, &view.id)?.context("session is unavailable")?;
    save_session_settings(&transaction, &row, view)?;
    if let Some(patch) = overrides {
        let previous = row.settings.overrides.unwrap_or_default();
        let layer = SessionOverrides::patch(previous, patch);
        layer.validate_layer()?;
        session::set_settings_overrides(&transaction, &view.id, &layer)?;
    }
    transaction.commit()?;
    store.refresh_session_cache(&view.id)
}

/// Rename the leased session if its current name matches the optional expected name.
pub(in crate::history) fn rename_session(
    store: &mut HistoryStore,
    id: &str,
    client_id: &str,
    name: &str,
    expected_name: Option<&str>,
    opening_exchange_id: Option<&str>,
    now_ms: i64,
) -> Result<SessionInfo> {
    let lease = store.session_lease(id, client_id)?;
    store.writer()?
        .commit_then(
            None,
            |transaction| {
                let mut row =
                    session::get(transaction, id)?.context("session is unavailable")?;
                forge_history::ensure!(
                    expected_name.is_none_or(|expected| expected == row.name),
                    "Session name changed during generation"
                );
                session::rename(
                    transaction,
                    id,
                    name,
                    expected_name,
                    opening_exchange_id,
                    now_ms,
                )?;
                row.name = name.to_owned();
                row.updated_at_ms = row.updated_at_ms.max(now_ms);
                load_session_row(transaction, row, Some(client_id.to_owned()))
                    .map_err(forge_history::StorageError::from)
            },
            |view| lease.cache_name(&view.name),
        )
        .map_err(crate::HarnessError::from)
}

/// Clear the retracted exchange's automatic title while preserving explicit renames.
pub(crate) fn release_automatic_session_name(
    store: &HistoryStore,
    id: &str,
    client_id: &str,
    opening_exchange_id: &str,
    now_ms: i64,
) -> Result<Option<i64>> {
    let lease = store.session_lease(id, client_id)?;
    store.writer()?
        .commit_then(
            Some(id),
            |transaction| {
                record::release_automatic_name(transaction, id, opening_exchange_id, now_ms)
            },
            |updated| {
                if updated.is_some() {
                    lease.cache_name("");
                }
            },
        )
        .map_err(crate::HarnessError::from)
}

/// Save a confirmed provider model without reloading the session or its history.
pub(crate) fn save_resolved_session_model(
    store: &HistoryStore,
    id: &str,
    client_id: &str,
    model: Option<&str>,
    now_ms: i64,
) -> Result<()> {
    store.session_lease(id, client_id)?;
    if let Some(failure) = store.history_write_failure(id) {
        return Err(failure.into());
    }
    metadata::save_resolved_model(&store.connection, id, model, now_ms)
        .map_err(crate::HarnessError::from)
}

/// Commit the native capabilities confirmed by the session's provider.
pub(crate) fn save_session_native_capabilities(
    store: &HistoryStore,
    id: &str,
    client_id: &str,
    capability: &forge_provider_api::ProviderCapability,
    now_ms: i64,
) -> Result<(String, i64)> {
    store.session_lease(id, client_id)?;
    store.writer()?
        .commit_session(id, |transaction| {
            metadata::save_native_capabilities(transaction, id, capability, now_ms)
        })
        .map_err(crate::HarnessError::from)
}

/// Persist the session-owned label, approval timeout, and activity time after an exchange.
pub(crate) fn save_completed_session_metadata(
    store: &HistoryStore,
    id: &str,
    client_id: &str,
    provider_label: &str,
    approval_timeout: forge_protocol::timeout::InputTimeout,
    now_ms: i64,
) -> Result<(String, i64)> {
    store.session_lease(id, client_id)?;
    let approval_timeout = serde_json::to_string(&approval_timeout)?;
    store.writer()?
        .commit_session(id, |transaction| {
            metadata::save_final_settings(
                transaction,
                id,
                provider_label,
                &approval_timeout,
                now_ms,
            )
        })
        .map_err(crate::HarnessError::from)
}

/// Save the first provider thread for the leased session.
pub(crate) fn bind_initial_native_session(
    store: &HistoryStore,
    id: &str,
    client_id: &str,
    native: &forge_provider_api::ProviderSessionId,
    now_ms: i64,
) -> Result<()> {
    store.session_lease(id, client_id)?;
    if let Some(failure) = store.history_write_failure(id) {
        return Err(failure.into());
    }
    metadata::bind_initial(&store.connection, id, native, now_ms)
        .map_err(crate::HarnessError::from)
}

/// Read the source and pin its checkpoint while the child is still provisional.
pub(crate) fn select_session_fork(
    store: &HistoryStore,
    source_id: &str,
    child: &SessionInfo,
    creation: &ForkCreation,
    selected: Option<fork::Boundary<'_>>,
    checkpoint: Option<&forge_history::fork::ForkCheckpoint>,
) -> Result<ForkRecord> {
    store.read_snapshot(|| {
        select_fork(
            &store.connection,
            source_id,
            child,
            creation,
            selected,
            checkpoint,
        )
    })
}

/// Publish the completed child and any discussion reservation in one transaction.
pub(crate) fn commit_session_fork(
    store: &mut HistoryStore,
    fork: ForkRecord,
    creation: ForkCreation,
    native_id: Option<&str>,
) -> Result<String> {
    let transaction = store
        .connection
        .transaction_with_behavior(TransactionBehavior::Immediate)?;
    let row = fork::commit(&transaction, fork, native_id)?;
    reserve_fork_discussion(&transaction, &row.id, creation)?;
    transaction.commit()?;
    Ok(row.id)
}

/// Save a reserved interactive fork while holding its session lease.
pub(crate) fn commit_fork(
    store: &mut HistoryStore,
    mut fork: ForkRecord,
    creation: ForkCreation,
    session: &SessionInfo,
    client_id: &str,
) -> Result<()> {
    let lease = store.session_lease(&session.id, client_id)?.clone();
    let mut settings = SessionSettings::from(session);
    settings.inherit(fork.child.settings.overrides());
    fork.child.settings = settings;
    let id =
        commit_session_fork(store, fork, creation, session.provider_session_id.as_deref())?;
    ensure!(
        id == session.id,
        "committed fork belongs to another session"
    );
    lease.initialize_name(&session.name);
    Ok(())
}

/// Fork to another provider after checking that the source has no live work.
pub(crate) fn create_cross_provider_fork(
    store: &mut HistoryStore,
    source_id: &str,
    child: &SessionInfo,
) -> Result<()> {
    let mut detached_source_lease = None;
    let source_locked_elsewhere = if let Some(cache) = store.existing_session_cache(source_id)? {
        ensure!(
            !cache.has_open_exchange(None)?,
            "cannot fork to another provider while the chat is working; wait for it to finish or stop it"
        );
        false
    } else {
        match crate::history::session_lease::lock_session_file(store, source_id) {
            Ok(lease) => {
                detached_source_lease = Some(lease);
                false
            }
            Err(crate::HarnessError::SessionLeaseConflictError(_)) => true,
            Err(error) => return Err(error),
        }
    };
    let transaction = store
        .connection
        .transaction_with_behavior(TransactionBehavior::Immediate)?;
    if source_locked_elsewhere {
        ensure!(
            !fork::source_has_open_exchange(&transaction, source_id)?,
            "cannot fork to another provider while the chat is working; wait for it to finish or stop it"
        );
        ensure!(
            !fork::source_has_active_check(&transaction, source_id)?,
            "cannot fork to another provider while checks are running; wait for them to finish or cancel them"
        );
    }
    let fork = select_fork(
        &transaction,
        source_id,
        child,
        &ForkCreation::CrossProvider,
        None,
        None,
    )?;
    fork::commit(&transaction, fork, None)?;
    transaction.commit()?;
    drop(detached_source_lease);
    Ok(())
}

fn select_fork(
    connection: &Connection,
    source_id: &str,
    child: &SessionInfo,
    creation: &ForkCreation,
    selected: Option<fork::Boundary<'_>>,
    checkpoint: Option<&forge_history::fork::ForkCheckpoint>,
) -> Result<ForkRecord> {
    let default_boundary = match creation {
        ForkCreation::CrossProvider => fork::Boundary::CrossProvider,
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
    let boundary = match checkpoint {
        Some(checkpoint) => fork::Boundary::Checkpoint(checkpoint),
        None => selected.unwrap_or(default_boundary),
    };
    let mut child = super::to_row(child);
    child.workspace_path = canonical_workspace(&child.workspace_path);
    child.parent = match creation {
        ForkCreation::Fork { .. } | ForkCreation::CrossProvider => {
            SessionParent::Fork(source_id.to_owned())
        }
        ForkCreation::Aside { .. } => SessionParent::Aside(source_id.to_owned()),
        ForkCreation::InlineDiscussion { .. } => {
            SessionParent::InlineDiscussion(Some(source_id.to_owned()))
        }
    };
    let mut fork = fork::select_fork(connection, source_id, child, boundary)?;
    let overrides = fork
        .child
        .settings
        .overrides()
        .map(|layer| crate::settings::SessionOverrides::read(layer).for_fork());
    fork.child.settings.inherit(overrides);
    Ok(fork)
}

fn reserve_fork_discussion(
    connection: &rusqlite::Transaction<'_>,
    child: &str,
    creation: ForkCreation,
) -> Result<()> {
    if let ForkCreation::InlineDiscussion { reservation, .. } = creation {
        crate::history::thread::reserve(
            connection,
            child,
            &reservation.scope,
            &reservation.anchor,
            &reservation.opening_input_id,
        )?;
    }
    Ok(())
}

/// Load a saved session on an existing read snapshot.
pub(in crate::history) fn load(
    connection: &Connection,
    id: &str,
    client_id: Option<String>,
) -> Result<Option<SessionInfo>> {
    session::get(connection, id)?
        .map(|row| load_session_row(connection, row, client_id))
        .transpose()
}

/// List active sessions from history for read-only inspection.
pub(in crate::history) fn list_saved_sessions(connection: &Connection) -> Result<Vec<SessionInfo>> {
    session::list(connection, None)?
        .into_iter()
        .map(|row| load_session_row(connection, row, None))
        .collect()
}

pub(in crate::history) fn load_session_row(
    connection: &Connection,
    row: SessionRow,
    client_id: Option<String>,
) -> Result<SessionInfo> {
    if let Some(task) = &row.task {
        validate_task(connection, &row.id, task)?;
    }
    let checkpoint =
        resume::resolve_checkpoint(connection, &row.id, row.provider_resume_json.as_deref())?;
    let aside = record::aside_origin(connection, &row.id, row.parent.clone())?;
    Ok(super::from_row(row, client_id, checkpoint, aside))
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
    let plan = forge_history::plan::record::metadata(connection, plan_id)?
        .context("active task plan is missing")?;
    ensure!(
        plan.session_id == id,
        "active task plan belongs to another session"
    );
    Ok(())
}

pub(in crate::history) fn admit_session(transaction: &Connection, view: &SessionInfo) -> Result<()> {
    let mut row = super::to_row(view);
    row.workspace_path = canonical_workspace(&view.workspace);
    ensure!(
        view.primary_agent_id == forge_thread_identity::primary_agent_id(&view.id),
        "session primary agent identity does not belong to this session"
    );
    ensure!(
        view.aside.is_none(),
        "fork creation requires an admitted boundary"
    );
    session::create(transaction, &row).map_err(crate::HarnessError::from)
}

pub(in crate::history) fn save_session_settings(
    connection: &Connection,
    row: &SessionRow,
    view: &SessionInfo,
) -> Result<()> {
    ensure!(
        view.provider == row.provider
            && canonical_workspace(&view.workspace) == row.workspace_path
            && view.primary_agent_id == forge_thread_identity::primary_agent_id(&view.id),
        "session identity or workspace changed"
    );
    session::set_settings(
        connection,
        &view.id,
        &SessionSettings::from(view),
        view.provider_session_id.as_deref(),
        view.updated_at_ms,
    )
    .map_err(crate::HarnessError::from)
}

/// Discover the shared repository identity for an existing Git worktree.
fn worktree_repository_id(workspace: &Path) -> Result<Option<String>> {
    if !workspace.is_dir() {
        return Ok(None);
    }
    Ok(forge_git::discover_identity(workspace)?
        .filter(|identity| identity.worktree_root.is_some())
        .map(|identity| hex::encode(identity.common_directory.to_string_lossy().as_bytes())))
}

pub(in crate::history) fn canonical_workspace(path: &str) -> String {
    dunce::canonicalize(path)
        .ok()
        .and_then(|path| path.into_os_string().into_string().ok())
        .unwrap_or_else(|| path.to_owned())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::history::HistoryStore;
    use crate::history::test::session;

    /// A failed claim leaves the lease free. A stale release cannot revoke its successor.
    #[test]
    fn session_lease_survives_failed_claims_and_stale_releases() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = HistoryStore::open(root.path())?;
        assert!(
            acquire_session_settings(&mut store, "session", "previous")
                .is_err()
        );
        let mut saved = session("session", "workspace");
        saved.provider_session_id = Some("native-history".into());
        store.save_session(&saved)?;
        let mut current = acquire_session_settings(&mut store, "session", "current")?
            .session;
        assert_eq!(current.lease_owner.as_deref(), Some("current"));
        let mut other = HistoryStore::open(root.path())?;
        assert!(
            acquire_session_settings(&mut other, "session", "competitor")
                .is_err()
        );
        assert!(store.release_session_lease("session", "previous").is_err());
        assert!(save_leased_session(&mut store, &current, "previous").is_err());
        assert!(store.delete_session("session").is_err());
        current.model = "updated".into();
        save_leased_session(&mut store, &current, "current")?;
        store.release_session_lease("session", "current")?;
        acquire_session_settings(&mut other, "session", "successor")?;
        assert!(save_leased_session(&mut store, &current, "current").is_err());
        other.release_session_lease("session", "successor")?;
        drop(other);
        drop(store);

        let reopened = HistoryStore::open(root.path())?;
        let resumed = reopened.load_session("session")?.unwrap();
        assert_eq!(resumed.model, "updated");
        assert_eq!(
            resumed.provider_session_id.as_deref(),
            Some("native-history")
        );
        assert_eq!(reopened.list_session(None)?.len(), 1);
        Ok(())
    }

    /// A configuration save merges explicit overrides, and a fork inherits only those overrides.
    #[test]
    fn configured_session_save_merges_overrides_that_forks_inherit() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = HistoryStore::open(root.path())?;
        let mut source = session("source", "workspace");
        store.save_session(&source)?;
        // Earlier hosts stored tool and timeout overrides alongside display preferences.
        let previous = PortableSettings {
            show_transcript_guides: Some(false),
            lsp_tools: Some(false),
            approval_timeout: Some(Default::default()),
            ..Default::default()
        };
        let transaction = store.connection.transaction()?;
        super::super::set_settings_overrides(&transaction, "source", &previous)?;
        transaction.commit()?;
        store.lock_session("source", "client")?;

        source.model = "orchard".into();
        let patch = PortableSettings {
            show_exchange_timestamps: Some(true),
            ..Default::default()
        };
        save_configured_session(&mut store, &source, "client", Some(&patch))?;
        assert_eq!(store.load_session("source")?.unwrap().model, "orchard");

        let mut child = super::super::to_row(&session("child", "workspace"));
        child.parent = SessionParent::Aside("source".into());
        let transaction = store.connection.transaction()?;
        let fork = forge_history::fork::select_fork(
            &transaction,
            "source",
            child,
            forge_history::fork::Boundary::Fresh,
        )?;
        forge_history::fork::commit(&transaction, fork, None)?;
        transaction.commit()?;
        assert_eq!(
            super::super::settings_overrides(&store.connection, "child")?,
            Some(PortableSettings {
                show_transcript_guides: Some(false),
                show_exchange_timestamps: Some(true),
                ..Default::default()
            })
        );
        Ok(())
    }
}
