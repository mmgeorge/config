use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, Row, params};
use serde::{Deserialize, Serialize, de::DeserializeOwned};

use crate::{
    provider::ServiceTier,
    session::{
        AccessPolicy, ApprovalMode, AutoCompaction, CheckShell, ContextUsage, HarnessSession,
        InputTimeout, PlanExecutor, ProviderForkPoint, ProviderForkState, SessionPurpose,
    },
    settings::{PortableSettings, SettingsApplication},
    task::Task,
};

use super::{lineage, turn};

pub(in crate::storage) mod observation;
pub(super) mod record;
mod repository;
pub(crate) use repository::InheritedForkCheckpoint;
pub(in crate::storage) use repository::{list_unowned, load as load_projection};

const COLUMNS: &str = "id, workspace_path, name, session_type, parent_id,
    task, provider, provider_thread_id, settings, deleted, created_at_ms, updated_at_ms";

use record::ForkRecord;
pub(super) use record::SessionParent;

/// Project a pending turn selection or its native preparation for operational callers.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(super) enum ForkState {
    WaitingForTurn {
        turn_id: String,
    },
    TurnUnavailable {
        turn_id: String,
        message: String,
    },
    Preparing {
        point: ProviderForkPoint,
    },
    Failed {
        point: ProviderForkPoint,
        message: String,
    },
}

/// Retain the immediate parent, inclusive history cutoff, and preparation independently.
#[derive(Clone, Debug)]
pub(super) struct ForkLineage {
    pub(super) parent_id: String,
    pub(super) event_id: Option<i64>,
    pub(super) state: Option<ForkState>,
}

/// Persist the selected settings and last applied provider configuration.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(super) struct SessionSettings {
    applied: AppliedSessionSettings,
    overrides: Option<PortableSettings>,
    application: Option<SettingsApplication>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
struct AppliedSessionSettings {
    auto_compaction: AutoCompaction,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    git_checkpoints_disabled: bool,
    model: String,
    model_label: Option<String>,
    provider_label: String,
    resolved_model: Option<String>,
    effort: String,
    plan_executor: PlanExecutor,
    plan_compact: bool,
    approval_timeout: InputTimeout,
    tool_timeout: InputTimeout,
    context_window: Option<String>,
    service_tier: ServiceTier,
    access: AccessPolicy,
    shell: CheckShell,
    approval_mode: ApprovalMode,
    native_fork: bool,
    native_compact: bool,
}

impl From<&HarnessSession> for SessionSettings {
    fn from(session: &HarnessSession) -> Self {
        Self {
            applied: AppliedSessionSettings::from(session),
            overrides: None,
            application: None,
        }
    }
}

impl From<&HarnessSession> for AppliedSessionSettings {
    fn from(session: &HarnessSession) -> Self {
        Self {
            auto_compaction: session.auto_compaction.clone(),
            git_checkpoints_disabled: session.git_checkpoints_disabled,
            model: session.model.clone(),
            model_label: session.model_label.clone(),
            provider_label: session.provider_label.clone(),
            resolved_model: session.resolved_model.clone(),
            effort: session.effort.clone(),
            plan_executor: session.plan_executor.clone(),
            plan_compact: session.plan_compact,
            approval_timeout: session.approval_timeout,
            tool_timeout: session.tool_timeout,
            context_window: session.context_window.clone(),
            service_tier: session.service_tier,
            access: session.access.clone(),
            shell: session.shell,
            approval_mode: session.approval_mode,
            native_fork: session.native_fork,
            native_compact: session.native_compact,
        }
    }
}

/// Session metadata for resume, selectors, and lineage reads.
#[derive(Clone, Debug)]
pub(super) struct SessionRow {
    pub(super) id: String,
    pub(super) workspace_path: String,
    pub(super) name: String,
    pub(super) parent: SessionParent,
    pub(super) fork: Option<ForkLineage>,
    pub(super) task: Option<Task>,
    pub(super) provider: String,
    pub(super) provider_thread_id: Option<String>,
    pub(super) settings: SessionSettings,
    pub(super) deleted: bool,
    pub(super) created_at_ms: i64,
    pub(super) updated_at_ms: i64,
}

/// Supply owner-local state and observations obtained outside the session row.
#[derive(Default)]
pub(super) struct SessionObservations {
    pub(super) lease_owner: Option<String>,
    pub(super) provider_checkpoint_id: Option<String>,
    pub(super) context_usage: Option<ContextUsage>,
    pub(super) last_compaction_turn: Option<String>,
}

/// Commit the outcome of a provider-native fork.
pub(super) enum NativeForkOutcome<'outcome> {
    Ready { provider_thread_id: &'outcome str },
    Failed { message: String },
}

impl SessionRow {
    /// Capture an independent managed conversation under the root's agent tree.
    pub(super) fn managed_child(
        root: &Self,
        spawning_session_id: &str,
        agent: &crate::agent::Agent,
    ) -> Result<Self> {
        let selection = agent
            .selection
            .as_ref()
            .context("managed child has no provider selection")?;
        let mut settings = root.settings.clone();
        settings.overrides = None;
        settings.application = None;
        settings.applied.git_checkpoints_disabled = true;
        settings.applied.model = selection.model.clone();
        settings.applied.model_label = None;
        settings.applied.provider_label = selection.provider.as_str().to_owned();
        settings.applied.resolved_model = None;
        settings.applied.effort = selection.reasoning_effort.clone();
        settings.applied.context_window = selection.context_window.clone();
        settings.applied.service_tier = selection.service_tier.clone();
        settings.applied.access = selection.access.clone();
        settings.applied.approval_mode = selection.approval_mode;
        Ok(Self {
            id: agent.id.clone(),
            workspace_path: root.workspace_path.clone(),
            name: agent.task_name.clone(),
            parent: SessionParent::Subagent(spawning_session_id.to_owned()),
            fork: None,
            task: None,
            provider: selection.provider.as_str().to_owned(),
            provider_thread_id: agent.provider_thread_id.clone(),
            settings,
            deleted: false,
            created_at_ms: agent.created_at_ms,
            updated_at_ms: agent.updated_at_ms,
        })
    }

    /// Capture durable metadata, with lineage selected independently from the projection.
    pub(super) fn from_session(session: &HarnessSession, fork: Option<ForkLineage>) -> Self {
        let parent = if let Some(fork) = &fork {
            match session.purpose {
                SessionPurpose::PlanReviewAnswer => {
                    SessionParent::PlanViewThread(fork.parent_id.clone())
                }
                SessionPurpose::Conversation => SessionParent::Fork(fork.parent_id.clone()),
            }
        } else if session.background {
            SessionParent::Background
        } else {
            SessionParent::Conversation
        };
        Self {
            id: session.id.clone(),
            workspace_path: session.workspace.clone(),
            name: session.name.clone(),
            parent,
            fork,
            task: session.active_task.clone(),
            provider: session.provider.clone(),
            provider_thread_id: session.provider_session_id.clone(),
            settings: SessionSettings::from(session),
            deleted: false,
            created_at_ms: session.created_at_ms,
            updated_at_ms: session.updated_at_ms,
        }
    }

    /// Assemble the current Harness projection from metadata and caller-owned observations.
    pub(super) fn into_session(
        self,
        observations: SessionObservations,
        inherited: record::InheritedContext,
    ) -> HarnessSession {
        let managed_child = matches!(self.parent, SessionParent::Subagent(_));
        let purpose = match self.parent {
            SessionParent::PlanViewThread(_) => SessionPurpose::PlanReviewAnswer,
            _ => SessionPurpose::Conversation,
        };
        let aside = inherited.aside;
        let background = inherited.background;
        let provider_fork_state = match self.fork {
            Some(ForkLineage {
                parent_id,
                state: Some(state),
                event_id: _,
            }) => state.into_projection(parent_id),
            _ => ProviderForkState::Ready,
        };
        let AppliedSessionSettings {
            auto_compaction,
            git_checkpoints_disabled,
            model,
            model_label,
            provider_label,
            resolved_model,
            effort,
            plan_executor,
            plan_compact,
            approval_timeout,
            tool_timeout,
            context_window,
            service_tier,
            access,
            shell,
            approval_mode,
            native_fork,
            native_compact,
        } = self.settings.applied;
        let SessionObservations {
            lease_owner,
            provider_checkpoint_id,
            context_usage,
            last_compaction_turn,
        } = observations;
        HarnessSession {
            aside,
            purpose,
            background,
            git_checkpoints_disabled: managed_child || git_checkpoints_disabled,
            primary_agent_id: HarnessSession::primary_agent_id(&self.id),
            id: self.id,
            name: self.name,
            workspace: self.workspace_path,
            provider: self.provider,
            provider_session_id: self.provider_thread_id,
            provider_checkpoint_id,
            provider_fork_state,
            auto_compaction,
            model,
            model_label,
            provider_label,
            resolved_model,
            effort,
            plan_executor,
            plan_compact,
            approval_timeout,
            tool_timeout,
            context_window,
            service_tier,
            access,
            shell,
            approval_mode,
            native_fork,
            native_compact,
            active_task: self.task,
            created_at_ms: self.created_at_ms,
            updated_at_ms: self.updated_at_ms,
            lease_owner,
            context_usage,
            last_compaction_turn,
        }
    }
}

impl ForkState {
    fn into_projection(self, source_session_id: String) -> ProviderForkState {
        match self {
            Self::WaitingForTurn { turn_id } => ProviderForkState::WaitingForTurn {
                source_session_id,
                turn_id,
            },
            Self::TurnUnavailable { turn_id, message } => ProviderForkState::BoundaryUnavailable {
                source_session_id,
                turn_id,
                message,
            },
            Self::Preparing { point } => ProviderForkState::Preparing {
                source_session_id,
                point,
            },
            Self::Failed { point, message } => ProviderForkState::Failed {
                source_session_id,
                point,
                message,
            },
        }
    }
}

/// Insert an active session in the transaction that selected its fork boundary.
///
/// A new fork starts without a task or native identity. A rejected insert leaves its parent
/// and the parent's events untouched. The caller authorizes the write and canonicalizes its
/// workspace before admission.
pub(super) fn create(transaction: &Connection, session: &SessionRow) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "session creation requires a write transaction"
    );
    ensure!(!session.deleted, "cannot create a deleted session");
    let mut settings = session.settings.clone();
    let (session_type, parent_id) = session.parent.columns();
    if let Some(parent_id) = parent_id {
        let active: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM session WHERE id = ?1 AND deleted = 0)",
            [parent_id],
            |row| row.get(0),
        )?;
        ensure!(active, "parent session {parent_id} is unavailable");
    }
    let fork_record = if let Some(fork) = &session.fork {
        ensure!(
            session.parent.history_source() == Some(fork.parent_id.as_str()),
            "fork lineage disagrees with session history source"
        );
        ensure!(session.task.is_none(), "new fork cannot carry a task");
        ensure!(
            session.provider_thread_id.is_none(),
            "new fork cannot carry a native identity"
        );
        settings.overrides = settings_overrides(transaction, &fork.parent_id)?;
        settings.application = None;
        Some(match (&fork.state, fork.event_id) {
            (Some(ForkState::WaitingForTurn { turn_id }), None) => {
                let requested = requested_turn(transaction, turn_id)?;
                validate_visible_event(transaction, &fork.parent_id, &requested.0, requested.1)?;
                ForkRecord::WaitingForTurn {
                    source_turn_id: super::admission::row_id(turn_id)?,
                }
            }
            (Some(ForkState::Preparing { point }), Some(event_id)) => {
                validate_native_point(point)?;
                let (owner, source_turn_id): (String, i64) = transaction.query_row(
                    "SELECT session_id, turn_id FROM session_event WHERE event_id = ?1 AND kind = 'turn_finished'",
                    [event_id],
                    |row| Ok((row.get(0)?, row.get(1)?)),
                ).context("fork cutoff must name a turn finish")?;
                validate_visible_event(transaction, &fork.parent_id, &owner, event_id)?;
                ForkRecord::Preparing {
                    source_turn_id,
                    point: point.clone(),
                }
            }
            (None, None) => ForkRecord::Ready {
                source_turn_id: None,
            },
            _ => anyhow::bail!("invalid initial fork boundary"),
        })
    } else {
        ensure!(
            session.parent.history_source().is_none(),
            "history-inheriting session requires a fork record"
        );
        None
    };
    let sql = format!(
        "INSERT INTO session ({COLUMNS})
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, 0, ?10, ?11)"
    );
    transaction
        .execute(
            &sql,
            params![
                session.id,
                session.workspace_path,
                session.name,
                session_type,
                parent_id,
                session
                    .task
                    .as_ref()
                    .map(serde_json::to_string)
                    .transpose()?,
                session.provider,
                session.provider_thread_id,
                serde_json::to_string(&settings)?,
                session.created_at_ms,
                session.updated_at_ms,
            ],
        )
        .with_context(|| format!("create session {}", session.id))?;
    if let Some(fork_record) = fork_record {
        record::create_fork(transaction, &session.id, &fork_record)?;
    }
    Ok(())
}

/// Get active session metadata by ID. A tombstone is invisible to callers reopening sessions.
pub(super) fn get(connection: &Connection, id: &str) -> Result<Option<SessionRow>> {
    let sql = format!("SELECT {COLUMNS} FROM session WHERE id = ?1 AND deleted = 0");
    let row = connection.query_row(&sql, [id], read_row).optional()?;
    row.map(|row| with_fork(connection, row)).transpose()
}

/// List active rows by most recent activity, optionally scoped to a canonical workspace.
pub(super) fn list(connection: &Connection, workspace: Option<&str>) -> Result<Vec<SessionRow>> {
    let scope = if workspace.is_some() {
        " AND workspace_path = ?1"
    } else {
        ""
    };
    let sql = format!(
        "SELECT {COLUMNS} FROM session WHERE deleted = 0{scope} ORDER BY updated_at_ms DESC, id"
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let rows = statement.query_map(rusqlite::params_from_iter(workspace), read_row)?;
    rows.map(|row| with_fork(connection, row?)).collect()
}

/// Rename an active session under the caller's current owner authority.
pub(super) fn rename(connection: &Connection, id: &str, name: &str, now_ms: i64) -> Result<()> {
    let updated = connection.execute(
        "UPDATE session SET name = ?2, updated_at_ms = max(updated_at_ms, ?3)
         WHERE id = ?1 AND deleted = 0",
        params![id, name, now_ms],
    )?;
    ensure!(updated == 1, "session {id} is unavailable");
    Ok(())
}

/// Save or clear the selected workflow in the transaction committing its related records.
pub(super) fn set_task(
    transaction: &Connection,
    id: &str,
    task: Option<&Task>,
    now_ms: i64,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "task updates require a write transaction"
    );
    let updated = transaction.execute(
        "UPDATE session SET task = ?2, updated_at_ms = max(updated_at_ms, ?3)
         WHERE id = ?1 AND deleted = 0",
        params![id, task.map(serde_json::to_string).transpose()?, now_ms],
    )?;
    ensure!(updated == 1, "session {id} is unavailable");
    Ok(())
}

/// Publish applied settings after provider reconfiguration, preserving an established conversation.
///
/// Before native turn resolution, a provisional conversation can be replaced. A fork with an
/// inherited cutoff already has established history.
pub(super) fn set_settings(
    connection: &Connection,
    id: &str,
    settings: &SessionSettings,
    provider_thread_id: Option<&str>,
    now_ms: i64,
) -> Result<()> {
    if let Some(thread_id) = provider_thread_id {
        ensure!(
            !thread_id.trim().is_empty(),
            "native conversation identity is empty"
        );
    }
    let updated = connection.execute(
        "UPDATE session SET settings = json_set(settings, '$.applied', json(?2)), provider_thread_id = ?3,
             updated_at_ms = max(updated_at_ms, ?4)
         WHERE id = ?1 AND deleted = 0
           AND (provider_thread_id IS ?3 OR NOT EXISTS (SELECT 1 FROM fork WHERE session_id = ?1 AND state <> 0))
           AND (provider_thread_id IS ?3 OR provider_thread_id IS NULL OR (
               NOT EXISTS (SELECT 1 FROM fork WHERE session_id = ?1 AND source_turn_id IS NOT NULL) AND NOT EXISTS (
                   SELECT 1 FROM session_event WHERE session_id = ?1 AND kind = 'turn_resolved'
               ) AND NOT EXISTS (
                   SELECT 1 FROM session_event WHERE session_id = ?1 AND (
                       (kind = 'turn_finished' AND json_extract(details, '$.checkpoint_id') IS NOT NULL)
                       OR (kind = 'turn_collected' AND json_extract(details, '$.result.checkpoint_id') IS NOT NULL)
                   )
               )
           ))",
        params![
            id,
            serde_json::to_string(&settings.applied)?,
            provider_thread_id,
            now_ms
        ],
    )?;
    ensure!(
        updated == 1,
        "session {id} is unavailable or the configuration changed its established native conversation"
    );
    Ok(())
}

/// Read the explicit portable layer. None means that the session has no saved layer.
pub(crate) fn settings_overrides(
    connection: &Connection,
    id: &str,
) -> Result<Option<PortableSettings>> {
    read_settings_member(connection, id, "$.overrides")
}

/// Replace the portable layer without changing provider settings or application evidence.
pub(crate) fn set_settings_overrides(
    transaction: &Connection,
    id: &str,
    overrides: &PortableSettings,
) -> Result<()> {
    write_settings_member(transaction, id, "$.overrides", overrides)
}

/// Read the last accepted or confirmed application for a session.
pub(super) fn settings_application(
    connection: &Connection,
    id: &str,
) -> Result<Option<SettingsApplication>> {
    read_settings_member(connection, id, "$.application")
}

/// Save application evidence without overwriting concurrent settings writers' members.
pub(super) fn set_settings_application(
    transaction: &Connection,
    id: &str,
    application: &SettingsApplication,
) -> Result<()> {
    write_settings_member(transaction, id, "$.application", application)
}

fn read_settings_member<T: DeserializeOwned>(
    connection: &Connection,
    id: &str,
    path: &str,
) -> Result<Option<T>> {
    Ok(connection
        .query_row(
            "SELECT json_extract(settings, ?2) FROM session WHERE id = ?1 AND deleted = 0",
            params![id, path],
            |row| read_optional_json(row, 0),
        )
        .optional()?
        .flatten())
}

fn write_settings_member(
    transaction: &Connection,
    id: &str,
    path: &str,
    value: &impl Serialize,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "settings updates require a write transaction"
    );
    let updated = transaction.execute(
        "UPDATE session SET settings = json_set(settings, ?2, json(?3))
         WHERE id = ?1 AND deleted = 0",
        params![id, path, serde_json::to_string(value)?],
    )?;
    ensure!(updated == 1, "session {id} is unavailable");
    Ok(())
}

/// Hide an active session while retaining its lineage and owned history for cleanup.
///
/// The caller holds the session lock until the tombstone commits. Repeating a committed
/// deletion or naming a missing session has no effect.
pub(super) fn mark_deleted(connection: &Connection, id: &str, now_ms: i64) -> Result<bool> {
    Ok(connection.execute(
        "UPDATE session SET deleted = 1, updated_at_ms = max(updated_at_ms, ?2)
         WHERE id = ?1 AND deleted = 0",
        params![id, now_ms],
    )? == 1)
}

/// Pin the exact selected finish and its recovered native checkpoint in one update.
///
/// The provider must supply the source native conversation. A missing finish, mismatched or
/// invisible finish, or missing checkpoint leaves the child preparing for the same turn.
pub(super) fn publish_fork_cutoff(
    transaction: &Connection,
    id: &str,
    turn_id: &str,
    source_thread_id: &str,
    now_ms: i64,
) -> Result<i64> {
    ensure!(
        !transaction.is_autocommit(),
        "fork publication requires a write transaction"
    );
    let fork = waiting_fork(transaction, id, turn_id)?;
    let (owner, request_event_id, exchange_id) = requested_turn(transaction, turn_id)?;
    let finish = lineage::turn_finish(transaction, turn_id)?
        .with_context(|| format!("turn {turn_id} has no finish"))?;
    ensure!(
        finish.session_id == owner
            && finish.exchange_id == exchange_id
            && finish.event_id > request_event_id,
        "finish {} does not match pinned turn {turn_id}",
        finish.event_id,
    );
    validate_visible_event(
        transaction,
        &fork.parent_id,
        &finish.session_id,
        finish.event_id,
    )?;
    let checkpoint = finish
        .native_checkpoint(transaction)?
        .context("pinned turn has no usable checkpoint")?;
    let point = ProviderForkPoint {
        provider_session_id: Some(source_thread_id.to_owned()),
        checkpoint_id: Some(checkpoint.into()),
    };
    validate_native_point(&point)?;
    record::update_fork(
        transaction,
        id,
        &ForkRecord::Preparing {
            source_turn_id: super::admission::row_id(turn_id)?,
            point,
        },
    )?;
    touch_fork(transaction, id, now_ms)?;
    Ok(finish.event_id)
}

/// Record why a pinned turn could not supply a native boundary, preserving its selection.
pub(super) fn fail_pending_fork(
    transaction: &Connection,
    id: &str,
    turn_id: &str,
    message: String,
    now_ms: i64,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "fork failure requires a write transaction"
    );
    waiting_fork(transaction, id, turn_id)?;
    record::update_fork(
        transaction,
        id,
        &ForkRecord::TurnUnavailable {
            source_turn_id: super::admission::row_id(turn_id)?,
            error: message,
        },
    )?;
    touch_fork(transaction, id, now_ms)
}

/// Commit a matching native result, keeping a failed preparation available for retry.
///
/// Success publishes the native identity and clears the preparation in the same update.
/// A result for another point, a deleted child, or an already completed fork is rejected.
pub(super) fn settle_native_fork(
    transaction: &Connection,
    id: &str,
    expected: &ProviderForkPoint,
    outcome: NativeForkOutcome<'_>,
    now_ms: i64,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "native fork settlement requires a write transaction"
    );
    let record = record::fork(transaction, id)?.context("fork preparation is unavailable")?;
    let source_turn_id = match &record {
        ForkRecord::Preparing {
            source_turn_id,
            point,
        }
        | ForkRecord::Failed {
            source_turn_id,
            point,
            ..
        } if point == expected => *source_turn_id,
        _ => anyhow::bail!("session {id} has no matching native fork preparation"),
    };
    let (provider_thread_id, next) = match outcome {
        NativeForkOutcome::Ready { provider_thread_id } => {
            ensure!(
                !provider_thread_id.trim().is_empty(),
                "native conversation identity is empty"
            );
            (
                Some(provider_thread_id),
                ForkRecord::Ready {
                    source_turn_id: Some(source_turn_id),
                },
            )
        }
        NativeForkOutcome::Failed { message } => (
            None,
            ForkRecord::Failed {
                source_turn_id,
                point: expected.clone(),
                error: message,
            },
        ),
    };
    let updated = transaction.execute(
        "UPDATE session SET provider_thread_id = ?2, updated_at_ms = max(updated_at_ms, ?3)
         WHERE id = ?1 AND deleted = 0",
        params![id, provider_thread_id, now_ms],
    )?;
    ensure!(updated == 1, "session {id} is unavailable");
    record::update_fork(transaction, id, &next)
}

fn touch_fork(transaction: &Connection, id: &str, now_ms: i64) -> Result<()> {
    let updated = transaction.execute(
        "UPDATE session SET updated_at_ms = max(updated_at_ms, ?2) WHERE id = ?1 AND deleted = 0",
        params![id, now_ms],
    )?;
    ensure!(updated == 1, "session {id} is unavailable");
    Ok(())
}

fn waiting_fork(transaction: &Connection, id: &str, turn_id: &str) -> Result<ForkLineage> {
    let fork = get(transaction, id)?
        .and_then(|session| session.fork)
        .with_context(|| format!("session {id} has no active fork lineage"))?;
    ensure!(
        fork.event_id.is_none()
            && matches!(
                fork.state.as_ref(),
                Some(ForkState::WaitingForTurn { turn_id: pinned }
                    | ForkState::TurnUnavailable { turn_id: pinned, .. }) if pinned == turn_id
            ),
        "session {id} is not waiting for pinned turn {turn_id}",
    );
    Ok(fork)
}

fn requested_turn(connection: &Connection, turn_id: &str) -> Result<(String, i64, String)> {
    connection
        .query_row(
            "SELECT session_id, event_id, exchange_id FROM session_event
         WHERE turn_id = ?1 AND kind = 'turn_requested'
             AND kind IN ('turn_requested', 'turn_resolved', 'turn_finished')",
            [super::admission::row_id(turn_id)?],
            |row| Ok((row.get(0)?, row.get(1)?, super::admission::read_id(row, 2)?)),
        )
        .with_context(|| format!("find request for pinned turn {turn_id}"))
}

fn validate_visible_event(
    connection: &Connection,
    parent: &str,
    owner: &str,
    event_id: i64,
) -> Result<()> {
    ensure!(
        lineage::visible_ranges(connection, parent)?
            .iter()
            .any(|range| { range.session_id == owner && event_id <= range.through_event_id }),
        "fork boundary {event_id} is outside the visible history of session {parent}",
    );
    Ok(())
}

fn validate_native_point(point: &ProviderForkPoint) -> Result<()> {
    ensure!(
        point
            .provider_session_id
            .as_ref()
            .is_some_and(|id| !id.trim().is_empty())
            && point
                .checkpoint_id
                .as_ref()
                .is_none_or(|id| !id.trim().is_empty()),
        "invalid native fork point",
    );
    Ok(())
}

fn read_row(row: &Row<'_>) -> rusqlite::Result<SessionRow> {
    Ok(SessionRow {
        id: row.get(0)?,
        workspace_path: row.get(1)?,
        name: row.get(2)?,
        parent: SessionParent::decode(row, 3, 4)?,
        fork: None,
        task: read_optional_json(row, 5)?,
        provider: row.get(6)?,
        provider_thread_id: row.get(7)?,
        settings: read_json(8, &row.get::<_, String>(8)?)?,
        deleted: row.get(9)?,
        created_at_ms: row.get(10)?,
        updated_at_ms: row.get(11)?,
    })
}

fn with_fork(connection: &Connection, mut session: SessionRow) -> Result<SessionRow> {
    let Some(parent_id) = session.parent.history_source() else {
        return Ok(session);
    };
    let fork =
        record::fork(connection, &session.id)?.context("session has no required fork record")?;
    let event_id = fork
        .inherited_turn()
        .map(|turn_id| {
            lineage::turn_finish(connection, &turn_id.to_string())?
                .map(|finish| finish.event_id)
                .context("fork source turn has no retained finish")
        })
        .transpose()?;
    let state = match fork {
        ForkRecord::Ready { .. } => None,
        ForkRecord::WaitingForTurn { source_turn_id } => Some(ForkState::WaitingForTurn {
            turn_id: source_turn_id.to_string(),
        }),
        ForkRecord::TurnUnavailable {
            source_turn_id,
            error,
        } => Some(ForkState::TurnUnavailable {
            turn_id: source_turn_id.to_string(),
            message: error,
        }),
        ForkRecord::Preparing { point, .. } => Some(ForkState::Preparing { point }),
        ForkRecord::Failed { point, error, .. } => Some(ForkState::Failed {
            point,
            message: error,
        }),
    };
    session.fork = Some(ForkLineage {
        parent_id: parent_id.to_owned(),
        event_id,
        state,
    });
    Ok(session)
}

fn read_optional_json<T: DeserializeOwned>(
    row: &Row<'_>,
    column: usize,
) -> rusqlite::Result<Option<T>> {
    row.get::<_, Option<String>>(column)?
        .as_deref()
        .map(|value| read_json(column, value))
        .transpose()
}

fn read_json<T: DeserializeOwned>(column: usize, value: &str) -> rusqlite::Result<T> {
    serde_json::from_str(value).map_err(|error| {
        rusqlite::Error::FromSqlConversionFailure(
            column,
            rusqlite::types::Type::Text,
            Box::new(error),
        )
    })
}

#[cfg(test)]
mod tests;
