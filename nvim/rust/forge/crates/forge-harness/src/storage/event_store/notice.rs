use std::path::Path;

use anyhow::{Context, Result, bail, ensure};
use rusqlite::{Connection, OptionalExtension, Row, params};
use serde::{Deserialize, Serialize};

use super::{
    artifact::record::{ArtifactId, artifact_get, artifact_put},
    state_code::{StoredState, UnknownStateCode, stored_state},
};
use crate::storage::objects::ObjectStore;

/// Identify a settled task or turn status notice.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) enum StatusNotice {
    TaskStarted,
    TaskAdvancement,
    TaskCompleted,
    TaskCancelled,
    ToolTimeout,
    TurnDiagnostic,
    TurnRefused,
    TurnTokenLimit,
    TurnRequestLimit,
    ApprovalTimeout,
    /// Retain the resolved approval for explicit inspection without a timeline row.
    ApprovalDecision,
}

stored_state!(StatusNotice {
    TaskStarted = 0,
    TaskAdvancement = 1,
    TaskCompleted = 2,
    TaskCancelled = 3,
    ToolTimeout = 4,
    TurnDiagnostic = 5,
    TurnRefused = 6,
    TurnTokenLimit = 7,
    TurnRequestLimit = 8,
    ApprovalTimeout = 17,
    ApprovalDecision = 21,
});

/// Identify the activity that opens an exact saved plan revision.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) enum PlanNotice {
    Submitted,
    RevisionRequested,
    Accepted,
    Rejected,
    RevisionStopped,
    /// Retained workflow evidence for a question with its own display row.
    QuestionAsked,
    /// Retained workflow evidence for an answer with its own display row.
    QuestionAnswered,
    /// Retained workflow evidence for a withdrawal with its own display row.
    QuestionWithdrawn,
}

stored_state!(PlanNotice {
    Submitted = 10,
    RevisionRequested = 11,
    Accepted = 12,
    Rejected = 13,
    RevisionStopped = 14,
    QuestionAsked = 18,
    QuestionAnswered = 19,
    QuestionWithdrawn = 20,
});

/// Couple each notice family to its historical action data.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) enum NoticeKind {
    Status(StatusNotice),
    File {
        path: String,
    },
    Plan {
        activity: PlanNotice,
        plan_id: String,
        revision: u32,
        review: Option<ArtifactId>,
    },
    ImplementationReport(ArtifactId),
    HostFileChange(ArtifactId),
}

struct StoredNoticeKind<'notice> {
    code: i64,
    path: Option<&'notice str>,
    plan_id: Option<&'notice str>,
    plan_revision: Option<u32>,
    artifact_id: Option<ArtifactId>,
}

/// Address a notice within its session, exchange, and optional turn.
#[derive(Clone, Copy, Debug)]
pub(super) enum NoticeOwner<'session> {
    Session(&'session str),
    Exchange {
        session_id: &'session str,
        exchange_id: i64,
        turn_id: Option<i64>,
    },
    /// Attach a notice to a tool within its original turn.
    Tool {
        session_id: &'session str,
        exchange_id: i64,
        turn_id: i64,
        tool_item_id: &'session str,
    },
}

impl<'session> NoticeOwner<'session> {
    /// Resolve integer ownership from the invocation's decimal boundary IDs.
    pub(super) fn invocation(
        session_id: &'session str,
        exchange: &str,
        turn: &str,
    ) -> Result<Self> {
        Ok(Self::Exchange {
            session_id,
            exchange_id: super::admission::row_id(exchange)?,
            turn_id: Some(super::admission::row_id(turn)?),
        })
    }
}

/// Reference the visible extent of a saved text stream.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct NoticeBody {
    pub(super) stream_id: String,
    pub(super) end_byte: u64,
}

/// Present one notice without consulting its source event.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct Notice {
    pub(super) id: i64,
    pub(super) exchange_id: Option<i64>,
    pub(super) turn_id: Option<i64>,
    /// Tool group that owns this notice, when present.
    #[serde(default)]
    pub(super) tool_item_id: Option<String>,
    pub(super) display_at_ms: i64,
    pub(super) heading: String,
    pub(super) body: Option<NoticeBody>,
    pub(super) kind: NoticeKind,
}

/// Prepare one notice owned by a session or exchange in entity history.
pub(super) struct NoticeRowWrite<'notice> {
    /// Session and optional exchange and turn that own the row.
    pub(super) owner: NoticeOwner<'notice>,
    /// Domain identity used for exact retries within the session.
    pub(super) item_id: Option<&'notice str>,
    /// Structured task detail retained for explicit workflow inspection.
    pub(super) detail_json: Option<&'notice str>,
    /// Timestamp used to order saved display rows.
    pub(super) display_at_ms: i64,
    /// User-visible heading.
    pub(super) heading: &'notice str,
    /// Optional body range with chunks committed by the owning transaction.
    pub(super) body: Option<&'notice NoticeBody>,
    /// Display kind and historical action data.
    pub(super) kind: NoticeKind,
}

/// Write a notice with its durable owner and optional replay identity.
///
/// The caller supplies an existing write transaction. An identical keyed retry
/// returns the original row ID. A conflicting retry fails without changing
/// the saved notice.
pub(super) fn insert_row(connection: &Connection, notice: NoticeRowWrite<'_>) -> Result<i64> {
    Ok(write_row(connection, notice)?.0)
}

/// Save a timed-out approval and its body under the exact original tool.
pub(super) fn record_approval_timeout(
    connection: &Connection,
    owner: NoticeOwner<'_>,
    request_id: &str,
    display_at_ms: i64,
    heading: &str,
    detail: &str,
) -> Result<()> {
    let NoticeOwner::Tool { exchange_id, .. } = owner else {
        bail!("an approval timeout notice requires a tool owner");
    };
    let key = format!("approval-timeout:{exchange_id}:{request_id}");
    let body = NoticeBody {
        stream_id: key.clone(),
        end_byte: u64::try_from(detail.len())?,
    };
    let (_, inserted) = write_row(
        connection,
        NoticeRowWrite {
            owner,
            item_id: Some(&key),
            detail_json: None,
            display_at_ms,
            heading,
            body: (!detail.is_empty()).then_some(&body),
            kind: NoticeKind::Status(StatusNotice::ApprovalTimeout),
        },
    )?;
    if inserted && !detail.is_empty() {
        super::content::append_prepared(connection, &body.stream_id, 0, 0, detail)?;
    }
    Ok(())
}

fn write_row(connection: &Connection, notice: NoticeRowWrite<'_>) -> Result<(i64, bool)> {
    ensure!(
        !connection.is_autocommit(),
        "notice writes require an owner transaction"
    );
    let (session_id, exchange_id, turn_id, tool_item_id) = match notice.owner {
        NoticeOwner::Session(session_id) => (session_id, None, None, None),
        NoticeOwner::Exchange {
            session_id,
            exchange_id,
            turn_id,
        } => (session_id, Some(exchange_id), turn_id, None),
        NoticeOwner::Tool {
            session_id,
            exchange_id,
            turn_id,
            tool_item_id,
        } => (
            session_id,
            Some(exchange_id),
            Some(turn_id),
            Some(tool_item_id),
        ),
    };
    let kind = notice.kind.columns();
    let stream = notice.body.map(|body| body.stream_id.as_str());
    let end_byte = notice
        .body
        .map(|body| i64::try_from(body.end_byte))
        .transpose()?;
    let inserted = connection.query_row(
        "INSERT INTO notice (
            session_id, exchange_id, turn_id, display_at_ms, kind, heading, body_stream_id,
            body_end_byte, path, plan_id, plan_revision, artifact_id, item_id, detail_json, tool_item_id
         ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13, ?14, ?15)
         ON CONFLICT(session_id, item_id) WHERE item_id IS NOT NULL DO NOTHING
         RETURNING id",
        params![session_id, exchange_id, turn_id, notice.display_at_ms, kind.code, notice.heading,
            stream, end_byte, kind.path, kind.plan_id, kind.plan_revision, kind.artifact_id,
            notice.item_id, notice.detail_json, tool_item_id],
        |row| row.get(0),
    ).optional()?;
    if let Some(id) = inserted {
        if let Some(exchange_id) = exchange_id
            && !matches!(kind.code, 18..=21)
        {
            connection.execute(
                "UPDATE exchange_summary SET timeline_has_notices = 1 WHERE exchange_id = ?1",
                [exchange_id],
            )?;
        }
        return Ok((id, true));
    }

    // A keyed replay cannot change the original data or reactivate a retired row.
    let id = connection
        .query_row(
            "UPDATE notice SET item_id = ?13 WHERE session_id = ?1 AND item_id = ?13
           AND (exchange_id IS ?2 OR (?5 = 11 AND ?2 IS NULL AND projected_detail_json IS NOT NULL))
           AND turn_id IS ?3 AND (display_at_ms = ?4 OR (?5 = 0 AND ?3 IS NOT NULL)) AND kind = ?5
           AND (detail_json IS NOT NULL OR heading = ?6) AND body_stream_id IS ?7
           AND body_end_byte IS ?8 AND path IS ?9 AND plan_id IS ?10 AND plan_revision IS ?11
           AND artifact_id IS ?12 AND detail_json IS ?14 AND tool_item_id IS ?15 RETURNING id",
            params![
                session_id,
                exchange_id,
                turn_id,
                notice.display_at_ms,
                kind.code,
                notice.heading,
                stream,
                end_byte,
                kind.path,
                kind.plan_id,
                kind.plan_revision,
                kind.artifact_id,
                notice.item_id,
                notice.detail_json,
                tool_item_id
            ],
            |row| row.get(0),
        )
        .optional()?
        .context("notice retry conflicts with its saved row")?;
    Ok((id, false))
}

/// Save the exact review discussion associated with a displayed plan revision.
#[derive(Deserialize, Serialize)]
pub(super) struct PlanReviewDetail {
    overall_comment: Option<String>,
    annotation: Vec<crate::plan::PlanAnnotation>,
    /// Keep the exact patch the provider submitted for this revision.
    pub(super) artifact: Option<crate::exchange::ArtifactChange>,
    /// Exact resolved comments captured when this revision was submitted.
    #[serde(default)]
    pub(super) resolution: Option<crate::exchange::PlanCommentResolution>,
}

impl PlanReviewDetail {
    /// Format the saved overall comment and annotations in their authored order.
    pub(super) fn markdown(&self) -> String {
        self.overall_comment
            .iter()
            .cloned()
            .chain(
                self.annotation
                    .iter()
                    .chain(
                        self.resolution
                            .iter()
                            .flat_map(|resolution| &resolution.annotation),
                    )
                    .map(|annotation| format!("{}\n{}", annotation.label, annotation.body)),
            )
            .collect::<Vec<_>>()
            .join("\n\n")
    }
}

/// Read the immutable review discussion referenced by the selected plan notice.
pub(super) fn read_plan_review(
    connection: &Connection,
    objects: &ObjectStore,
    id: ArtifactId,
) -> Result<PlanReviewDetail> {
    let artifact = artifact_get(connection, id)?
        .with_context(|| format!("plan notice has no review artifact {id}"))?;
    Ok(serde_json::from_slice(&artifact.read(objects, None)?)?)
}

/// Write a lifecycle notice addressed by plan revision and lifecycle record identity.
pub(super) fn record_plan_row(
    connection: &Connection,
    data_root: &Path,
    turn_id: Option<i64>,
    title: &str,
    event: &crate::plan::PlanLifecycleRecord,
    submission: Option<&crate::exchange::PlanSubmissionNodes>,
) -> Result<()> {
    let artifact = submission.map(|nodes| &nodes.artifact);
    let resolution = submission.and_then(|nodes| nodes.resolution.as_ref());
    use crate::plan::PlanLifecycleKind;
    let activity = match event.kind {
        PlanLifecycleKind::Created | PlanLifecycleKind::RevisionCreated => PlanNotice::Submitted,
        PlanLifecycleKind::ChangesRequested => PlanNotice::RevisionRequested,
        PlanLifecycleKind::Accepted => PlanNotice::Accepted,
        PlanLifecycleKind::Cancelled => PlanNotice::Rejected,
        PlanLifecycleKind::RevisionStopped => PlanNotice::RevisionStopped,
        PlanLifecycleKind::QuestionAsked => PlanNotice::QuestionAsked,
        PlanLifecycleKind::QuestionAnswered => PlanNotice::QuestionAnswered,
        PlanLifecycleKind::QuestionWithdrawn => PlanNotice::QuestionWithdrawn,
    };
    let owner = if let Some(anchor) = &event.anchor {
        NoticeOwner::Exchange {
            session_id: &event.session_id,
            exchange_id: super::admission::row_id(&anchor.exchange_id)?,
            turn_id,
        }
    } else {
        NoticeOwner::Session(&event.session_id)
    };
    let review = if event.overall_comment.is_some()
        || !event.annotation.is_empty()
        || submission.is_some()
        || resolution.is_some()
    {
        let detail = PlanReviewDetail {
            overall_comment: event.overall_comment.clone(),
            annotation: event.annotation.clone(),
            artifact: artifact.cloned(),
            resolution: resolution.cloned(),
        };
        let objects = ObjectStore::open(data_root)?;
        Some(artifact_put(connection, &objects, &serde_json::to_vec(&detail)?)?.id)
    } else {
        None
    };
    let label = match activity {
        PlanNotice::Submitted => "Plan submitted",
        PlanNotice::RevisionRequested => "Plan revision requested",
        PlanNotice::Accepted => "Plan accepted",
        PlanNotice::Rejected => "Plan rejected",
        PlanNotice::RevisionStopped => "Plan revision stopped",
        PlanNotice::QuestionAsked => "Plan question asked",
        PlanNotice::QuestionAnswered => "Plan question answered",
        PlanNotice::QuestionWithdrawn => "Plan question withdrawn",
    };
    let detail = crate::codec::to_string(event)?;
    insert_row(
        connection,
        NoticeRowWrite {
            owner,
            item_id: Some(&event.id),
            detail_json: Some(&detail),
            display_at_ms: event.created_at_ms,
            heading: &format!("{label}: {title} · revision {}", event.model_revision),
            body: None,
            kind: NoticeKind::Plan {
                activity,
                plan_id: event.plan_id.clone(),
                revision: event.model_revision,
                review,
            },
        },
    )?;
    Ok(())
}

/// Write the saved notice for an amendment submitted from a particular turn.
pub(super) fn record_amendment_row(
    connection: &Connection,
    data_root: &Path,
    session_id: &str,
    revision: &u32,
    amendment: &crate::storage::PlanAmendmentHistory<'_>,
) -> Result<()> {
    let anchor = amendment
        .lifecycle
        .anchor
        .as_ref()
        .context("amendment notice requires an exchange")?;
    let declaration = amendment
        .artifact
        .declaration
        .as_ref()
        .context("amendment has no declaration revision")?;
    let detail = PlanReviewDetail {
        overall_comment: None,
        annotation: Vec::new(),
        artifact: Some(amendment.artifact.clone()),
        resolution: None,
    };
    let objects = ObjectStore::open(data_root)?;
    let review = artifact_put(connection, &objects, &serde_json::to_vec(&detail)?)?;
    let item_id = format!("plan-amendment:{}:{revision}", declaration.plan_id);
    insert_row(
        connection,
        NoticeRowWrite {
            owner: NoticeOwner::invocation(session_id, &anchor.exchange_id, amendment.turn_id)?,
            item_id: Some(&item_id),
            detail_json: None,
            display_at_ms: amendment.lifecycle.occurred_at_ms,
            heading: &format!("Plan revision requested · revision {revision}"),
            body: None,
            kind: NoticeKind::Plan {
                activity: PlanNotice::Submitted,
                plan_id: declaration.plan_id.clone(),
                revision: *revision,
                review: Some(review.id),
            },
        },
    )?;
    Ok(())
}

/// Retire standalone task notices displaced by an undo boundary.
pub(super) fn retire_standalone_tasks(
    connection: &Connection,
    session_id: &str,
    first_removed_at_ms: i64,
    retired_at_ms: i64,
) -> Result<Vec<(i64, String)>> {
    ensure!(
        !connection.is_autocommit(),
        "notice writes require an owner transaction"
    );
    let mut statement = connection.prepare_cached(
        "UPDATE notice SET retired_at_ms = ?3
         WHERE session_id = ?1 AND exchange_id IS NULL AND display_at_ms >= ?2
           AND kind IN (0, 1, 2, 3) AND item_id IS NOT NULL AND retired_at_ms IS NULL
         RETURNING id, item_id",
    )?;
    Ok(statement
        .query_map(
            params![session_id, first_removed_at_ms, retired_at_ms],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?
        .collect::<rusqlite::Result<_>>()?)
}

/// Write one status notice using an identity from the originating operation.
pub(super) fn record_turn_status_row(
    connection: &Connection,
    owner: NoticeOwner<'_>,
    item_id: &str,
    display_at_ms: i64,
    kind: StatusNotice,
    heading: &str,
) -> Result<()> {
    ensure!(
        matches!(
            owner,
            NoticeOwner::Exchange {
                turn_id: Some(_),
                ..
            }
        ),
        "terminal notice requires a turn owner"
    );
    insert_row(
        connection,
        NoticeRowWrite {
            owner,
            item_id: Some(item_id),
            detail_json: None,
            display_at_ms,
            heading,
            body: None,
            kind: NoticeKind::Status(kind),
        },
    )?;
    Ok(())
}

/// Commit the task record and its addressed display row in the caller's transaction.
pub(super) fn record_task_row(
    connection: &Connection,
    turn_id: Option<i64>,
    event: &crate::timeline::SessionEventRecord,
) -> Result<()> {
    write_task_row(connection, turn_id, event)?;
    Ok(())
}

/// Record the accepted task input at its original durable turn boundary.
///
/// An identical retry preserves the original visible timestamp. Report whether
/// this transaction introduced the task record.
pub(super) fn record_task_acceptance_row(
    connection: &Connection,
    turn_id: i64,
    event: &crate::timeline::SessionEventRecord,
) -> Result<bool> {
    ensure!(
        matches!(
            event.detail,
            crate::timeline::SessionEventKind::TaskStarted { .. }
        ),
        "task acceptance requires a task start notice"
    );
    write_task_row(connection, Some(turn_id), event)
}

fn write_task_row(
    connection: &Connection,
    turn_id: Option<i64>,
    event: &crate::timeline::SessionEventRecord,
) -> Result<bool> {
    ensure!(
        event.owner.session_id() == event.session_id,
        "task notice crosses session ownership"
    );
    let owner = match event.owner.exchange_id() {
        Some(exchange_id) => NoticeOwner::Exchange {
            session_id: &event.session_id,
            exchange_id: super::admission::row_id(exchange_id)?,
            turn_id,
        },
        None => {
            ensure!(
                turn_id.is_none(),
                "a standalone task notice cannot own a turn"
            );
            NoticeOwner::Session(&event.session_id)
        }
    };
    let (kind, heading, body_text) = task_notice_parts(&event.detail)?;
    let body_text = body_text.filter(|body| !body.trim().is_empty());
    let body = body_text
        .map(|body| -> Result<_> {
            Ok(NoticeBody {
                stream_id: format!(
                    "notice-task:{}:{}:{}",
                    event.session_id.len(),
                    event.session_id,
                    event.id
                ),
                end_byte: u64::try_from(body.len())?,
            })
        })
        .transpose()?;
    let detail = crate::codec::to_string(&event.detail)?;
    let (_, inserted) = write_row(
        connection,
        NoticeRowWrite {
            owner,
            item_id: Some(&event.id),
            detail_json: Some(&detail),
            display_at_ms: event.created_at_ms,
            heading: &heading,
            body: body.as_ref(),
            kind: NoticeKind::Status(kind),
        },
    )?;
    if inserted && let Some((body, body_text)) = body.as_ref().zip(body_text) {
        super::content::append_prepared(connection, &body.stream_id, 0, 0, body_text)?;
    }
    Ok(inserted)
}

fn task_notice_parts(
    detail: &crate::timeline::SessionEventKind,
) -> Result<(StatusNotice, String, Option<&str>)> {
    use crate::timeline::SessionEventKind;

    let parts = match detail {
        SessionEventKind::TaskStarted { start, prompt } => (
            StatusNotice::TaskStarted,
            start.heading(),
            Some(prompt.as_str()),
        ),
        SessionEventKind::TaskAdvancement { message } => {
            let (heading, body) = message.split_once('\n').unwrap_or((message, ""));
            (
                StatusNotice::TaskAdvancement,
                heading.to_owned(),
                Some(body),
            )
        }
        SessionEventKind::TaskFinished { outcome } => {
            use crate::task::TaskOutcomeState;
            let kind = match outcome.state {
                TaskOutcomeState::Complete => StatusNotice::TaskCompleted,
                TaskOutcomeState::Cancelled => StatusNotice::TaskCancelled,
            };
            let mut heading = crate::buffer::projection::session_event_text(detail);
            if let Some(newline) = heading.find('\n') {
                heading.truncate(newline);
            }
            (kind, heading, Some(outcome.summary.as_str()))
        }
        _ => bail!("task notice requires a task event"),
    };
    Ok(parts)
}

/// Read the visible task notice detail for its session-local identity.
pub(super) fn task_row(
    connection: &Connection,
    session_id: &str,
    item_id: &str,
) -> Result<Option<crate::timeline::SessionEventRecord>> {
    let mut rows = read_task_rows(
        connection,
        "item_id = ?2",
        params![session_id, item_id],
        session_id,
    )?;
    Ok(rows.pop())
}

/// Read task records for a session or for one of its exchanges in display order.
pub(super) fn task_rows(
    connection: &Connection,
    session_id: &str,
    exchange_id: Option<i64>,
) -> Result<Vec<crate::timeline::SessionEventRecord>> {
    match exchange_id {
        Some(exchange_id) => read_task_rows(
            connection,
            "exchange_id = ?2",
            params![session_id, exchange_id],
            session_id,
        ),
        None => read_task_rows(connection, "1", [session_id], session_id),
    }
}

fn read_task_rows(
    connection: &Connection,
    owner: &str,
    parameters: impl rusqlite::Params,
    session_id: &str,
) -> Result<Vec<crate::timeline::SessionEventRecord>> {
    use crate::timeline::{SessionEventRecord, TimelineOwner};

    let mut statement = connection.prepare_cached(&format!(
        "SELECT item_id, exchange_id, display_at_ms, coalesce(projected_detail_json, detail_json) FROM notice
         WHERE session_id = ?1 AND {owner} AND kind IN (0, 1, 2, 3)
           AND detail_json IS NOT NULL AND item_id IS NOT NULL AND retired_at_ms IS NULL
         ORDER BY display_at_ms, id"
    ))?;
    let mut rows = statement.query(parameters)?;
    let mut events = Vec::new();
    while let Some(row) = rows.next()? {
        let exchange_id: Option<i64> = row.get(1)?;
        let owner = match exchange_id {
            Some(exchange_id) => TimelineOwner::Exchange {
                session_id: session_id.to_owned(),
                exchange_id: exchange_id.to_string(),
                node_count: 0,
            },
            None => TimelineOwner::session(session_id),
        };
        events.push(SessionEventRecord {
            id: row.get(0)?,
            session_id: session_id.to_owned(),
            owner,
            created_at_ms: row.get(2)?,
            detail: crate::codec::from_str(&row.get::<_, String>(3)?)?,
        });
    }
    Ok(events)
}

/// Update or retire the saved heading for the exact task operation.
pub(super) fn apply_task_row_disposition(
    connection: &Connection,
    session_id: &str,
    item_id: &str,
    at_ms: i64,
    detail: Option<&crate::timeline::SessionEventKind>,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "notice writes require an owner transaction"
    );
    if let Some(detail) = detail {
        let (_, heading, _) = task_notice_parts(detail)?;
        let projected = crate::codec::to_string(detail)?;
        connection.execute(
            "UPDATE notice SET heading = ?3, projected_detail_json = ?4
             WHERE session_id = ?1 AND item_id = ?2 AND kind = 1 AND retired_at_ms IS NULL",
            params![session_id, item_id, heading, projected],
        )?;
    } else {
        connection.execute(
            "UPDATE notice SET retired_at_ms = ?3 WHERE session_id = ?1 AND item_id = ?2
               AND kind = 1 AND retired_at_ms IS NULL",
            params![session_id, item_id, at_ms],
        )?;
    }
    Ok(())
}

/// Read current exchange notices in source order within each requested exchange.
pub(super) fn current_for_exchanges(
    connection: &Connection,
    exchange_ids: &[i64],
) -> Result<Vec<Notice>> {
    if exchange_ids.is_empty() {
        return Ok(Vec::new());
    }
    let ids = serde_json::to_string(exchange_ids)?;
    read_current(
        connection,
        "exchange_id IN (SELECT value FROM json_each(?1))",
        [&ids],
    )
}

/// Read the standalone notices for a session in source order.
pub(super) fn current_for_session(
    connection: &Connection,
    session_id: &str,
) -> Result<Vec<Notice>> {
    read_current(
        connection,
        "session_id = ?1 AND exchange_id IS NULL",
        [session_id],
    )
}

/// Resolve a current notice within the requested local timeline.
pub(super) fn current_for_session_by_id(
    connection: &Connection,
    session_id: &str,
    notice_id: i64,
) -> Result<Option<Notice>> {
    let mut rows = read_current(
        connection,
        "session_id = ?1 AND id = ?2
         AND (exchange_id IS NULL OR EXISTS(
             SELECT 1 FROM exchange WHERE id = notice.exchange_id AND history_disposition = 0
                 AND retracted_at_ms IS NULL
         ))",
        params![session_id, notice_id],
    )?;
    Ok(rows.pop())
}

fn read_current(
    connection: &Connection,
    owner: &str,
    parameters: impl rusqlite::Params,
) -> Result<Vec<Notice>> {
    let mut statement = connection.prepare_cached(&format!(
        "SELECT id, exchange_id, turn_id, display_at_ms, kind, heading, body_stream_id,
                body_end_byte, path, plan_id, plan_revision, artifact_id, tool_item_id
         FROM notice WHERE {owner} AND retired_at_ms IS NULL
           AND kind NOT BETWEEN 18 AND 21 AND (exchange_id IS NOT NULL OR kind NOT IN (0, 1, 2))
         ORDER BY exchange_id, display_at_ms, kind, id"
    ))?;
    let mut rows = statement.query(parameters)?;
    let mut notices = Vec::new();
    while let Some(row) = rows.next()? {
        let stream: Option<String> = row.get(6)?;
        let end_byte: Option<i64> = row.get(7)?;
        let body = match (stream, end_byte) {
            (Some(stream_id), Some(end_byte)) => Some(NoticeBody {
                stream_id,
                end_byte: u64::try_from(end_byte)?,
            }),
            (None, None) => None,
            _ => bail!("notice has an incomplete body range"),
        };
        let id = row.get(0)?;
        let display_at_ms = row.get(3)?;
        notices.push(Notice {
            id,
            exchange_id: row.get(1)?,
            turn_id: row.get(2)?,
            tool_item_id: row.get(12)?,
            display_at_ms,
            heading: row.get(5)?,
            body,
            kind: NoticeKind::from_row(row)?,
        });
    }
    Ok(notices)
}

impl NoticeKind {
    fn columns(&self) -> StoredNoticeKind<'_> {
        let mut stored = StoredNoticeKind {
            code: 0,
            path: None,
            plan_id: None,
            plan_revision: None,
            artifact_id: None,
        };
        match self {
            Self::Status(kind) => stored.code = kind.storage_code(),
            Self::File { path } => {
                stored.code = 9;
                stored.path = Some(path);
            }
            Self::Plan {
                activity,
                plan_id,
                revision,
                review,
            } => {
                stored.code = activity.storage_code();
                stored.plan_id = Some(plan_id);
                stored.plan_revision = Some(*revision);
                stored.artifact_id = *review;
            }
            Self::ImplementationReport(id) => {
                stored.code = 15;
                stored.artifact_id = Some(*id);
            }
            Self::HostFileChange(id) => {
                stored.code = 16;
                stored.artifact_id = Some(*id);
            }
        }
        stored
    }

    fn from_row(row: &Row<'_>) -> Result<Self> {
        let code = row.get::<_, i64>(4)?;
        let path = row.get::<_, Option<String>>(8)?;
        let plan_id = row.get::<_, Option<String>>(9)?;
        let revision = row.get::<_, Option<u32>>(10)?;
        let artifact = row.get::<_, Option<ArtifactId>>(11)?;
        let kind = match code {
            0..=8 | 17 | 21
                if path.is_none()
                    && plan_id.is_none()
                    && revision.is_none()
                    && artifact.is_none() =>
            {
                Self::Status(StatusNotice::decode_storage_code(code)?)
            }
            9 if plan_id.is_none() && revision.is_none() && artifact.is_none() => Self::File {
                path: path.context("file notice is missing its path")?,
            },
            10..=14 | 18..=20 if path.is_none() => Self::Plan {
                activity: PlanNotice::decode_storage_code(code)?,
                plan_id: plan_id.context("plan notice is missing its plan")?,
                revision: revision.context("plan notice is missing its revision")?,
                review: artifact,
            },
            15 | 16 if path.is_none() && plan_id.is_none() && revision.is_none() => {
                let id = artifact.context("structured notice is missing its artifact")?;
                if code == 15 {
                    Self::ImplementationReport(id)
                } else {
                    Self::HostFileChange(id)
                }
            }
            0..=21 => bail!("invalid notice payload for code {code}"),
            _ => return Err(UnknownStateCode::new("notice kind", code).into()),
        };
        Ok(kind)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    #[test]
    fn keyed_notice_replays_without_selecting_and_reads_in_display_order() -> Result<()> {
        let mut connection = database()?;
        let owner = NoticeOwner::Session("parent");
        let notice = |item_id, heading, display_at_ms| NoticeRowWrite {
            owner,
            item_id: Some(item_id),
            detail_json: None,
            display_at_ms,
            heading,
            body: None,
            kind: NoticeKind::Status(StatusNotice::TaskCancelled),
        };
        connection.authorizer(Some(|request: AuthContext<'_>| match request.action {
            AuthAction::Select => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
        let transaction = connection.transaction()?;
        let recent = insert_row(&transaction, notice("later", "Recent", 20))?;
        let first = insert_row(&transaction, notice("earlier", "First", 10))?;
        let second = insert_row(&transaction, notice("tie", "Second", 10))?;
        assert_eq!(
            insert_row(&transaction, notice("earlier", "First", 10))?,
            first
        );
        assert!(insert_row(&transaction, notice("earlier", "Changed", 10)).is_err());
        transaction.commit()?;
        connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        let rows = current_for_session(&connection, "parent")?;
        assert_eq!(
            rows.iter().map(|row| row.id).collect::<Vec<_>>(),
            [first, second, recent]
        );
        Ok(())
    }

    #[test]
    fn saved_notice_rejects_unknown_storage_code() -> Result<()> {
        let connection = database()?;
        connection.execute(
            "INSERT INTO notice (session_id, display_at_ms, kind, heading)
             VALUES ('parent', 1, 513, 'Future notice')",
            [],
        )?;
        let error = current_for_session(&connection, "parent").unwrap_err();
        assert_eq!(
            error.downcast_ref::<UnknownStateCode>(),
            Some(&UnknownStateCode::new("notice kind", 513)),
        );
        Ok(())
    }

    fn database() -> Result<Connection> {
        #[expect(
            clippy::disallowed_methods,
            reason = "exercise the disposable entity schema"
        )]
        let connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", "ON")?;
        connection.execute_batch(include_str!("schema_v110.sql"))?;
        connection.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES ('parent', 'workspace', 'Notice session', 0, 'mock', '{}', 0, 1, 2);",
        )?;
        Ok(connection)
    }
}
