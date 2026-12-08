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
});

/// Identify the activity that opens an exact saved plan revision.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) enum PlanNotice {
    Submitted,
    RevisionRequested,
    Accepted,
    Rejected,
    RevisionStopped,
}

stored_state!(PlanNotice {
    Submitted = 10,
    RevisionRequested = 11,
    Accepted = 12,
    Rejected = 13,
    RevisionStopped = 14,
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

/// Locate the notice in transcript source order.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Ord, PartialEq, PartialOrd, Serialize)]
pub(super) struct NoticePosition {
    pub(super) source_event_id: i64,
    pub(super) relative: RelativePosition,
    pub(super) introduction_event_id: i64,
}

/// Position the notice before its anchor or at the anchor.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Ord, PartialEq, PartialOrd, Serialize)]
pub(super) enum RelativePosition {
    BeforeAnchor,
    AtAnchor,
}

stored_state!(RelativePosition {
    BeforeAnchor = 0,
    AtAnchor = 1,
});

impl NoticePosition {
    /// Locate a standalone publication at its introducing event.
    pub(super) fn at(event_id: i64) -> Self {
        Self {
            source_event_id: event_id,
            relative: RelativePosition::AtAnchor,
            introduction_event_id: event_id,
        }
    }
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
    pub(super) position: NoticePosition,
    pub(super) display_at_ms: i64,
    pub(super) heading: String,
    pub(super) body: Option<NoticeBody>,
    pub(super) kind: NoticeKind,
}

/// Supply the display data introduced by the owning history write.
pub(super) struct NoticeWrite<'notice> {
    pub(super) owner: NoticeOwner<'notice>,
    pub(super) position: NoticePosition,
    pub(super) display_at_ms: i64,
    pub(super) heading: &'notice str,
    pub(super) body: Option<&'notice NoticeBody>,
    pub(super) kind: NoticeKind,
}

/// Save the exact review discussion associated with a displayed plan revision.
#[derive(Deserialize, Serialize)]
pub(super) struct PlanReviewDetail {
    overall_comment: Option<String>,
    annotation: Vec<crate::plan::PlanAnnotation>,
    /// Keep the exact patch the provider submitted for this revision.
    pub(super) artifact: Option<crate::exchange::ArtifactChange>,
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

/// Write a plan lifecycle notice with the exact revision and its captured review details.
pub(super) fn record_plan(
    connection: &Connection,
    data_root: &Path,
    event_id: i64,
    turn_id: Option<i64>,
    title: &str,
    event: &crate::plan::PlanLifecycleRecord,
    submission: Option<&crate::exchange::ArtifactChange>,
) -> Result<()> {
    use crate::plan::PlanLifecycleKind;
    let activity = match event.kind {
        PlanLifecycleKind::Created | PlanLifecycleKind::RevisionCreated => PlanNotice::Submitted,
        PlanLifecycleKind::ChangesRequested => PlanNotice::RevisionRequested,
        PlanLifecycleKind::Accepted => PlanNotice::Accepted,
        PlanLifecycleKind::Cancelled => PlanNotice::Rejected,
        PlanLifecycleKind::RevisionStopped => PlanNotice::RevisionStopped,
        PlanLifecycleKind::QuestionAsked
        | PlanLifecycleKind::QuestionAnswered
        | PlanLifecycleKind::QuestionWithdrawn => return Ok(()),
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
    {
        let detail = PlanReviewDetail {
            overall_comment: event.overall_comment.clone(),
            annotation: event.annotation.clone(),
            artifact: submission.cloned(),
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
    };
    insert(
        connection,
        NoticeWrite {
            owner,
            position: NoticePosition::at(event_id),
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

/// Record the exact plan revision and patch submitted from an implementation turn.
pub(super) fn record_amendment(
    connection: &Connection,
    data_root: &Path,
    event_id: i64,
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
    };
    let objects = ObjectStore::open(data_root)?;
    let review = artifact_put(connection, &objects, &serde_json::to_vec(&detail)?)?;
    insert(
        connection,
        NoticeWrite {
            owner: NoticeOwner::invocation(session_id, &anchor.exchange_id, amendment.turn_id)?,
            position: NoticePosition::at(event_id),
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

/// Insert a notice and refresh its exchange heading flag in the same transaction.
pub(super) fn insert(connection: &Connection, notice: NoticeWrite<'_>) -> Result<i64> {
    ensure!(
        !connection.is_autocommit(),
        "notice writes require an owner transaction"
    );
    let (session_id, exchange_id, turn_id) = match notice.owner {
        NoticeOwner::Session(session_id) => (session_id, None, None),
        NoticeOwner::Exchange {
            session_id,
            exchange_id,
            turn_id,
        } => (session_id, Some(exchange_id), turn_id),
    };
    let kind = notice.kind.columns();
    let stream = notice.body.map(|body| &body.stream_id);
    let end_byte = notice
        .body
        .map(|body| i64::try_from(body.end_byte))
        .transpose()?;
    let id = connection.query_row(
        "INSERT INTO notice (
            session_id, exchange_id, turn_id, display_at_ms, kind, heading,
            body_stream_id, body_end_byte, path, plan_id, plan_revision, artifact_id,
            source_event_id, source_relative_position, introduction_event_id
         ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13, ?14, ?15)
         RETURNING id",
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
            notice.position.source_event_id,
            notice.position.relative.storage_code(),
            notice.position.introduction_event_id,
        ],
        |row| row.get(0),
    )?;
    if let Some(exchange_id) = exchange_id {
        refresh_exchange_summary(connection, exchange_id)?;
    }
    Ok(id)
}

/// Retire the prior implementation report in the replacement transaction.
pub(super) fn retire_implementation_report(
    connection: &Connection,
    exchange_id: i64,
    retired_at_ms: i64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "notice writes require an owner transaction"
    );
    connection.execute(
        "UPDATE notice SET retired_at_ms = ?1
         WHERE exchange_id = ?2 AND kind = 15 AND retired_at_ms IS NULL",
        params![retired_at_ms, exchange_id],
    )?;
    refresh_exchange_summary(connection, exchange_id)
}

/// Retire standalone task notices displaced by an undo boundary.
pub(super) fn retire_standalone_tasks(
    connection: &Connection,
    session_id: &str,
    first_removed_opening: i64,
    retired_at_ms: i64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "notice writes require an owner transaction"
    );
    connection.execute(
        "UPDATE notice SET retired_at_ms = ?3
         WHERE session_id = ?1 AND exchange_id IS NULL AND source_event_id >= ?2
           AND kind IN (0, 1, 2, 3) AND retired_at_ms IS NULL",
        params![session_id, first_removed_opening, retired_at_ms],
    )?;
    Ok(())
}

/// Place same-turn plan submissions before the response produced by that turn.
pub(super) fn place_turn_results(
    connection: &Connection,
    exchange_id: i64,
    response_source_event_id: Option<i64>,
) -> Result<()> {
    let Some(response) = response_source_event_id else {
        return Ok(());
    };
    ensure!(
        !connection.is_autocommit(),
        "notice writes require an owner transaction"
    );
    connection.execute(
        "UPDATE notice SET source_event_id = ?2, source_relative_position = 0
         WHERE exchange_id = ?1 AND kind = 10
           AND turn_id = (SELECT turn_id FROM session_event WHERE event_id = ?2 AND exchange_id = ?1)
           AND introduction_event_id >= ?2 AND retired_at_ms IS NULL",
        params![exchange_id, response],
    )?;
    Ok(())
}

/// Publish one terminal notice, reusing the row already written for its source event.
pub(super) fn record_turn_status(
    connection: &Connection,
    owner: NoticeOwner<'_>,
    event_id: i64,
    display_at_ms: i64,
    kind: StatusNotice,
    heading: &str,
) -> Result<()> {
    let NoticeOwner::Exchange {
        session_id,
        exchange_id,
        ..
    } = owner
    else {
        bail!("terminal notice requires a turn owner");
    };
    let previous: Option<String> = connection
        .query_row(
            "SELECT heading FROM notice WHERE session_id = ?1 AND exchange_id = ?2
           AND introduction_event_id = ?3 AND kind = ?4",
            params![session_id, exchange_id, event_id, kind.storage_code()],
            |row| row.get(0),
        )
        .optional()?;
    if let Some(previous) = previous {
        ensure!(
            previous == heading,
            "terminal notice changed its saved headline"
        );
        return Ok(());
    }
    insert(
        connection,
        NoticeWrite {
            owner,
            position: NoticePosition::at(event_id),
            display_at_ms,
            heading,
            body: None,
            kind: NoticeKind::Status(kind),
        },
    )?;
    Ok(())
}

/// Persist a task headline and optional body at its retained source boundary.
pub(super) fn record_task(
    connection: &Connection,
    event_id: i64,
    turn_id: Option<i64>,
    event: &crate::timeline::SessionEventRecord,
) -> Result<()> {
    use crate::timeline::SessionEventKind;

    let exchange_id = event
        .owner
        .exchange_id()
        .map(super::admission::row_id)
        .transpose()?;
    let (kind, text, body) = match &event.detail {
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
            let mut text = crate::buffer::projection::session_event_text(&event.detail);
            if let Some(newline) = text.find('\n') {
                text.truncate(newline);
            }
            (kind, text, Some(outcome.summary.as_str()))
        }
        _ => bail!("task notice requires a task event"),
    };
    let owner = match exchange_id {
        Some(exchange_id) => NoticeOwner::Exchange {
            session_id: &event.session_id,
            exchange_id,
            turn_id,
        },
        None if kind == StatusNotice::TaskCancelled => NoticeOwner::Session(&event.session_id),
        None => return Ok(()),
    };
    let body = body
        .filter(|text| !text.trim().is_empty())
        .map(|text| -> Result<_> {
            let stream_id = format!("notice-body:{event_id}");
            super::content::append(connection, &stream_id, 0, text)?;
            Ok(NoticeBody {
                stream_id,
                end_byte: u64::try_from(text.len())?,
            })
        })
        .transpose()?;
    insert(
        connection,
        NoticeWrite {
            owner,
            position: NoticePosition::at(event_id),
            display_at_ms: event.created_at_ms,
            heading: &text,
            body: body.as_ref(),
            kind: NoticeKind::Status(kind),
        },
    )?;
    Ok(())
}

/// Refresh or retire an already displayed task approval after its terminal decision.
pub(super) fn apply_task_disposition(
    connection: &Connection,
    event_id: i64,
    exchange_id: i64,
    at_ms: i64,
    detail: Option<&crate::timeline::SessionEventKind>,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "notice writes require an owner transaction"
    );
    if let Some(detail) = detail {
        let heading = crate::buffer::projection::session_event_text(detail);
        connection.execute(
            "UPDATE notice SET heading = ?3
             WHERE exchange_id = ?1 AND introduction_event_id = ?2 AND kind = 1 AND retired_at_ms IS NULL",
            params![exchange_id, event_id, heading],
        )?;
    } else {
        connection.execute(
            "UPDATE notice SET retired_at_ms = ?3
             WHERE exchange_id = ?1 AND introduction_event_id = ?2 AND kind = 1 AND retired_at_ms IS NULL",
            params![exchange_id, event_id, at_ms],
        )?;
    }
    refresh_exchange_summary(connection, exchange_id)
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

fn refresh_exchange_summary(connection: &Connection, exchange_id: i64) -> Result<()> {
    connection.execute(
        "UPDATE exchange_summary
         SET timeline_has_notices = EXISTS (
             SELECT 1 FROM notice WHERE exchange_id = ?1 AND retired_at_ms IS NULL
         )
         WHERE exchange_id = ?1",
        [exchange_id],
    )?;
    Ok(())
}

fn read_current(
    connection: &Connection,
    owner: &str,
    parameters: impl rusqlite::Params,
) -> Result<Vec<Notice>> {
    let mut statement = connection.prepare_cached(&format!(
        "SELECT id, exchange_id, turn_id, display_at_ms, kind, heading, body_stream_id,
                body_end_byte, path, plan_id, plan_revision, artifact_id, source_event_id,
                source_relative_position, introduction_event_id
         FROM notice WHERE {owner} AND retired_at_ms IS NULL
         ORDER BY exchange_id, source_event_id, source_relative_position, introduction_event_id, id"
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
        notices.push(Notice {
            id: row.get(0)?,
            exchange_id: row.get(1)?,
            turn_id: row.get(2)?,
            position: NoticePosition {
                source_event_id: row.get(12)?,
                relative: RelativePosition::decode_storage_code(row.get(13)?)?,
                introduction_event_id: row.get(14)?,
            },
            display_at_ms: row.get(3)?,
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
            0..=8 | 17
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
            10..=14 if path.is_none() => Self::Plan {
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
            0..=17 => bail!("invalid notice payload for code {code}"),
            _ => return Err(UnknownStateCode::new("notice kind", code).into()),
        };
        Ok(kind)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn replacement_report_updates_the_summary_and_preserves_the_old_artifact_reference()
    -> Result<()> {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        let detail = transaction.query_row(
            "INSERT INTO artifact (storage_kind, object_key, byte_length)
             VALUES ('object', 'stored', 0) RETURNING id",
            [],
            |row| row.get(0),
        )?;
        let owner = NoticeOwner::Exchange {
            session_id: "parent",
            exchange_id: 1,
            turn_id: None,
        };
        let first = insert(
            &transaction,
            NoticeWrite {
                owner,
                position: at(20),
                display_at_ms: 51,
                heading: "First report",
                body: None,
                kind: NoticeKind::ImplementationReport(detail),
            },
        )?;
        assert!(has_notices(&transaction)?);
        retire_implementation_report(&transaction, 1, 52)?;
        assert!(!has_notices(&transaction)?);
        assert!(current_for_exchanges(&transaction, &[1])?.is_empty());
        let second = insert(
            &transaction,
            NoticeWrite {
                owner,
                position: at(30),
                display_at_ms: 52,
                heading: "Second report",
                body: None,
                kind: NoticeKind::ImplementationReport(detail),
            },
        )?;
        transaction.commit()?;
        assert!(has_notices(&connection)?);
        let current = current_for_exchanges(&connection, &[1])?;
        assert_eq!(current.len(), 1);
        assert_eq!(current[0].id, second);
        assert_eq!(current[0].kind, NoticeKind::ImplementationReport(detail));
        let retired: (i64, ArtifactId) = connection.query_row(
            "SELECT retired_at_ms, artifact_id FROM notice WHERE id = ?1",
            [first],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        assert_eq!(retired, (52, detail));
        Ok(())
    }

    #[test]
    fn standalone_notices_sort_by_source_position_without_event_rows() -> Result<()> {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        let owner = NoticeOwner::Session("parent");
        let file = insert(
            &transaction,
            NoticeWrite {
                owner,
                position: at(40),
                display_at_ms: 3,
                heading: "settings.toml",
                body: None,
                kind: NoticeKind::File {
                    path: "settings.toml".into(),
                },
            },
        )?;
        let body = NoticeBody {
            stream_id: "status:39".into(),
            end_byte: 9,
        };
        let status = insert(
            &transaction,
            NoticeWrite {
                owner,
                position: NoticePosition {
                    source_event_id: 40,
                    relative: RelativePosition::BeforeAnchor,
                    introduction_event_id: 42,
                },
                display_at_ms: 4,
                heading: "Task started",
                body: Some(&body),
                kind: NoticeKind::Status(StatusNotice::TaskStarted),
            },
        )?;
        transaction.commit()?;
        let standalone = current_for_session(&connection, "parent")?;
        assert_eq!(
            standalone
                .iter()
                .map(|notice| notice.id)
                .collect::<Vec<_>>(),
            [status, file]
        );
        assert_eq!(standalone[0].body, Some(body));
        assert!(current_for_exchanges(&connection, &[1])?.is_empty());
        Ok(())
    }

    #[test]
    fn saved_notice_rejects_unknown_storage_code() -> Result<()> {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        transaction.execute(
            "INSERT INTO notice (session_id, display_at_ms, kind, heading, source_event_id,
                                 source_relative_position, introduction_event_id)
             VALUES ('parent', 1, 513, 'Future notice', 1, 1, 1)",
            [],
        )?;
        transaction.commit()?;
        let error = current_for_session(&connection, "parent").unwrap_err();
        assert_eq!(
            error.downcast_ref::<UnknownStateCode>(),
            Some(&UnknownStateCode::new("notice kind", 513)),
        );
        Ok(())
    }

    #[test]
    fn plan_submission_anchors_to_its_own_turn_response() -> Result<()> {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO plan (id, session_id, title, state, draft_revision)
             VALUES ('plan', 'parent', 'Plan', 3, 1);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
             VALUES (1, 1, 'mock', 1, 3), (2, 1, 'mock', 1, 3);
             INSERT INTO session_event (event_id, session_id, exchange_id, turn_id, kind, occurred_at_ms)
             VALUES (10, 'parent', 1, 1, 'message_opened', 4);",
        )?;
        for (turn, event_id, revision) in [(1, 11, 1), (2, 12, 2)] {
            insert(
                &transaction,
                NoticeWrite {
                    owner: NoticeOwner::Exchange {
                        session_id: "parent",
                        exchange_id: 1,
                        turn_id: Some(turn),
                    },
                    position: NoticePosition::at(event_id),
                    display_at_ms: 4,
                    heading: "Plan submitted",
                    body: None,
                    kind: NoticeKind::Plan {
                        activity: PlanNotice::Submitted,
                        plan_id: "plan".into(),
                        revision,
                        review: None,
                    },
                },
            )?;
        }
        place_turn_results(&transaction, 1, Some(10))?;
        transaction.commit()?;
        let notices = current_for_exchanges(&connection, &[1])?;
        assert_eq!(
            notices[0].position,
            NoticePosition {
                source_event_id: 10,
                relative: RelativePosition::BeforeAnchor,
                introduction_event_id: 11
            },
        );
        assert_eq!(notices[1].position, NoticePosition::at(12));
        assert!(matches!(
            notices[0].kind,
            NoticeKind::Plan { revision: 1, .. }
        ));
        assert!(matches!(
            notices[1].kind,
            NoticeKind::Plan { revision: 2, .. }
        ));
        Ok(())
    }

    fn at(id: i64) -> NoticePosition {
        NoticePosition {
            source_event_id: id,
            relative: RelativePosition::AtAnchor,
            introduction_event_id: id,
        }
    }

    fn has_notices(connection: &Connection) -> Result<bool> {
        Ok(connection.query_row(
            "SELECT timeline_has_notices FROM exchange_summary WHERE exchange_id = 1",
            [],
            |row| row.get(0),
        )?)
    }

    fn database() -> Result<Connection> {
        let connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", "ON")?;
        connection.execute_batch(include_str!("schema_v108.sql"))?;
        connection.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES ('parent', 'workspace', 'Notice session', 0, 'mock', '{}', 0, 1, 2);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_source_event_id,
                                   closed_at_ms, opening_kind)
             VALUES (1, 'parent', 3, 1, 1, 2, 0);
             INSERT INTO exchange_summary (
                 exchange_id, exchange_outcome, thinking_has_detail, tool_count,
                 tool_success_count, tool_failure_count, tool_denial_count, check_has_detail,
                 check_run_count, check_definition_count, check_definition_passed_count,
                 check_case_count, check_case_passed_count, agent_count, agent_completed_count,
                 agent_tool_count, agent_tool_success_count, agent_tool_denial_count,
                 checklist_item_count, checklist_completed_count, checklist_superseded_count,
                 timeline_has_notices
             ) VALUES (1, 3, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);",
        )?;
        Ok(connection)
    }
}
