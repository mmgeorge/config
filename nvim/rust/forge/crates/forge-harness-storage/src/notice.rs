//! Commit keyed status, tool and task notices and hydrate their original display rows.
mod plan;
mod task;
use crate::{
    artifact::record::ArtifactId,
    state_code::{StoredState, UnknownStateCode},
    stored_state,
};
use anyhow::{Context, Result, bail, ensure};
pub use plan::{PlanReviewDetail, read_plan_review, record_amendment_row, record_plan_row};
use rusqlite::{Connection, OptionalExtension, Row, params};
use serde::{Deserialize, Serialize};
pub use task::{
    apply_task_row_disposition, record_task_acceptance_row, record_task_row, task_row, task_rows,
};
/// Identify a settled task or turn status notice.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub enum StatusNotice {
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
pub enum PlanNotice {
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
pub enum NoticeKind {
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
pub enum NoticeOwner<'session> {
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
    pub fn invocation(session_id: &'session str, exchange: &str, turn: &str) -> Result<Self> {
        Ok(Self::Exchange {
            session_id,
            exchange_id: crate::identity::row_id(exchange)?,
            turn_id: Some(crate::identity::row_id(turn)?),
        })
    }
}

/// Reference the visible extent of a saved text stream.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct NoticeBody {
    pub stream_id: String,
    pub end_byte: u64,
}

/// Present one notice without consulting its source event.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Notice {
    pub id: i64,
    pub exchange_id: Option<i64>,
    pub turn_id: Option<i64>,
    /// Tool group that owns this notice, when present.
    #[serde(default)]
    pub tool_item_id: Option<String>,
    pub display_at_ms: i64,
    pub heading: String,
    pub body: Option<NoticeBody>,
    pub kind: NoticeKind,
}

/// Prepare one notice owned by a session or exchange in entity history.
pub struct NoticeRowWrite<'notice> {
    /// Session and optional exchange and turn that own the row.
    pub owner: NoticeOwner<'notice>,
    /// Domain identity used for exact retries within the session.
    pub item_id: Option<&'notice str>,
    /// Structured task detail retained for explicit workflow inspection.
    pub detail_json: Option<&'notice str>,
    /// Timestamp used to order saved display rows.
    pub display_at_ms: i64,
    /// User-visible heading.
    pub heading: &'notice str,
    /// Optional saved body and its stable display address.
    pub body: Option<(&'notice NoticeBody, &'notice str)>,
    /// Display kind and historical action data.
    pub kind: NoticeKind,
}

/// Write a notice with its durable owner and optional replay identity.
///
/// The caller supplies an existing write transaction. An identical keyed retry
/// returns the original row ID. A conflicting retry fails without changing
/// the saved notice.
pub fn insert_row(connection: &Connection, notice: NoticeRowWrite<'_>) -> Result<i64> {
    Ok(write_row(connection, notice)?.0)
}

/// Save a timed-out approval and its body under the exact original tool.
pub fn record_approval_timeout(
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
    write_row(
        connection,
        NoticeRowWrite {
            owner,
            item_id: Some(&key),
            detail_json: None,
            display_at_ms,
            heading,
            body: (!detail.is_empty()).then_some((&body, detail)),
            kind: NoticeKind::Status(StatusNotice::ApprovalTimeout),
        },
    )?;
    Ok(())
}

pub fn write_row(connection: &Connection, notice: NoticeRowWrite<'_>) -> Result<(i64, bool)> {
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
    let stream = notice.body.map(|(body, _)| body.stream_id.as_str());
    let end_byte = notice
        .body
        .map(|(body, _)| i64::try_from(body.end_byte))
        .transpose()?;
    let body = notice.body.map(|(_, text)| text);
    let inserted = connection.query_row(
        "INSERT INTO notice (
            session_id, exchange_id, turn_id, display_at_ms, kind, heading, body_stream_id,
            body_end_byte, path, plan_id, plan_revision, artifact_id, item_id, detail_json, tool_item_id, body_text
         ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13, ?14, ?15, ?16)
         ON CONFLICT(session_id, item_id) WHERE item_id IS NOT NULL DO NOTHING
         RETURNING id",
        params![session_id, exchange_id, turn_id, notice.display_at_ms, kind.code, notice.heading,
            stream, end_byte, kind.path, kind.plan_id, kind.plan_revision, kind.artifact_id,
            notice.item_id, notice.detail_json, tool_item_id, body],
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
           AND artifact_id IS ?12 AND detail_json IS ?14 AND tool_item_id IS ?15
           AND body_text IS ?16 RETURNING id",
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
                tool_item_id,
                body,
            ],
            |row| row.get(0),
        )
        .optional()?
        .context("notice retry conflicts with its saved row")?;
    Ok((id, false))
}

/// Retire standalone task notices displaced by an undo boundary.
pub fn retire_standalone_tasks(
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
pub fn record_turn_status_row(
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

/// Read current exchange notices in source order within each requested exchange.
pub fn current_for_exchanges(connection: &Connection, exchange_ids: &[i64]) -> Result<Vec<Notice>> {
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
pub fn current_for_session(connection: &Connection, session_id: &str) -> Result<Vec<Notice>> {
    read_current(
        connection,
        "session_id = ?1 AND exchange_id IS NULL",
        [session_id],
    )
}

/// Resolve a current notice within the requested local timeline.
pub fn current_for_session_by_id(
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
        connection.execute_batch(include_str!("schema.sql"))?;
        connection.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES ('parent', 'workspace', 'Notice session', 0, 'mock', '{}', 0, 1, 2);",
        )?;
        Ok(connection)
    }
}
