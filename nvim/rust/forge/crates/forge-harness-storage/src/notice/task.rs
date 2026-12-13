use super::{NoticeBody, NoticeKind, NoticeOwner, NoticeRowWrite, StatusNotice, write_row};
use crate::{Result};
use crate::ensure;\nuse crate::bail;
use rusqlite::{Connection, params};
/// Commit the task record and its addressed display row in the caller's transaction.
pub fn record_task_row(
    connection: &Connection,
    turn_id: Option<i64>,
    event: &forge_exchange::timeline::SessionEventRecord,
) -> Result<()> {
    write_task_row(connection, turn_id, event)?;
    Ok(())
}

/// Record the accepted task input at its original durable turn boundary.
///
/// An identical retry preserves the original visible timestamp. Report whether
/// this transaction introduced the task record.
pub fn record_task_acceptance_row(
    connection: &Connection,
    session_id: &str,
    review_only: bool,
    turn_id: i64,
    event: &forge_exchange::timeline::SessionEventRecord,
) -> Result<bool> {
    ensure!(
        matches!(
            event.detail,
            forge_exchange::timeline::SessionEventKind::TaskStarted { .. }
        ),
        "task acceptance requires a task start notice"
    );
    let inserted = write_task_row(connection, Some(turn_id), event)?;
    set_acceptance_visibility(connection, session_id, &event.id, review_only, inserted)?;
    Ok(inserted)
}

fn write_task_row(
    connection: &Connection,
    turn_id: Option<i64>,
    event: &forge_exchange::timeline::SessionEventRecord,
) -> Result<bool> {
    ensure!(
        event.owner.session_id() == event.session_id,
        "task notice crosses session ownership"
    );
    let owner = match event.owner.exchange_id() {
        Some(exchange_id) => NoticeOwner::Exchange {
            session_id: &event.session_id,
            exchange_id: crate::identity::row_id(exchange_id)?,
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
    let detail = forge_protocol::codec::to_string(&event.detail)?;
    let (_, inserted) = write_row(
        connection,
        NoticeRowWrite {
            owner,
            item_id: Some(&event.id),
            detail_json: Some(&detail),
            display_at_ms: event.created_at_ms,
            heading: &heading,
            body: body.as_ref().zip(body_text),
            kind: NoticeKind::Status(kind),
        },
    )?;
    Ok(inserted)
}

fn task_notice_parts(
    detail: &forge_exchange::timeline::SessionEventKind,
) -> Result<(StatusNotice, String, Option<&str>)> {
    use forge_exchange::timeline::SessionEventKind;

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
            use forge_exchange::task::TaskOutcomeState;
            let kind = match outcome.state {
                TaskOutcomeState::Complete => StatusNotice::TaskCompleted,
                TaskOutcomeState::Cancelled => StatusNotice::TaskCancelled,
            };
            let mut heading = outcome.summary_text();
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
pub fn task_row(
    connection: &Connection,
    session_id: &str,
    item_id: &str,
) -> Result<Option<forge_exchange::timeline::SessionEventRecord>> {
    let mut rows = read_task_rows(
        connection,
        "item_id = ?2",
        params![session_id, item_id],
        session_id,
    )?;
    Ok(rows.pop())
}

/// Read task records for a session or for one of its exchanges in display order.
pub fn task_rows(
    connection: &Connection,
    session_id: &str,
    exchange_id: Option<i64>,
) -> Result<Vec<forge_exchange::timeline::SessionEventRecord>> {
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
) -> Result<Vec<forge_exchange::timeline::SessionEventRecord>> {
    use forge_exchange::timeline::{SessionEventRecord, TimelineOwner};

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
            detail: forge_protocol::codec::from_str(&row.get::<_, String>(3)?)?,
        });
    }
    Ok(events)
}

/// Update or retire the saved heading for the exact task operation.
pub fn apply_task_row_disposition(
    connection: &Connection,
    session_id: &str,
    item_id: &str,
    at_ms: i64,
    detail: Option<&forge_exchange::timeline::SessionEventKind>,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "notice writes require an owner transaction"
    );
    if let Some(detail) = detail {
        let (_, heading, _) = task_notice_parts(detail)?;
        let projected = forge_protocol::codec::to_string(detail)?;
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

/// Preserve the original visibility on a repeated task-start admission.
fn set_acceptance_visibility(
    transaction: &Connection,
    session_id: &str,
    event_id: &str,
    review_only: bool,
    inserted: bool,
) -> Result<()> {
    let matched = transaction.execute(
        "UPDATE notice SET retired_at_ms = CASE WHEN ?3 THEN display_at_ms ELSE NULL END
             WHERE session_id = ?1 AND item_id = ?2
               AND (?4 OR (retired_at_ms IS NOT NULL) = ?3)",
        params![session_id, event_id, review_only, inserted],
    )?;
    ensure!(matched == 1, "task entry retry changed its presentation");
    Ok(())
}
