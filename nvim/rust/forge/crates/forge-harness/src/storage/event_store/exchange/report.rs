use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use crate::exchange::ExchangeNode;
use crate::plan::implementation_report::{ImplementationReport, ImplementationReportRef};
use crate::storage::ImplementationReportHistory;
use crate::storage::objects::ObjectStore;

use super::super::{
    artifact::record::{ArtifactId, artifact_get, artifact_put},
    notice::{self, NoticeKind, NoticeOwner, NoticePosition, NoticeWrite},
    turn::TurnOwner,
};
use super::ExchangeOwner;

#[cfg(test)]
mod tests;

/// Write an implementation report's history notice at its committed source placement.
pub(in crate::storage::event_store) fn record_notice(
    connection: &Connection,
    objects: &ObjectStore,
    owner: NoticeOwner<'_>,
    position: NoticePosition,
    display_at_ms: i64,
    reference: &ImplementationReportRef,
    report: &ImplementationReport,
) -> Result<i64> {
    let NoticeOwner::Exchange { exchange_id, .. } = owner else {
        anyhow::bail!("implementation report requires an exchange");
    };
    let retained = artifact_put(connection, objects, &serde_json::to_vec(report)?)?;
    ensure!(
        retained.content.object_key == reference.object_id,
        "implementation report changed its captured bytes"
    );
    notice::retire_implementation_report(connection, exchange_id, display_at_ms)?;
    notice::insert(
        connection,
        NoticeWrite {
            owner,
            position,
            display_at_ms,
            heading: &reference.summary(),
            body: None,
            kind: NoticeKind::ImplementationReport(retained.id),
        },
    )
}

/// Read the immutable content addressed by a visible implementation report notice.
pub(in crate::storage::event_store) fn read_saved(
    connection: &Connection,
    objects: &ObjectStore,
    id: ArtifactId,
) -> Result<ImplementationReport> {
    let retained = artifact_get(connection, id)?
        .with_context(|| format!("implementation report has no artifact {id}"))?;
    Ok(serde_json::from_slice(&retained.read(objects, None)?)?)
}

/// Commit one report at the source boundary of the invocation that authorized it.
pub(in crate::storage) fn record(
    connection: &Connection,
    objects: &ObjectStore,
    session: &str,
    history: &ImplementationReportHistory<'_>,
    now: i64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "an implementation report requires a task transaction"
    );
    let owner = ExchangeOwner {
        session_id: session,
        exchange_id: history.exchange_id,
    };
    let turn = TurnOwner {
        session_id: session,
        exchange_id: history.exchange_id,
        turn_id: history.turn_id,
    };
    ensure!(
        turn.retained_finish(connection)?
            .is_some_and(|finish| matches!(
                finish.outcome,
                crate::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal
                }
            )),
        "implementation report has no normally completed invocation"
    );
    let ExchangeNode::ImplementationReport {
        id,
        reference,
        report: Some(report),
    } = history.node
    else {
        anyhow::bail!("implementation report has no prepared immutable content");
    };
    ensure!(
        id == &format!("{}:implementation-report", history.exchange_id),
        "implementation report crosses its original exchange"
    );
    let details = serde_json::to_string(reference)?;
    let previous: Option<String> = connection.query_row(
        "SELECT details FROM session_event WHERE session_id=?1 AND exchange_id=?2 AND turn_id=?3
         AND kind='implementation_report_recorded' AND item_id=?4",
        params![session, history.exchange_id, history.turn_id, id], |row| row.get(0),
    ).optional()?;
    if let Some(previous) = previous {
        ensure!(
            previous == details,
            "implementation report retry changed its immutable content"
        );
        return Ok(());
    }
    ensure!(
        crate::exchange::ExchangeOutcome::try_from(owner.state(connection)?).is_err(),
        "implementation report cannot move into a settled exchange"
    );
    let event_id: i64 = connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, ?3, ?4, 'implementation_report_recorded', ?5, ?6) RETURNING event_id",
        params![session, history.exchange_id, history.turn_id, id, now, details], |row| row.get(0),
    )?;
    record_notice(
        connection,
        objects,
        NoticeOwner::invocation(session, history.exchange_id, history.turn_id)?,
        NoticePosition::at(event_id),
        now,
        reference,
        report,
    )?;
    Ok(())
}

/// Resolve the newest source placement visible in this exchange snapshot.
pub(super) fn visible(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<Option<(i64, ExchangeNode)>> {
    let row: Option<(i64, String, String)> = connection.query_row(
        "SELECT event_id, item_id, details FROM session_event WHERE session_id=?1 AND exchange_id=?2
         AND kind='implementation_report_recorded' AND event_id<=?3 ORDER BY event_id DESC LIMIT 1",
        params![owner.session_id, owner.exchange_id, cutoff],
        |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
    ).optional()?;
    row.map(|(position, id, details)| {
        Ok((
            position,
            ExchangeNode::ImplementationReport {
                id,
                reference: serde_json::from_str(&details)?,
                report: None,
            },
        ))
    })
    .transpose()
}
