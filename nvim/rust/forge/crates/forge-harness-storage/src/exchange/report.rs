//! Resolve report placement from the notice recorded for the owning exchange.
use super::ExchangeOwner;
use crate::artifact::record::{ArtifactId, artifact_get, artifact_put};
use crate::ensure;
use crate::identity::row_id;
use crate::objects::ObjectStore;
use crate::{Context, Result};
use forge_exchange::ExchangeNode;
use forge_plan::implementation_report::ImplementationReport;
use rusqlite::{Connection, OptionalExtension, params};

/// Resolve the newest source placement visible in this exchange snapshot.
pub fn visible(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
) -> Result<Option<(i64, ExchangeNode)>> {
    let row: Option<(i64, String)> = connection
        .query_row(
            "SELECT display_at_ms, detail_json FROM notice
         WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 15 AND retired_at_ms IS NULL
         ORDER BY display_at_ms DESC, id DESC LIMIT 1",
            params![owner.session_id, row_id(owner.exchange_id)?],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    row.map(|(position, details)| {
        Ok((
            position,
            ExchangeNode::ImplementationReport {
                id: format!("{}:implementation-report", owner.exchange_id),
                reference: serde_json::from_str(&details)?,
                report: None,
            },
        ))
    })
    .transpose()
}

/// Implementation report placed at the tail of the settled invocation.
pub struct ImplementationReportHistory<'exchange> {
    pub exchange: &'exchange forge_exchange::Exchange,
    pub turn_id: &'exchange str,
    pub node: &'exchange forge_exchange::ExchangeNode,
}

/// Read the immutable content addressed by a visible implementation report notice.
pub fn read_saved(
    connection: &Connection,
    objects: &ObjectStore,
    id: ArtifactId,
) -> Result<ImplementationReport> {
    let retained = artifact_get(connection, id)?
        .with_context(|| format!("implementation report has no artifact {id}"))?;
    Ok(serde_json::from_slice(&retained.read(objects, None)?)?)
}

/// Commit one report at the source boundary of the invocation that authorized it.
pub fn record(
    connection: &Connection,
    objects: &ObjectStore,
    session: &str,
    history: &ImplementationReportHistory<'_>,
    now: i64,
    closing: bool,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "an implementation report requires a task transaction"
    );
    let exchange = history.exchange;
    ensure!(
        exchange.session_id == session,
        "implementation report lost its owning session"
    );
    ensure!(
        exchange.turn.iter().any(|turn| {
            turn.provider().scope.turn_id.as_str() == history.turn_id
                && matches!(
                    turn.state(),
                    forge_exchange::turn::TurnState::Finished {
                        outcome: forge_exchange::turn::TurnOutcome::Completed {
                            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                        }
                    }
                )
        }),
        "implementation report has no normally completed invocation"
    );
    let ExchangeNode::ImplementationReport {
        id,
        reference,
        report: Some(report),
    } = history.node
    else {
        crate::bail!("implementation report has no prepared immutable content");
    };
    ensure!(
        id == &format!("{}:implementation-report", exchange.id),
        "implementation report crosses its original exchange"
    );
    let details = serde_json::to_string(reference)?;
    let notice_id = format!("{id}:{}", history.turn_id);
    let exchange_id = row_id(&exchange.id)?;
    if exchange.is_finished() && !closing {
        let previous: Option<String> = connection.query_row(
            "SELECT detail_json FROM notice WHERE session_id = ?1 AND exchange_id = ?2 AND item_id = ?3",
            params![session, exchange_id, notice_id],
            |row| row.get(0),
        ).optional()?;
        ensure!(
            previous.as_deref() == Some(details.as_str()),
            "implementation report cannot move into a settled exchange"
        );
        return Ok(());
    }
    let retained = artifact_put(connection, objects, &serde_json::to_vec(report)?)?;
    ensure!(
        retained.content.object_key == reference.object_id,
        "implementation report changed its captured bytes"
    );
    // An identical retry keeps the original row and cannot retire a later report.
    let (written, artifact): (i64, ArtifactId) = connection
        .query_row(
            "INSERT INTO notice (session_id, exchange_id, turn_id, display_at_ms, kind, heading,
                             artifact_id, item_id, detail_json)
         VALUES (?1, ?2, ?3, ?4, 15, ?5, ?6, ?7, ?8)
         ON CONFLICT(session_id, item_id) WHERE item_id IS NOT NULL DO UPDATE
            SET detail_json = notice.detail_json
         WHERE notice.exchange_id = excluded.exchange_id AND notice.turn_id = excluded.turn_id
            AND notice.kind = excluded.kind AND notice.detail_json = excluded.detail_json
         RETURNING id, artifact_id",
            params![
                session,
                exchange_id,
                row_id(history.turn_id)?,
                now,
                reference.summary(),
                retained.id,
                notice_id,
                details
            ],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?
        .context("implementation report retry changed its immutable content")?;
    if artifact == retained.id {
        connection.execute(
            "UPDATE notice SET retired_at_ms = ?1
             WHERE exchange_id = ?2 AND id != ?3 AND kind = 15 AND retired_at_ms IS NULL",
            params![now, exchange_id, written],
        )?;
        connection.execute(
            "UPDATE exchange_summary SET timeline_has_notices = 1 WHERE exchange_id = ?1",
            [exchange_id],
        )?;
    } else {
        connection.execute("DELETE FROM artifact WHERE id = ?1", [retained.id])?;
    }
    Ok(())
}
