use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::Serialize;

use crate::{
    exchange::Exchange,
    storage::SqliteStore,
    turn::{Turn, TurnOutcome},
};

use super::super::turn::TurnOwner;

#[derive(Serialize)]
struct RestartAccess {
    start_event_id: i64,
    presentation_turn_id: String,
    label: String,
}

impl SqliteStore {
    /// Retain a changed restart policy in its initial native-start commit.
    pub(in crate::storage) fn write_event_restart_access(
        connection: &Connection,
        exchange: &Exchange,
        previous: Option<&Turn>,
        turn: &Turn,
        occurred_at_ms: i64,
    ) -> Result<()> {
        // Split sections derive attempt membership from their source items.
        if exchange.has_follow_up() {
            return Ok(());
        }
        let Some(previous) = previous else {
            return Ok(());
        };
        let Some(label) = turn.restarted_access_after(previous) else {
            return Ok(());
        };
        let preceding = TurnOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
            turn_id: previous.provider().scope.turn_id.as_str(),
        };
        let timing = preceding
            .timing(connection)?
            .context("restart access has no prior timing evidence")?
            .1;
        ensure!(
            timing.native_started_at_ms.is_some()
                && timing.access_label.as_deref() == previous.access_label()
                && preceding
                    .retained_finish(connection)?
                    .is_some_and(|finish| finish.outcome == TurnOutcome::Interrupted),
            "restart access lost its interrupted predecessor"
        );
        let local_turn_id = turn.provider().scope.turn_id.as_str();
        let start_event_id = connection.query_row(
            "SELECT event_id FROM session_event WHERE turn_id = ?1 AND session_id = ?2 AND exchange_id = ?3
             AND kind = 'turn_timing' AND json_extract(details, '$.native_started_at_ms') IS NOT NULL
             ORDER BY event_id LIMIT 1",
            params![local_turn_id, exchange.session_id, exchange.id], |row| row.get(0),
        ).context("restart access has no positive native start")?;
        let marker = RestartAccess {
            start_event_id,
            presentation_turn_id: turn.id().to_owned(),
            label: label.to_owned(),
        };
        let details = serde_json::to_string(&marker)?;
        let retained: Option<(String, String, String)> = connection.query_row(
            "SELECT session_id, exchange_id, details FROM session_event WHERE turn_id = ?1 AND kind = 'turn_restart_access'",
            [local_turn_id], |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        ).optional()?;
        if let Some((session_id, exchange_id, retained)) = retained {
            ensure!(
                session_id == exchange.session_id
                    && exchange_id == exchange.id
                    && retained == details,
                "restart access changed its retained identity or label"
            );
            return Ok(());
        }
        connection.execute(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms, details)
             VALUES (?1, ?2, ?3, 'turn_restart_access', ?4, ?5)",
            params![exchange.session_id, exchange.id, local_turn_id, occurred_at_ms, details],
        )?;
        Ok(())
    }
}
