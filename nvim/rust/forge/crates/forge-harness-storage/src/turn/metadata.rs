//! Apply model, diagnostic and elapsed time facts under the addressed turn.
use super::TurnOwner;
use crate::{
    identity::row_id,
    notice::{self, NoticeOwner, StatusNotice},
};
use crate::{Context, Result};
use crate::ensure;
use forge_exchange::{
    TerminalTurn,
    turn::{TurnMetadataChange, TurnMetadataEdit, TurnState},
};
use rusqlite::{Connection, OptionalExtension, params};

pub fn write_metadata(
    owner: TurnOwner<'_>,
    connection: &Connection,
    edit: &TurnMetadataEdit,
    now_ms: i64,
) -> Result<()> {
    let turn_id = row_id(owner.turn_id)?;
    let exchange_id = row_id(owner.exchange_id)?;
    let finished = matches!(edit.state, TurnState::Finished { .. });
    match &edit.change {
        TurnMetadataChange::Model { previous, model } => {
            let changed = connection.execute(
                "UPDATE turn SET model_id = ?3, resolved_model_json = ?4
                     WHERE id = ?1 AND exchange_id = ?2 AND resolved_model_json IS ?5
                       AND (finished_at_ms IS NOT NULL) = ?6",
                params![
                    turn_id,
                    exchange_id,
                    model.model_id.as_str(),
                    serde_json::to_string(model)?,
                    previous.as_ref().map(serde_json::to_string).transpose()?,
                    finished,
                ],
            )?;
            ensure!(changed == 1, "model changed its retained predecessor");
        }
        TurnMetadataChange::Diagnostic { position, error } => {
            let started_at_ms: Option<i64> = connection.query_row(
                    "UPDATE turn SET diagnostics_json = json_insert(diagnostics_json, '$[#]', json(?3))
                     WHERE id = ?1 AND exchange_id = ?2 AND json_array_length(diagnostics_json) = ?4
                       AND (finished_at_ms IS NOT NULL) = ?5 RETURNING started_at_ms",
                    params![
                        turn_id,
                        exchange_id,
                        serde_json::to_string(error)?,
                        i64::try_from(*position)?,
                        finished,
                    ],
                    |row| row.get(0),
                ).optional()?.context("diagnostic changed its retained predecessor")?;
            if started_at_ms.is_some() {
                notice::record_turn_status_row(
                    connection,
                    NoticeOwner::invocation(owner.session_id, owner.exchange_id, owner.turn_id)?,
                    &format!("turn:{turn_id}:diagnostic:{position}"),
                    now_ms,
                    StatusNotice::TurnDiagnostic,
                    &format!("Provider turn error: {error}"),
                )?;
            }
        }
    }
    Ok(())
}

pub fn record_model_activity(
    connection: &Connection,
    owner: TurnOwner<'_>,
    terminal: &TerminalTurn,
) -> Result<()> {
    connection.execute(
        "UPDATE turn SET estimated_model_active_ms = ?2, native_model_active_ms = ?3 WHERE id = ?1",
        rusqlite::params![
            row_id(owner.turn_id)?,
            terminal.estimated_model_active_ms,
            terminal.native_model_active_ms,
        ],
    )?;

    Ok(())
}

pub fn close_elapsed(
    connection: &Connection,
    owner: TurnOwner<'_>,
    terminal: &TerminalTurn,
) -> Result<i64> {
    let changed = connection.execute(
        "UPDATE exchange SET observed_elapsed_ms = max(observed_elapsed_ms, ?3)
         WHERE session_id = ?1 AND id = ?2",
        rusqlite::params![
            owner.session_id,
            row_id(owner.exchange_id)?,
            i64::try_from(terminal.elapsed_ms)?,
        ],
    )?;
    ensure!(changed == 1, "native completion lost its owning exchange");
    row_id(owner.turn_id)
}
