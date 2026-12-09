use anyhow::Result;
use rusqlite::Connection;

use super::admission;

/// Identify terminal turn evidence for storage regressions.
pub(super) struct RetainedTurn {
    pub(super) session_id: String,
    pub(super) exchange_id: String,
    pub(super) details: super::turn::TurnFinish,
}

/// Read one turn's finish without reconstructing its event sequence.
pub(super) fn turn_finish(connection: &Connection, turn_id: &str) -> Result<Option<RetainedTurn>> {
    use rusqlite::OptionalExtension;

    let owner: Option<(String, String)> = connection
        .query_row(
            "SELECT exchange.session_id, exchange.id
         FROM turn JOIN exchange ON exchange.id = turn.exchange_id WHERE turn.id = ?1",
            [admission::row_id(turn_id)?],
            |row| Ok((row.get(0)?, admission::read_id(row, 1)?)),
        )
        .optional()?;
    let Some((session_id, exchange_id)) = owner else {
        return Ok(None);
    };
    let turn = super::turn::TurnOwner {
        session_id: &session_id,
        exchange_id: &exchange_id,
        turn_id,
    };
    Ok(
        super::turn::record::retained_finish(connection, turn)?.map(|(_, details)| RetainedTurn {
            session_id,
            exchange_id,
            details,
        }),
    )
}
