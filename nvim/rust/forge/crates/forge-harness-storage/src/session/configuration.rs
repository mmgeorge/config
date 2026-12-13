//! Preserve pending cross-store configuration effects across restart.
use crate::{Context, Result};
use crate::ensure;
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde::{Serialize, de::DeserializeOwned};

/// Persist the intent before applying any settings outside history.
pub fn stage(transaction: &Connection, id: &str, effect: &impl Serialize) -> Result<()> {
    let effect = serde_json::to_string(effect)?;
    let changed = transaction.execute(
        "UPDATE session SET configuration_operation_json = ?2
         WHERE id = ?1 AND deleted = 0 AND configuration_operation_json IS NULL",
        params![id, effect],
    )?;
    ensure!(changed == 1, "a configuration intent requires recovery");

    Ok(())
}

/// Acknowledge only the operation whose external writes succeeded.
pub fn acknowledge(connection: &mut Connection, id: &str, operation: &str) -> Result<()> {
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    let changed = transaction.execute(
        "UPDATE session SET configuration_operation_json = NULL WHERE id = ?1 AND deleted = 0
         AND json_extract(configuration_operation_json, '$.intent.id') = ?2",
        params![id, operation],
    )?;
    ensure!(
        changed == 1,
        "configuration intent changed before acknowledgement"
    );
    transaction.commit()?;

    Ok(())
}

pub fn pending<Effect: DeserializeOwned>(
    connection: &Connection,
    id: &str,
) -> Result<Option<Effect>> {
    let payload = connection
        .query_row(
            "SELECT configuration_operation_json FROM session WHERE id = ?1 AND deleted = 0",
            [id],
            |row| row.get::<_, Option<String>>(0),
        )
        .optional()?
        .flatten();
    let Some(payload) = payload else {
        return Ok(None);
    };
    let effect: Effect =
        serde_json::from_str(&payload).context("decode pending configuration effect")?;

    Ok(Some(effect))
}
