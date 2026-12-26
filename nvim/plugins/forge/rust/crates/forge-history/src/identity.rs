use crate::ensure;
use crate::{Context, Result};
use rusqlite::{Row, types::Type};

/// Qualify a workflow question identity by the session that emitted it.
pub(crate) fn question_id(session_id: &str, id: &str) -> String {
    format!("{}:{session_id}{id}", session_id.len())
}

/// Decode the decimal transport identity to the integer used by the state tables.
pub fn row_id(identity: &str) -> Result<i64> {
    let id: i64 = identity
        .parse()
        .context("expected a SQLite-allocated identity")?;
    ensure!(
        id > 0 && id.to_string() == identity,
        "invalid SQLite identity"
    );
    Ok(id)
}

/// Decode an integer row ID into its lossless decimal transport form.
pub(crate) fn read_id(row: &Row<'_>, column: usize) -> rusqlite::Result<String> {
    stored_id(column, row.get::<_, i64>(column)?)
}

/// Decode a nullable integer row ID into its decimal transport form when present.
pub(crate) fn read_optional_id(row: &Row<'_>, column: usize) -> rusqlite::Result<Option<String>> {
    row.get::<_, Option<i64>>(column)?
        .map(|id| stored_id(column, id))
        .transpose()
}

fn stored_id(column: usize, id: i64) -> rusqlite::Result<String> {
    if id > 0 {
        return Ok(id.to_string());
    }
    Err(rusqlite::Error::FromSqlConversionFailure(
        column,
        Type::Integer,
        std::io::Error::new(
            std::io::ErrorKind::InvalidData,
            "row identity must be positive",
        )
        .into(),
    ))
}
