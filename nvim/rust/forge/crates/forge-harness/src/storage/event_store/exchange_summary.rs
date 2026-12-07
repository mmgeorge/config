use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, Row, params};

use super::{
    exchange::ExchangeOwner,
    projection::{
        ExchangeSummary, refresh_exchange_summary, summarize_exchange, summarize_live_exchange,
    },
};
use crate::{codec, exchange::Exchange, storage::SqliteStore};

pub(super) struct StoredExchangeSummary {
    pub(super) exchange_id: String,
    pub(super) opening_event_id: i64,
    pub(super) closing_event_id: i64,
    pub(super) summary: ExchangeSummary,
}

const TERMINAL: &str = "owner.state IN ('complete', 'failed', 'cancelled', 'interrupted')";
const CURRENT: &str = "NOT EXISTS (SELECT 1 FROM session_event AS rolled_back
    WHERE rolled_back.exchange_id = owner.id AND rolled_back.kind = 'exchange_rolled_back')";

impl SqliteStore {
    /// Test whether this session has a settled summary for the exact exchange.
    pub(crate) fn has_exchange_summary(&self, session_id: &str, exchange_id: &str) -> Result<bool> {
        let sql = format!(
            "SELECT EXISTS (
                SELECT 1 FROM exchange AS owner JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
                WHERE owner.session_id = ?1 AND owner.id = ?2 AND {TERMINAL}
            )",
        );
        let mut statement = self.connection.prepare_cached(&sql)?;
        Ok(statement.query_row(params![session_id, exchange_id], |row| row.get(0))?)
    }
}

/// Read collapsed local history in source order.
pub(super) fn read_local(
    connection: &Connection,
    session_id: &str,
) -> Result<Vec<StoredExchangeSummary>> {
    let sql = format!(
        "SELECT saved.exchange_id, saved.opening_event_id, saved.closing_event_id, saved.summary
         FROM exchange AS owner JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
         WHERE owner.session_id = ?1 AND {TERMINAL} AND {CURRENT}
         ORDER BY saved.opening_event_id",
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query([session_id])?;
    let mut summaries = Vec::new();
    while let Some(row) = rows.next()? {
        summaries.push(read(row)?);
    }
    Ok(summaries)
}

pub(super) fn read_one(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
) -> Result<Option<StoredExchangeSummary>> {
    let sql = format!(
        "SELECT saved.exchange_id, saved.opening_event_id, saved.closing_event_id, saved.summary
         FROM exchange AS owner JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
         WHERE owner.session_id = ?1 AND owner.id = ?2 AND {TERMINAL} AND {CURRENT}",
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query(params![session_id, exchange_id])?;
    rows.next()?.map(read).transpose()
}

/// Record the collapsed snapshot in the transaction that commits the exchange close.
pub(super) fn write_closed(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    closing_event_id: i64,
    live: Option<&Exchange>,
) -> Result<()> {
    let opening_event_id = connection
        .prepare_cached(
            "SELECT event_id FROM session_event
             WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_opened'",
        )?
        .query_row(params![owner.session_id, owner.exchange_id], |row| {
            row.get(0)
        })?;
    let summary = build(connection, owner, opening_event_id, closing_event_id, live)?;
    connection.execute(
        "INSERT INTO exchange_summary (exchange_id, opening_event_id, closing_event_id, summary)
         VALUES (?1, ?2, ?3, ?4)
         ON CONFLICT(exchange_id) DO UPDATE SET
            closing_event_id = excluded.closing_event_id,
            summary = excluded.summary",
        params![
            owner.exchange_id,
            opening_event_id,
            closing_event_id,
            summary
        ],
    )?;
    refresh_parent(connection, owner.exchange_id)
}

/// Remove the collapsed row when the exchange itself is retracted.
pub(super) fn remove(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "summary retraction requires a transaction"
    );
    connection.execute(
        "DELETE FROM exchange_summary WHERE exchange_id = ?2
         AND EXISTS (SELECT 1 FROM exchange WHERE session_id = ?1 AND id = ?2)",
        params![owner.session_id, owner.exchange_id],
    )?;
    refresh_parent(connection, owner.exchange_id)
}

/// Refresh collapsed facts through the latest source event while preserving the close boundary.
pub(super) fn refresh_closed(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "summary refresh requires a transaction"
    );
    refresh_local(connection, owner)?;
    refresh_parent(connection, owner.exchange_id)
}

/// Refresh the collapsed managed-agent outcome under the exact assigning exchange.
pub(super) fn refresh_parent(connection: &Connection, child_exchange_id: &str) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "parent summary refresh requires a transaction"
    );
    let parent: Option<(String, String)> = connection
        .prepare_cached(
            "SELECT parent.session_id, parent.id
             FROM delegation AS edge JOIN exchange AS parent ON parent.id = edge.parent_exchange_id
             JOIN exchange_summary AS saved ON saved.exchange_id = parent.id
             WHERE edge.child_exchange_id = ?1",
        )?
        .query_row([child_exchange_id], |row| Ok((row.get(0)?, row.get(1)?)))
        .optional()?;
    if let Some((session_id, exchange_id)) = parent {
        refresh_local(
            connection,
            ExchangeOwner {
                session_id: &session_id,
                exchange_id: &exchange_id,
            },
        )?;
    }
    Ok(())
}

fn refresh_local(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<()> {
    let sql = format!(
        "SELECT saved.opening_event_id, saved.closing_event_id, saved.summary
         FROM exchange AS owner JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
         WHERE owner.session_id = ?1 AND owner.id = ?2 AND {TERMINAL}",
    );
    let address = connection
        .prepare_cached(&sql)?
        .query_row(params![owner.session_id, owner.exchange_id], |row| {
            Ok((row.get(0)?, row.get(1)?, row.get::<_, String>(2)?))
        })
        .optional()?;
    let Some((opening_event_id, closing_event_id, previous)) = address else {
        return Ok(());
    };
    let previous = codec::from_str(&previous)
        .with_context(|| format!("decode summary for exchange {}", owner.exchange_id))?;
    let refreshed = refresh_exchange_summary(
        connection,
        owner.session_id,
        owner.exchange_id,
        opening_event_id,
        closing_event_id,
        &previous,
    )
    .with_context(|| format!("refresh summary for exchange {}", owner.exchange_id))?;
    let summary = codec::to_string(&refreshed)?;
    connection.execute(
        "UPDATE exchange_summary SET summary = ?2 WHERE exchange_id = ?1 AND summary != ?2",
        params![owner.exchange_id, summary],
    )?;
    Ok(())
}

fn build(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    opening_event_id: i64,
    closing_event_id: i64,
    live: Option<&Exchange>,
) -> Result<String> {
    let summary = if let Some(exchange) = live {
        summarize_live_exchange(connection, exchange, opening_event_id, closing_event_id)
    } else {
        summarize_exchange(
            connection,
            owner.session_id,
            owner.exchange_id,
            opening_event_id,
            closing_event_id,
        )
    }
    .with_context(|| format!("summarize exchange {}", owner.exchange_id))?;
    Ok(codec::to_string(&summary)?)
}

fn read(row: &Row<'_>) -> Result<StoredExchangeSummary> {
    let exchange_id: String = row.get(0)?;
    let json: String = row.get(3)?;
    let summary = codec::from_str(&json)
        .with_context(|| format!("decode summary for exchange {exchange_id}"))?;
    Ok(StoredExchangeSummary {
        exchange_id,
        opening_event_id: row.get(1)?,
        closing_event_id: row.get(2)?,
        summary,
    })
}
