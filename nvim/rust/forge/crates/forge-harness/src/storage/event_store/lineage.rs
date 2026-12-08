use std::collections::HashSet;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use super::{admission, turn};

/// Provider boundary selected from the newest visible exchange.
#[derive(Debug, PartialEq, Eq)]
pub(super) enum ForkSelection {
    /// The lineage has no exchange opening.
    NoProviderWork,
    /// The newest exchange exists and has no visible turn request.
    ExchangeWithoutTurn(String),
    /// The selected request has no visible matching finish.
    Pending(TurnRequest),
    /// The selected request and its matching finish are visible.
    Settled(TurnFinish),
}

/// Inclusive event range for one history owner.
#[derive(Debug, PartialEq, Eq)]
pub(super) struct VisibleRange {
    /// Session that owns events in the range, possibly a tombstoned ancestor.
    pub(super) session_id: String,
    /// Greatest visible event ID, with `i64::MAX` for the source's own history.
    pub(super) through_event_id: i64,
}

/// Visible exchange identity and the event that established its order.
#[derive(Debug, PartialEq, Eq)]
pub(super) struct ExchangeOpening {
    /// Opening event ID.
    pub(super) event_id: i64,
    /// Exchange identity.
    pub(super) exchange_id: String,
}

/// Local turn identity pinned before any provider response.
#[derive(Debug, PartialEq, Eq)]
pub(super) struct TurnRequest {
    /// Session that owns the turn.
    pub(super) session_id: String,
    /// Exchange that owns the turn.
    pub(super) exchange_id: String,
    /// Local turn identity.
    pub(super) turn_id: String,
    /// Request event ID.
    pub(super) event_id: i64,
}

/// Durable finish record used to pin a selected turn and recover its checkpoint.
#[derive(Debug, PartialEq, Eq)]
pub(super) struct TurnFinish {
    /// Session that owns the turn.
    pub(super) session_id: String,
    /// Exchange that owns the turn.
    pub(super) exchange_id: String,
    /// Local turn identity.
    pub(super) turn_id: String,
    /// Finish event ID to use as the inclusive cutoff.
    pub(super) event_id: i64,
    /// Time at which execution ended according to the retained finish.
    pub(super) occurred_at_ms: i64,
    /// Stored finish payload, including the outcome and any provider checkpoint.
    pub(super) details: Option<turn::TurnFinish>,
}

impl TurnFinish {
    /// Resolve the native checkpoint without moving the committed display boundary.
    pub(super) fn native_checkpoint(
        &self,
        connection: &Connection,
    ) -> Result<Option<forge_provider_api::CheckpointId>> {
        let Some(details) = &self.details else {
            return Ok(None);
        };
        if let Some(checkpoint) = &details.checkpoint_id {
            return Ok(Some(checkpoint.clone()));
        }
        let owner = turn::TurnOwner {
            session_id: &self.session_id,
            exchange_id: &self.exchange_id,
            turn_id: &self.turn_id,
        };
        let Some(receipt) = owner.collection(connection)? else {
            return Ok(None);
        };
        ensure!(
            receipt.result().outcome() == details.outcome,
            "collected turn changed its finish outcome"
        );
        Ok(receipt.result().checkpoint_id().cloned())
    }
}

/// Resolve visible ranges from the source to its ancestors in the caller's SQLite snapshot.
///
/// An unpinned edge contributes no inherited history. Tombstoned ancestors may contribute
/// retained events. Missing sessions, cycles, and cutoffs outside the parent's history fail.
pub(super) fn visible_ranges(connection: &Connection, source: &str) -> Result<Vec<VisibleRange>> {
    let mut seen = HashSet::new();
    let mut ancestry = Vec::new();
    let mut session_id = source.to_owned();
    // Read the full chain so an unpinned edge cannot conceal malformed ancestry.
    loop {
        ensure!(
            seen.insert(session_id.clone()),
            "fork lineage cycle at session {session_id}"
        );
        let edge = super::session::record::history_edge(connection, &session_id)?;
        let cutoff = edge
            .as_ref()
            .and_then(|edge| edge.source_turn_id)
            .map(|turn_id| {
                turn_finish(connection, &turn_id.to_string())?
                    .map(|finish| finish.event_id)
                    .context("fork source turn has no retained finish")
            })
            .transpose()?;
        ancestry.push((session_id, cutoff));
        let Some(edge) = edge else {
            break;
        };
        session_id = edge.source_session_id;
    }

    // Validate each edge against the parent's own view before clipping the source's view.
    let mut event_owner =
        connection.prepare_cached("SELECT session_id FROM session_event WHERE event_id = ?1")?;
    for (index, (child, cutoff)) in ancestry.iter().enumerate() {
        let Some(cutoff) = *cutoff else {
            continue;
        };
        let owner: String = event_owner
            .query_row([cutoff], |row| row.get(0))
            .with_context(|| format!("read fork cutoff {cutoff} for session {child}"))?;
        let mut visible = false;
        for (ancestor, inherited_cutoff) in &ancestry[index + 1..] {
            if *ancestor == owner {
                visible = true;
                break;
            }
            if inherited_cutoff.is_none_or(|inherited_cutoff| cutoff > inherited_cutoff) {
                break;
            }
        }
        ensure!(
            visible,
            "fork cutoff {cutoff} for session {child} is outside its parent's history"
        );
    }

    let mut ranges = Vec::new();
    let mut through_event_id = i64::MAX;
    for (session_id, cutoff) in ancestry {
        ranges.push(VisibleRange {
            session_id,
            through_event_id,
        });
        let Some(cutoff) = cutoff else {
            break;
        };
        through_event_id = through_event_id.min(cutoff);
    }
    Ok(ranges)
}

/// Seek the most recently opened exchange in the supplied snapshot ranges.
pub(super) fn newest_exchange_opening(
    connection: &Connection,
    ranges: &[VisibleRange],
) -> Result<Option<ExchangeOpening>> {
    let mut statement = connection.prepare_cached(
        "SELECT opened.event_id, opened.exchange_id FROM session_event AS opened
         WHERE opened.session_id = ?1 AND opened.kind = 'exchange_opened' AND opened.event_id <= ?2
           AND NOT EXISTS (
               SELECT 1 FROM session_event AS retired
               WHERE retired.exchange_id = opened.exchange_id AND retired.kind = 'exchange_rolled_back'
                 AND retired.event_id <= ?2
           )
           AND NOT EXISTS (
               SELECT 1 FROM session_event AS retracted
               WHERE retracted.exchange_id = opened.exchange_id AND retracted.kind = 'exchange_retracted'
                 AND retracted.event_id <= ?2
           )
         ORDER BY opened.event_id DESC LIMIT 1",
    )?;
    latest_in_ranges(ranges, |range| {
        Ok(statement
            .query_row(params![range.session_id, range.through_event_id], |row| {
                let event_id = row.get(0)?;
                Ok((
                    event_id,
                    ExchangeOpening {
                        event_id,
                        exchange_id: admission::read_id(row, 1)?,
                    },
                ))
            })
            .optional()?)
    })
}

/// Seek the latest requested turn in a visible exchange using the same snapshot as its opening.
pub(super) fn newest_requested_turn(
    connection: &Connection,
    ranges: &[VisibleRange],
    exchange_id: &str,
) -> Result<Option<TurnRequest>> {
    let exchange_row_id = admission::row_id(exchange_id)?;
    let mut statement = connection.prepare_cached(
        "SELECT event_id, turn_id FROM session_event
         WHERE exchange_id = ?1 AND session_id = ?2 AND kind = 'turn_requested' AND event_id <= ?3
         ORDER BY event_id DESC LIMIT 1",
    )?;
    latest_in_ranges(ranges, |range| {
        let request: Option<(i64, String)> = statement
            .query_row(
                params![exchange_row_id, range.session_id, range.through_event_id],
                |row| Ok((row.get(0)?, admission::read_id(row, 1)?)),
            )
            .optional()?;
        Ok(request.map(|(event_id, turn_id)| {
            (
                event_id,
                TurnRequest {
                    session_id: range.session_id.clone(),
                    exchange_id: exchange_id.to_owned(),
                    turn_id,
                    event_id,
                },
            )
        }))
    })
}

/// Look up the exact finish of a pinned local turn, including a finish committed after pinning.
///
/// Callers reading inherited history apply the visibility cutoff in their snapshot.
pub(super) fn turn_finish(connection: &Connection, turn_id: &str) -> Result<Option<TurnFinish>> {
    let turn_row_id = admission::row_id(turn_id)?;
    let mut statement = connection.prepare_cached(
        "SELECT session_id, exchange_id, turn_id, event_id, details, occurred_at_ms FROM session_event
         WHERE turn_id = ?1 AND kind = 'turn_finished'
              AND kind IN ('turn_requested', 'turn_resolved', 'turn_finished')",
    )?;
    Ok(statement.query_row([turn_row_id], read_finish).optional()?)
}

/// Select the newest request in the newest visible exchange within one caller-owned snapshot.
///
/// A visible finish settles the selection even when its payload lacks a usable checkpoint.
pub(super) fn latest_fork_selection(
    connection: &Connection,
    source: &str,
) -> Result<ForkSelection> {
    let ranges = visible_ranges(connection, source)?;
    let Some(opening) = newest_exchange_opening(connection, &ranges)? else {
        return Ok(ForkSelection::NoProviderWork);
    };
    let Some(request) = newest_requested_turn(connection, &ranges, &opening.exchange_id)? else {
        return Ok(ForkSelection::ExchangeWithoutTurn(opening.exchange_id));
    };
    if let Some(finish) = turn_finish(connection, &request.turn_id)? {
        ensure!(
            finish.session_id == request.session_id
                && finish.exchange_id == request.exchange_id
                && finish.event_id > request.event_id,
            "finish {} does not match request {} for turn {}",
            finish.event_id,
            request.event_id,
            request.turn_id,
        );
        if ranges.iter().any(|range| {
            range.session_id == finish.session_id && finish.event_id <= range.through_event_id
        }) {
            return Ok(ForkSelection::Settled(finish));
        }
    }
    Ok(ForkSelection::Pending(request))
}

/// Select the exact visible finish in an explicitly selected exchange.
///
/// An invisible exchange is an error. A visible exchange with no visible finish yields `None`.
/// Use the same SQLite snapshot to resolve visibility and consume the selected finish.
pub(super) fn settled_turn_at(
    connection: &Connection,
    source: &str,
    exchange_id: &str,
    turn_id: &str,
) -> Result<Option<TurnFinish>> {
    let exchange_row_id = admission::row_id(exchange_id)?;
    let turn_row_id = admission::row_id(turn_id)?;
    let (session_id, through_event_id) = visible_exchange(connection, source, exchange_id)?
        .with_context(|| format!("exchange {exchange_id} is outside session {source}'s history"))?;
    let owner = super::exchange::ExchangeOwner {
        session_id: &session_id,
        exchange_id,
    };
    ensure!(
        owner.disposition(connection, through_event_id)?
            == crate::exchange::HistoryDisposition::Current,
        "exchange {exchange_id} has been rolled back"
    );
    let mut statement = connection.prepare_cached(
        "SELECT session_id, exchange_id, turn_id, event_id, details, occurred_at_ms FROM session_event
         WHERE exchange_id = ?1 AND session_id = ?2 AND kind = 'turn_finished' AND event_id <= ?3
           AND turn_id = ?4
         ORDER BY event_id DESC LIMIT 1",
    )?;
    Ok(statement
        .query_row(
            params![exchange_row_id, session_id, through_event_id, turn_row_id],
            read_finish,
        )
        .optional()?)
}

/// Find the owner and inclusive history boundary of a visible exchange introduction.
pub(super) fn visible_exchange(
    connection: &Connection,
    session: &str,
    exchange_id: &str,
) -> Result<Option<(String, i64)>> {
    let exchange_row_id = admission::row_id(exchange_id)?;
    let opening: Option<(String, i64)> = connection
        .prepare_cached(
            "SELECT session_id, event_id FROM session_event
             WHERE exchange_id = ?1 AND kind = 'exchange_opened'
                 AND kind IN (
                     'exchange_opened', 'exchange_finalizing', 'exchange_closed',
                     'turn_requested', 'turn_resolved', 'turn_finished',
                     'tool_opened', 'tool_state_changed', 'tool_finished'
                 )
             ORDER BY event_id LIMIT 1",
        )?
        .query_row([exchange_row_id], |row| Ok((row.get(0)?, row.get(1)?)))
        .optional()?;
    let Some((session_id, event_id)) = opening else {
        return Ok(None);
    };
    let range = visible_ranges(connection, session)?
        .into_iter()
        .find(|range| range.session_id == session_id && event_id <= range.through_event_id);
    let Some(range) = range else {
        return Ok(None);
    };
    if exchange_retracted(connection, exchange_id, range.through_event_id)? {
        return Ok(None);
    }
    Ok(Some((range.session_id, range.through_event_id)))
}

/// Check retraction through the same boundary that admitted the exchange opening.
pub(super) fn exchange_retracted(
    connection: &Connection,
    exchange_id: &str,
    cutoff: i64,
) -> Result<bool> {
    let exchange_row_id = admission::row_id(exchange_id)?;
    Ok(connection
        .prepare_cached(
            "SELECT EXISTS(SELECT 1 FROM session_event
         WHERE exchange_id = ?1 AND kind = 'exchange_retracted' AND event_id <= ?2)",
        )?
        .query_row(params![exchange_row_id, cutoff], |row| row.get(0))?)
}

fn latest_in_ranges<T>(
    ranges: &[VisibleRange],
    mut lookup: impl FnMut(&VisibleRange) -> Result<Option<(i64, T)>>,
) -> Result<Option<T>> {
    let mut latest = None;
    for range in ranges {
        if let Some((event_id, value)) = lookup(range)?
            && latest
                .as_ref()
                .is_none_or(|(previous, _)| *previous < event_id)
        {
            latest = Some((event_id, value));
        }
    }
    Ok(latest.map(|(_, value)| value))
}

fn read_finish(row: &rusqlite::Row<'_>) -> rusqlite::Result<TurnFinish> {
    let details = row
        .get::<_, Option<String>>(4)?
        .map(|details| serde_json::from_str(&details))
        .transpose()
        .map_err(|error| {
            rusqlite::Error::FromSqlConversionFailure(
                4,
                rusqlite::types::Type::Text,
                Box::new(error),
            )
        })?;
    Ok(TurnFinish {
        session_id: row.get(0)?,
        exchange_id: admission::read_id(row, 1)?,
        turn_id: admission::read_id(row, 2)?,
        event_id: row.get(3)?,
        occurred_at_ms: row.get(5)?,
        details,
    })
}

#[cfg(test)]
mod tests;
