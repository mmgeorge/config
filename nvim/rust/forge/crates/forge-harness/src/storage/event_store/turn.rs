use anyhow::{Context, Result, ensure};
use forge_provider_api::{CheckpointId, CompletedTurn, TurnAddress, TurnId, turn::TurnOutcome};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde::{Deserialize, Serialize};

use crate::{
    exchange::{Exchange, ExchangeState},
    provider::{ScopeOwner, ThreadOwner, retry::ProviderRetry},
    storage::{SqliteStore, history_turn_metadata::SettledTurnMetadata},
    turn::{TurnMetadataChange, TurnMetadataEdit, TurnState},
};

use super::exchange::ExchangeOwner;

/// Describe why the owner observed an interrupted execution.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum InterruptionCause {
    /// Recovery could establish no terminal evidence after losing the executing owner.
    OwnerLost,
    /// The executing owner accepted an explicit stop.
    Stopped,
}

/// Retain terminal evidence independent of later item output and exchange closure.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct TurnFinish {
    pub(super) outcome: TurnOutcome,
    pub(super) checkpoint_id: Option<CheckpointId>,
    pub(super) observed_duration_ms: Option<u64>,
    pub(super) reported_duration_ms: Option<u64>,
    pub(super) cause: Option<InterruptionCause>,
}

/// Address one local turn within its exact owning exchange.
#[derive(Clone, Copy, Debug)]
pub(super) struct TurnOwner<'turn> {
    pub(super) session_id: &'turn str,
    pub(super) exchange_id: &'turn str,
    pub(super) turn_id: &'turn str,
}

impl SqliteStore {
    /// Commit a retry schedule and elapsed time for the exact admitted attempt.
    pub(in crate::storage) fn save_event_provider_retry(
        &mut self,
        exchange: &Exchange,
        address: &TurnAddress,
        previous: Option<&ProviderRetry>,
        now_ms: i64,
    ) -> Result<()> {
        let attempt = addressed_owner(&exchange.session_id, address)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let presentation_id = attempt
            .acknowledged_id(&transaction)?
            .context("provider retry lost its original durable turn")?;
        ensure!(
            attempt.exchange_id == exchange.id
                && exchange
                    .turn_by_address(address)
                    .is_some_and(|turn| turn.id() == presentation_id),
            "provider retry changed its owning exchange"
        );
        let owner = ExchangeOwner {
            session_id: attempt.session_id,
            exchange_id: attempt.exchange_id,
        };
        ensure!(
            owner.state(&transaction)? == ExchangeState::Running
                && provider_retry(&transaction, owner, i64::MAX)?.as_ref() == previous,
            "provider retry lost its durable predecessor"
        );
        if exchange.provider_retry.as_ref() != previous {
            transaction.execute(
                "INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms, details)
                 VALUES (?1, ?2, ?3, 'provider_retry_changed', ?4, ?5)",
                params![
                    owner.session_id, owner.exchange_id, attempt.turn_id, now_ms,
                    serde_json::to_string(&exchange.provider_retry)?,
                ],
            )?;
        }
        super::exchange::runtime::advance_observed_elapsed(
            &transaction,
            owner,
            exchange.metrics.observed_elapsed_ms,
            now_ms,
        )?;
        transaction.commit()?;
        Ok(())
    }

    /// Append the accepted metadata edit under the exact executing or finished request.
    pub(in crate::storage) fn save_event_turn_metadata(
        &mut self,
        exchange: &Exchange,
        edit: &TurnMetadataEdit,
    ) -> Result<()> {
        let owner = addressed_owner(&exchange.session_id, &edit.address)?;
        ensure!(
            owner.exchange_id == exchange.id,
            "turn metadata changed its owning exchange"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let now = crate::provider::retry::now_ms();
        owner.write_metadata(&transaction, edit, now)?;
        super::exchange::runtime::advance_observed_elapsed(
            &transaction,
            super::exchange::ExchangeOwner {
                session_id: owner.session_id,
                exchange_id: owner.exchange_id,
            },
            edit.elapsed_ms,
            now,
        )?;
        transaction.commit()?;
        Ok(())
    }

    pub(in crate::storage) fn save_event_settled_turn_metadata(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        event: &forge_provider_api::TurnEvent,
        now_ms: i64,
    ) -> Result<SettledTurnMetadata> {
        let owner = addressed_owner(session_id, address)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let Some(finish) = owner.retained_finish(&transaction)? else {
            return Ok(SettledTurnMetadata::Unresolved);
        };
        let Some(turn_id) = owner.acknowledged_id(&transaction)? else {
            return Ok(SettledTurnMetadata::Unresolved);
        };
        let state = TurnState::Finished {
            outcome: finish.outcome,
        };
        let (model, errors) = owner.metadata(&transaction)?;
        let Some(change) = TurnMetadataChange::prepare(state, model.as_ref(), &errors, event)?
        else {
            return Ok(SettledTurnMetadata::Duplicate);
        };
        let edit = TurnMetadataEdit {
            address: address.clone(),
            state,
            elapsed_ms: finish.observed_duration_ms.unwrap_or_default(),
            change,
        };
        owner.write_metadata(&transaction, &edit, now_ms)?;
        if matches!(edit.change, TurnMetadataChange::Diagnostic { .. }) {
            super::exchange_summary::refresh_closed(
                &transaction,
                super::exchange::ExchangeOwner {
                    session_id: owner.session_id,
                    exchange_id: owner.exchange_id,
                },
            )?;
        }
        transaction.commit()?;
        Ok(SettledTurnMetadata::Committed {
            exchange_id: owner.exchange_id.to_owned(),
            turn_id,
            edit: Box::new(edit),
        })
    }

    pub(in crate::storage) fn load_event_provider_exchange(
        &self,
        session_id: &str,
        address: &TurnAddress,
    ) -> Result<Option<Exchange>> {
        let owner = addressed_owner(session_id, address)?;
        self.read_snapshot(|| {
            if owner.native_started_at(&self.connection)?.is_none() {
                return Ok(None);
            }
            self.load_event_exchange_metadata(owner.exchange_id)
        })
    }

    pub(in crate::storage) fn event_settled_turn_owner(
        &self,
        session_id: &str,
        address: &TurnAddress,
    ) -> Result<Option<String>> {
        let owner = addressed_owner(session_id, address)?;
        self.read_snapshot(|| {
            Ok((owner.native_started_at(&self.connection)?.is_some()
                && owner.retained_finish(&self.connection)?.is_some())
            .then(|| owner.exchange_id.to_owned()))
        })
    }

    pub(in crate::storage) fn event_native_start_replay(
        &self,
        session_id: &str,
        address: &TurnAddress,
        started_at_ms: i64,
    ) -> Result<bool> {
        let owner = addressed_owner(session_id, address)?;
        let Some(native_start) = owner.native_started_at(&self.connection)? else {
            return Ok(false);
        };
        ensure!(
            native_start == started_at_ms,
            "native start timestamp cannot change"
        );
        Ok(true)
    }

    pub(in crate::storage) fn event_terminal_replay(
        &self,
        session_id: &str,
        address: &TurnAddress,
        received: &CompletedTurn,
    ) -> Result<bool> {
        let owner = addressed_owner(session_id, address)?;
        self.read_snapshot(|| {
            let Some(finish) = super::lineage::turn_finish(&self.connection, owner.turn_id)? else {
                return Ok(false);
            };
            ensure!(
                finish.session_id == owner.session_id && finish.exchange_id == owner.exchange_id,
                "terminal replay belongs to another owner"
            );
            let Some(receipt) = owner.collection(&self.connection)? else {
                return Ok(false);
            };
            ensure!(receipt == *received, "collected turn result cannot change");
            Ok(true)
        })
    }
}

/// Read retry presentation through the visible history cutoff.
pub(super) fn provider_retry(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<Option<ProviderRetry>> {
    let details: Option<String> = connection
        .query_row(
            "SELECT details FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'provider_retry_changed'
           AND event_id <= ?3 ORDER BY event_id DESC LIMIT 1",
            params![owner.session_id, owner.exchange_id, cutoff],
            |row| row.get(0),
        )
        .optional()?;
    Ok(details
        .as_deref()
        .map(serde_json::from_str)
        .transpose()?
        .flatten())
}

pub(super) fn addressed_owner<'turn>(
    session_id: &'turn str,
    address: &'turn TurnAddress,
) -> Result<TurnOwner<'turn>> {
    let scope = &address.scope;
    let owner = ThreadOwner::root(session_id);
    ensure!(
        scope.owner() == owner
            && address.thread_id == owner.thread_id()
            && address.turn_id == scope.turn_id,
        "turn does not belong to the addressed session runtime"
    );
    Ok(TurnOwner {
        session_id,
        exchange_id: scope.exchange_id.as_str(),
        turn_id: scope.turn_id.as_str(),
    })
}

#[derive(Clone, Copy)]
enum TurnEvent<'event> {
    Requested,
    Resolved(&'event TurnId),
    Finished(&'event TurnFinish),
}

#[derive(Serialize)]
struct TurnResolution<'turn> {
    native_turn_id: &'turn TurnId,
}

/// Preserve timing observed by the runtime before a terminal provider result exists.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct TurnTiming {
    pub(super) native_started_at_ms: Option<i64>,
    pub(super) observed_duration_ms: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) access_label: Option<String>,
}

/// Resolve a native turn to the original local execution without granting live authority.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct NativeTurn {
    pub(super) exchange_id: String,
    pub(super) turn_id: String,
}

/// Find a native turn within the session's established conversation.
pub(super) fn resolve_native(
    connection: &Connection,
    session_id: &str,
    native_turn_id: &TurnId,
) -> Result<Option<NativeTurn>> {
    Ok(connection
        .query_row(
            "SELECT exchange_id, turn_id FROM session_event WHERE session_id = ?1
             AND kind = 'turn_resolved' AND json_extract(details, '$.native_turn_id') = ?2",
            params![session_id, native_turn_id.as_str()],
            |row| {
                Ok(NativeTurn {
                    exchange_id: row.get(0)?,
                    turn_id: row.get(1)?,
                })
            },
        )
        .optional()?)
}

/// Read the first native turn's access, using the opening's admission scope before it starts.
pub(super) fn opening_access(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    cutoff: i64,
    opening_details: Option<&str>,
) -> Result<Option<String>> {
    Ok(connection.query_row(
        "SELECT COALESCE((
            SELECT json_extract(details, '$.access_label') FROM session_event
            WHERE session_id = ?1 AND exchange_id = ?2 AND event_id <= ?3
              AND kind = 'turn_timing' AND json_extract(details, '$.native_started_at_ms') IS NOT NULL
            ORDER BY event_id LIMIT 1
         ), json_extract(?4, '$.access_label'))",
        params![session_id, exchange_id, cutoff, opening_details],
        |row| row.get(0),
    )?)
}

/// Derive the current live renderer's turn key from acknowledged starts in this exchange.
pub(super) fn presentation_id(connection: &Connection, owner: TurnOwner<'_>) -> Result<String> {
    let ordinal: i64 = connection.query_row(
        "SELECT count(*) FROM session_event AS requested
         WHERE requested.exchange_id = ?1 AND requested.session_id = ?2
           AND requested.kind = 'turn_requested' AND requested.event_id <= (
             SELECT event_id FROM session_event WHERE turn_id = ?3 AND kind = 'turn_requested'
               AND exchange_id = ?1 AND session_id = ?2
           ) AND EXISTS (
             SELECT 1 FROM session_event AS timing WHERE timing.turn_id = requested.turn_id
               AND timing.kind = 'turn_timing' AND json_extract(timing.details, '$.native_started_at_ms') IS NOT NULL
           )",
        params![owner.exchange_id, owner.session_id, owner.turn_id],
        |row| row.get(0),
    )?;
    ensure!(ordinal > 0, "tool turn has no acknowledged start");
    Ok(format!("{}:turn:{ordinal}", owner.exchange_id))
}

/// Resolve a renderer turn key to its local request at the inclusive history boundary.
pub(super) fn request_id(
    connection: &Connection,
    exchange: &str,
    turn: &str,
    cutoff: i64,
) -> Result<Option<String>> {
    let Some(ordinal) = turn
        .strip_prefix(exchange)
        .and_then(|key| key.strip_prefix(":turn:"))
        .and_then(|ordinal| ordinal.parse::<i64>().ok())
        .filter(|ordinal| *ordinal > 0)
    else {
        return Ok(Some(turn.to_owned()));
    };
    Ok(connection.query_row(
        "SELECT requested.turn_id FROM session_event AS requested
         WHERE requested.exchange_id = ?1 AND requested.kind = 'turn_requested' AND requested.event_id <= ?3
           AND EXISTS (
             SELECT 1 FROM session_event AS timing WHERE timing.turn_id = requested.turn_id
               AND timing.kind = 'turn_timing' AND timing.event_id <= ?3
               AND json_extract(timing.details, '$.native_started_at_ms') IS NOT NULL
           )
         ORDER BY requested.event_id LIMIT 1 OFFSET ?2",
        params![exchange, ordinal - 1, cutoff],
        |row| row.get(0),
    ).optional()?)
}

impl TurnOwner<'_> {
    /// Record the attempt before dispatch in the caller's transaction.
    pub(super) fn request(self, connection: &Connection, occurred_at_ms: i64) -> Result<i64> {
        self.append(connection, occurred_at_ms, TurnEvent::Requested)
    }

    fn write_metadata(
        self,
        connection: &Connection,
        edit: &TurnMetadataEdit,
        now_ms: i64,
    ) -> Result<()> {
        let retained_state =
            self.retained_finish(connection)?
                .map_or(TurnState::Running, |finish| TurnState::Finished {
                    outcome: finish.outcome,
                });
        ensure!(
            retained_state == edit.state,
            "turn metadata changed its execution state"
        );
        let (model, errors) = self.metadata(connection)?;
        let (kind, detail) = match &edit.change {
            TurnMetadataChange::Model {
                previous,
                model: next,
            } => {
                ensure!(&model == previous, "model changed its retained predecessor");
                ("turn_model_resolved", serde_json::to_string(next)?)
            }
            TurnMetadataChange::Diagnostic { position, error } => {
                ensure!(
                    errors.len() == *position && !errors.contains(error),
                    "diagnostic changed its retained predecessor"
                );
                ("turn_diagnostic", serde_json::to_string(error)?)
            }
        };
        let changed = connection.execute(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms, details)
             SELECT session_id, exchange_id, turn_id, ?4, ?5, ?6 FROM session_event
             WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND kind = 'turn_requested'",
            params![self.session_id, self.exchange_id, self.turn_id, kind, now_ms, detail],
        )?;
        ensure!(changed == 1, "turn metadata has no admitted owner");
        Ok(())
    }

    pub(super) fn retained_finish(self, connection: &Connection) -> Result<Option<TurnFinish>> {
        let Some(finish) = super::lineage::turn_finish(connection, self.turn_id)? else {
            return Ok(None);
        };
        ensure!(
            finish.session_id == self.session_id && finish.exchange_id == self.exchange_id,
            "retained finish belongs to a different exchange"
        );
        Ok(Some(
            finish
                .details
                .context("turn finish has no terminal evidence")?,
        ))
    }

    pub(super) fn native_started_at(self, connection: &Connection) -> Result<Option<i64>> {
        Ok(self
            .timing(connection)?
            .and_then(|(_, timing)| timing.native_started_at_ms))
    }

    fn acknowledged_id(self, connection: &Connection) -> Result<Option<String>> {
        self.native_started_at(connection)?
            .map(|_| presentation_id(connection, self))
            .transpose()
    }

    pub(super) fn metadata(
        self,
        connection: &Connection,
    ) -> Result<(
        Option<forge_provider_api::ResolvedModel>,
        Vec<forge_provider_api::ProviderFailure>,
    )> {
        self.metadata_through(connection, i64::MAX)
    }

    /// Load model and failure observations through an inclusive history boundary.
    pub(super) fn metadata_through(
        self,
        connection: &Connection,
        cutoff: i64,
    ) -> Result<(
        Option<forge_provider_api::ResolvedModel>,
        Vec<forge_provider_api::ProviderFailure>,
    )> {
        let model: Option<String> = connection.query_row(
            "SELECT details FROM session_event WHERE turn_id = ?1 AND session_id = ?2 AND exchange_id = ?3
                AND kind = 'turn_model_resolved' AND event_id <= ?4 ORDER BY event_id DESC LIMIT 1",
            params![self.turn_id, self.session_id, self.exchange_id, cutoff], |row| row.get(0),
        ).optional()?;
        let mut statement = connection.prepare_cached(
            "SELECT details FROM session_event WHERE turn_id = ?1 AND session_id = ?2 AND exchange_id = ?3
                AND kind = 'turn_diagnostic' AND event_id <= ?4 ORDER BY event_id",
        )?;
        let errors = statement
            .query_map(
                params![self.turn_id, self.session_id, self.exchange_id, cutoff],
                |row| row.get::<_, String>(0),
            )?
            .map(|row| Ok(serde_json::from_str(&row?)?))
            .collect::<Result<Vec<_>>>()?;
        Ok((
            model.as_deref().map(serde_json::from_str).transpose()?,
            errors,
        ))
    }

    /// Retain the exact provider accounting and input coverage before publishing the finish.
    pub(super) fn retain_collection(
        self,
        connection: &Connection,
        receipt: &CompletedTurn,
    ) -> Result<()> {
        ensure!(
            !connection.is_autocommit(),
            "turn collection requires a transaction"
        );
        if let Some(previous) = self.collection(connection)? {
            ensure!(previous == *receipt, "collected turn result cannot change");
            return Ok(());
        }
        let changed = connection.execute(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms, details)
             SELECT session_id, exchange_id, turn_id, 'turn_collected', ?4, ?5 FROM session_event
             WHERE turn_id = ?1 AND session_id = ?2 AND exchange_id = ?3 AND kind = 'turn_requested'",
            params![self.turn_id, self.session_id, self.exchange_id, receipt.collected_at_ms(), serde_json::to_string(receipt)?],
        )?;
        ensure!(changed == 1, "collected turn has no admitted request");
        Ok(())
    }

    pub(super) fn collection(self, connection: &Connection) -> Result<Option<CompletedTurn>> {
        let details: Option<String> = connection
            .query_row(
                "SELECT details FROM session_event WHERE turn_id = ?1 AND session_id = ?2
                AND exchange_id = ?3 AND kind = 'turn_collected'",
                params![self.turn_id, self.session_id, self.exchange_id],
                |row| row.get(0),
            )
            .optional()?;
        details
            .map(|details| Ok(serde_json::from_str(&details)?))
            .transpose()
    }

    /// Record the native turn ID after a request has an acknowledged provider identity.
    pub(super) fn resolve(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        native_turn_id: &TurnId,
    ) -> Result<i64> {
        self.append(
            connection,
            occurred_at_ms,
            TurnEvent::Resolved(native_turn_id),
        )
    }

    /// Record the terminal evidence in the same transaction as any dependent lifecycle updates.
    pub(super) fn finish(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        finish: &TurnFinish,
    ) -> Result<i64> {
        ensure!(
            finish.cause.is_none() || finish.outcome == TurnOutcome::Interrupted,
            "turn interruption cause requires an interrupted outcome"
        );
        let event_id = self.append(connection, occurred_at_ms, TurnEvent::Finished(finish))?;
        super::steering::retain_unconfirmed(connection, self, occurred_at_ms)?;
        Ok(event_id)
    }

    /// Retain a timing sample under this turn while its execution remains unsettled.
    pub(super) fn observe_timing(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        timing: TurnTiming,
    ) -> Result<i64> {
        ensure!(
            !connection.is_autocommit(),
            "turn timing requires a write transaction"
        );
        let previous = self.timing(connection)?;
        if let Some((event_id, previous)) = previous {
            if previous == timing {
                return Ok(event_id);
            }
            ensure!(
                previous.native_started_at_ms.is_none()
                    || (previous.native_started_at_ms == timing.native_started_at_ms
                        && previous.access_label == timing.access_label),
                "native turn start changed"
            );
            ensure!(
                timing.observed_duration_ms >= previous.observed_duration_ms,
                "observed turn duration decreased"
            );
        }
        connection.query_row(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms, details)
             SELECT session_id, exchange_id, turn_id, 'turn_timing', ?4, ?5
             FROM session_event WHERE turn_id = ?3 AND kind = 'turn_requested'
                 AND session_id = ?1 AND exchange_id = ?2 AND NOT EXISTS (
                     SELECT 1 FROM session_event WHERE turn_id = ?3 AND kind = 'turn_finished'
                 )
             RETURNING event_id",
            params![self.session_id, self.exchange_id, self.turn_id, occurred_at_ms, serde_json::to_string(&timing)?],
            |row| row.get(0),
        ).optional()?.context("turn timing has no executing owner")
    }

    /// Load the latest timing published under this exact local turn.
    pub(super) fn timing(self, connection: &Connection) -> Result<Option<(i64, TurnTiming)>> {
        self.timing_through(connection, i64::MAX)
    }

    /// Load the timing published under this exact local turn through the visible boundary.
    pub(super) fn timing_through(
        self,
        connection: &Connection,
        cutoff: i64,
    ) -> Result<Option<(i64, TurnTiming)>> {
        let previous: Option<(i64, String)> = connection
            .query_row(
                "SELECT event_id, details FROM session_event
             WHERE turn_id = ?1 AND kind = 'turn_timing' AND session_id = ?2 AND exchange_id = ?3
             AND event_id <= ?4
             ORDER BY event_id DESC LIMIT 1",
                params![self.turn_id, self.session_id, self.exchange_id, cutoff],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?;
        previous
            .map(|(event_id, detail)| Ok((event_id, serde_json::from_str(&detail)?)))
            .transpose()
    }

    fn append(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        event: TurnEvent<'_>,
    ) -> Result<i64> {
        ensure!(
            !connection.is_autocommit(),
            "turn event requires a write transaction"
        );
        ensure!(
            !self.turn_id.trim().is_empty(),
            "local turn identity is empty"
        );
        let (kind, details) = match event {
            TurnEvent::Requested => ("turn_requested", None),
            TurnEvent::Resolved(native_turn_id) => (
                "turn_resolved",
                Some(serde_json::to_string(&TurnResolution { native_turn_id })?),
            ),
            TurnEvent::Finished(finish) => ("turn_finished", Some(serde_json::to_string(finish)?)),
        };

        let previous: Option<(i64, String, String, Option<String>)> = connection
            .query_row(
                "SELECT event_id, session_id, exchange_id, details
                 FROM session_event WHERE turn_id = ?1 AND kind = ?2
                     AND kind IN ('turn_requested', 'turn_resolved', 'turn_finished')",
                params![self.turn_id, kind],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
            )
            .optional()?;
        if let Some((event_id, session_id, exchange_id, previous_details)) = previous {
            ensure!(
                session_id == self.session_id
                    && exchange_id == self.exchange_id
                    && previous_details == details,
                "conflicting {kind} for turn {}",
                self.turn_id
            );
            return Ok(event_id);
        }

        let event_id = connection
            .query_row(
                "INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms, details)
                 SELECT session_id, id, ?3, ?4, ?5, ?6 FROM exchange
                 WHERE id = ?2 AND session_id = ?1 AND (
                     (?4 = 'turn_requested' AND (
                         state = 'running' OR (
                             state = 'finalizing' AND (
                                 SELECT json_extract(details, '$.outcome') FROM session_event
                                 WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_finalizing'
                                 ORDER BY event_id DESC LIMIT 1
                             ) = 'complete' AND NOT EXISTS (
                                 SELECT 1 FROM session_event AS requested
                                 WHERE requested.session_id = ?1 AND requested.exchange_id = ?2
                                     AND requested.kind = 'turn_requested' AND NOT EXISTS (
                                         SELECT 1 FROM session_event AS finished
                                         WHERE finished.turn_id = requested.turn_id AND finished.kind = 'turn_finished'
                                     )
                             )
                         )
                     )) OR
                     (?4 != 'turn_requested' AND EXISTS (
                         SELECT 1 FROM session_event WHERE kind = 'turn_requested'
                             AND turn_id = ?3 AND exchange_id = ?2 AND session_id = ?1
                     ))
                 )
                 RETURNING event_id",
                params![self.session_id, self.exchange_id, self.turn_id, kind, occurred_at_ms, details],
                |row| row.get(0),
            )
            .optional()?;
        event_id.with_context(|| format!("{kind} has no admitted owner for turn {}", self.turn_id))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn turn_evidence_remains_on_its_admitted_owner() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize(&mut connection, 107)?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', '{\"kind\":\"conversation\"}', 'codex', '{}', 0, 1, 1),
                    ('other', '/workspace', 'Other', '{\"kind\":\"conversation\"}', 'codex', '{}', 0, 1, 1);
             INSERT INTO exchange (id, session_id, state)
             VALUES ('exchange', 'source', 'running'), ('unrelated', 'other', 'running');",
        )?;
        let owner = TurnOwner {
            session_id: "source",
            exchange_id: "exchange",
            turn_id: "turn",
        };
        let other = TurnOwner {
            session_id: "other",
            exchange_id: "unrelated",
            turn_id: "turn",
        };
        let native_id = TurnId::new("native-turn")?;
        let finish = TurnFinish {
            outcome: TurnOutcome::Interrupted,
            checkpoint_id: None,
            observed_duration_ms: Some(3),
            reported_duration_ms: None,
            cause: Some(InterruptionCause::OwnerLost),
        };
        assert!(owner.resolve(&transaction, 2, &native_id).is_err());
        assert!(owner.finish(&transaction, 2, &finish).is_err());
        let request_id = owner.request(&transaction, 2)?;
        assert_eq!(owner.request(&transaction, 3)?, request_id);
        assert!(other.request(&transaction, 3).is_err());
        assert!(other.resolve(&transaction, 3, &native_id).is_err());
        let resolution_id = owner.resolve(&transaction, 3, &native_id)?;
        assert_eq!(
            resolve_native(&transaction, "source", &native_id)?,
            Some(NativeTurn {
                exchange_id: "exchange".to_owned(),
                turn_id: "turn".to_owned(),
            })
        );
        assert_eq!(resolve_native(&transaction, "other", &native_id)?, None);
        let finish_id = owner.finish(&transaction, 5, &finish)?;
        assert!(request_id < resolution_id && resolution_id < finish_id);
        assert_eq!(finish_id, owner.finish(&transaction, 6, &finish)?);
        assert!(other.finish(&transaction, 6, &finish).is_err());
        transaction.commit()?;

        let stored: String = connection.query_row(
            "SELECT details FROM session_event WHERE event_id = ?1",
            [finish_id],
            |row| row.get(0),
        )?;
        assert_eq!(serde_json::from_str::<TurnFinish>(&stored)?, finish);
        Ok(())
    }
}
