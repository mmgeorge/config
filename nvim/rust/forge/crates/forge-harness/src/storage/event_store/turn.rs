use anyhow::{Context, Result, ensure};
use forge_provider_api::{CheckpointId, CompletedTurn, TurnAddress, turn::TurnOutcome};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde::{Deserialize, Serialize};

use crate::{
    exchange::Exchange,
    provider::{ScopeOwner, ThreadOwner},
    storage::{SqliteStore, history_turn_metadata::SettledTurnMetadata},
    turn::{TurnMetadataChange, TurnMetadataEdit, TurnState},
};

use super::{
    admission::{read_id, row_id},
    notice::{self, NoticeOwner, StatusNotice},
};

pub(super) mod record;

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
        transaction.commit()?;
        Ok(SettledTurnMetadata::Committed {
            exchange_id: owner.exchange_id.to_owned(),
            turn_id,
            edit: Box::new(edit),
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
            // Stop can settle an admitted request while the native start is still in flight.
            return Ok(owner
                .retained_finish(&self.connection)?
                .is_some_and(|finish| finish.cause == Some(InterruptionCause::Stopped)));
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
            if record::completion_matches(&self.connection, owner, received)? {
                return Ok(true);
            }
            let Some(finish) = owner.retained_finish(&self.connection)? else {
                return Ok(false);
            };
            Ok(finish.cause == Some(InterruptionCause::Stopped)
                && owner.native_started_at(&self.connection)?.is_none())
        })
    }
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

/// Derive the renderer turn key from acknowledged turns under the addressed exchange.
pub(super) fn presentation_id(connection: &Connection, owner: TurnOwner<'_>) -> Result<String> {
    let exchange_id = row_id(owner.exchange_id)?;
    let turn_id = row_id(owner.turn_id)?;
    let ordinal: Option<i64> = connection
        .query_row(
            "SELECT (SELECT count(*) FROM turn AS admitted
                 WHERE admitted.exchange_id = turn.exchange_id
                   AND admitted.id <= turn.id AND admitted.started_at_ms IS NOT NULL)
         FROM turn JOIN exchange ON exchange.id = turn.exchange_id
         WHERE turn.exchange_id = ?1 AND turn.id = ?2 AND exchange.session_id = ?3
           AND turn.started_at_ms IS NOT NULL",
            params![exchange_id, turn_id, owner.session_id],
            |row| row.get(0),
        )
        .optional()?;
    let ordinal = ordinal.context("tool turn has no acknowledged start")?;
    Ok(format!("{}:turn:{ordinal}", owner.exchange_id))
}

/// Resolve an ordinal renderer key to the local ID of its acknowledged turn.
pub(super) fn request_id(
    connection: &Connection,
    exchange: &str,
    turn: &str,
) -> Result<Option<String>> {
    let Some(ordinal) = turn
        .strip_prefix(exchange)
        .and_then(|key| key.strip_prefix(":turn:"))
        .and_then(|ordinal| ordinal.parse::<i64>().ok())
        .filter(|ordinal| *ordinal > 0)
    else {
        return Ok(Some(turn.to_owned()));
    };
    Ok(connection
        .query_row(
            "SELECT id FROM turn
         WHERE exchange_id = ?1 AND started_at_ms IS NOT NULL
         ORDER BY id LIMIT 1 OFFSET ?2",
            params![row_id(exchange)?, ordinal - 1],
            |row| read_id(row, 0),
        )
        .optional()?)
}

impl TurnOwner<'_> {
    fn write_metadata(
        self,
        connection: &Connection,
        edit: &TurnMetadataEdit,
        now_ms: i64,
    ) -> Result<()> {
        let turn_id = row_id(self.turn_id)?;
        let exchange_id = row_id(self.exchange_id)?;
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
                        NoticeOwner::invocation(self.session_id, self.exchange_id, self.turn_id)?,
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

    pub(super) fn retained_finish(self, connection: &Connection) -> Result<Option<TurnFinish>> {
        Ok(record::retained_finish(connection, self)?.map(|(_, finish)| finish))
    }

    pub(super) fn native_started_at(self, connection: &Connection) -> Result<Option<i64>> {
        Ok(connection
            .query_row(
                "SELECT started_at_ms FROM turn WHERE id = ?1 AND exchange_id = ?2",
                params![row_id(self.turn_id)?, row_id(self.exchange_id)?],
                |row| row.get::<_, Option<i64>>(0),
            )
            .optional()?
            .flatten())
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
        let row = connection.query_row(
            "SELECT resolved_model_json, diagnostics_json FROM turn WHERE id = ?1 AND exchange_id = ?2",
            params![row_id(self.turn_id)?, row_id(self.exchange_id)?],
            |row| Ok((row.get::<_, Option<String>>(0)?, row.get::<_, String>(1)?)),
        ).optional()?.context("turn metadata has no admitted owner")?;
        let (model, diagnostics) = row;
        Ok((
            model.as_deref().map(serde_json::from_str).transpose()?,
            serde_json::from_str(&diagnostics)?,
        ))
    }

    /// Save a provider stop-reason notice under the committed native turn.
    pub(super) fn retain_terminal_notice(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        finish: &TurnFinish,
    ) -> Result<()> {
        use forge_provider_api::turn::TurnCompletionReason;

        let TurnOutcome::Completed { stop_reason } = finish.outcome else {
            return Ok(());
        };
        let Some(heading) = crate::buffer::projection::turn_stop_notice(stop_reason) else {
            return Ok(());
        };
        let kind = match stop_reason {
            TurnCompletionReason::Refusal => StatusNotice::TurnRefused,
            TurnCompletionReason::TokenLimit => StatusNotice::TurnTokenLimit,
            TurnCompletionReason::RequestLimit => StatusNotice::TurnRequestLimit,
            TurnCompletionReason::Normal => {
                unreachable!("normal completion has no terminal notice")
            }
        };
        notice::record_turn_status_row(
            connection,
            NoticeOwner::invocation(self.session_id, self.exchange_id, self.turn_id)?,
            &format!("turn:{}:outcome", self.turn_id),
            occurred_at_ms,
            kind,
            heading,
        )
    }
}

#[cfg(test)]
pub(super) mod fixture {
    use super::{Connection, Result, TurnOwner, ensure};

    /// Create a collected receipt for fixtures that seed indexed terminal rows directly.
    pub(in crate::storage::event_store) fn collected(
        finish: &super::TurnFinish,
        timestamp: i64,
    ) -> Result<forge_provider_api::CompletedTurn> {
        let result = forge_provider_api::TurnResult::new(
            finish.outcome,
            timestamp,
            finish.reported_duration_ms,
            Vec::new(),
            Vec::new(),
            finish.checkpoint_id.clone(),
        )?;
        Ok(serde_json::from_value(serde_json::json!({
            "result": result,
            "collected_at_ms": timestamp,
        }))?)
    }

    /// Admit a real turn while seeding its owning exchange's storage fixture.
    pub(in crate::storage::event_store) fn admit(
        connection: &Connection,
        owner: TurnOwner<'_>,
        requested_at_ms: i64,
    ) -> Result<()> {
        let provider = connection.query_row(
            "SELECT provider FROM session WHERE id = ?1",
            [owner.session_id],
            |row| row.get::<_, String>(0),
        )?;
        let turn_id = super::super::admission::allocate_turn(
            connection,
            &owner.exchange_id.into(),
            &provider,
            None,
            requested_at_ms,
            &super::super::admitted_input::AdmittedTurnInput::new(
                crate::provider::ProviderInput::from_user_text(""),
            ),
        )?;
        ensure!(
            turn_id.as_str() == owner.turn_id,
            "fixture admitted a different turn ({turn_id})"
        );
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_provider_api::TurnId;

    #[test]
    fn turn_evidence_remains_on_its_admitted_owner() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1),
                    ('other', '/workspace', 'Other', 0, 'codex', '{}', 0, 1, 1);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'source', 1, 1, 0), (2, 'other', 1, 1, 0);",
        )?;
        let owner = TurnOwner {
            session_id: "source",
            exchange_id: "1",
            turn_id: "1",
        };
        let other = TurnOwner {
            session_id: "other",
            exchange_id: "2",
            turn_id: "1",
        };
        let native_id = TurnId::new("native-turn")?;
        let finish = TurnFinish {
            outcome: TurnOutcome::Interrupted,
            checkpoint_id: None,
            observed_duration_ms: Some(3),
            reported_duration_ms: None,
            cause: Some(InterruptionCause::OwnerLost),
        };
        assert!(record::start(&transaction, owner, 2, Some(&native_id), None).is_err());
        assert!(!record::settle(&transaction, owner, 2, None, &finish)?);
        fixture::admit(&transaction, owner, 2)?;
        assert!(record::start(&transaction, other, 3, Some(&native_id), None).is_err());
        record::start(&transaction, owner, 3, Some(&native_id), None)?;
        assert!(record::settle(&transaction, owner, 5, None, &finish)?);
        assert!(!record::settle(&transaction, owner, 6, None, &finish)?);
        assert!(!record::settle(&transaction, other, 6, None, &finish)?);
        transaction.commit()?;

        assert_eq!(
            record::retained_finish(&connection, owner)?,
            Some((5, finish))
        );
        let saved = connection.query_row(
            "SELECT state, native_turn_id, started_at_ms, finished_at_ms, observed_duration_ms
             FROM turn WHERE id = 1",
            [],
            |row| {
                Ok((
                    row.get::<_, super::super::state_code::StateCode<record::Lifecycle>>(0)?
                        .0,
                    row.get::<_, String>(1)?,
                    row.get::<_, i64>(2)?,
                    row.get::<_, i64>(3)?,
                    row.get::<_, i64>(4)?,
                ))
            },
        )?;
        assert_eq!(
            saved,
            (
                record::Lifecycle::Interrupted,
                "native-turn".to_owned(),
                3,
                5,
                3
            )
        );
        Ok(())
    }
}
