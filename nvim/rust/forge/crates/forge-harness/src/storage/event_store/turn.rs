use anyhow::{Result, ensure};
use forge_provider_api::{CompletedTurn, TurnAddress, turn::TurnOutcome};
use rusqlite::{Connection, TransactionBehavior};

use crate::{
    exchange::Exchange,
    storage::{SqliteStore, history_turn_metadata::SettledTurnMetadata},
    turn::{TurnMetadataChange, TurnMetadataEdit, TurnState},
};

use super::notice::{self, NoticeOwner, StatusNotice};
use forge_harness_storage::turn::metadata::write_metadata;

pub(super) use forge_harness_storage::turn::{
    InterruptionCause, TurnFinish, TurnOwner, addressed_owner, record,
};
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
        write_metadata(owner, &transaction, edit, now)?;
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
        write_metadata(owner, &transaction, &edit, now_ms)?;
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

/// Save a provider stop-reason notice under the committed native turn.
pub(super) fn retain_terminal_notice(
    owner: TurnOwner<'_>,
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
        NoticeOwner::invocation(owner.session_id, owner.exchange_id, owner.turn_id)?,
        &format!("turn:{}:outcome", owner.turn_id),
        occurred_at_ms,
        kind,
        heading,
    )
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
            &super::super::admitted_input::AdmittedTurnInput::default(),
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
