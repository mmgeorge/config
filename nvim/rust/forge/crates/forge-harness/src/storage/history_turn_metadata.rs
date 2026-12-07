use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde::Deserialize;

use crate::exchange::{Exchange, ToolClock};
use crate::provider::ScopeOwner;
use crate::turn::{TurnMetadataChange, TurnMetadataEdit, TurnState};
use forge_provider_api::{ProviderFailure, ResolvedModel, TurnAddress, TurnEvent};

use super::{SqliteStore, history_order};

#[derive(Debug)]
pub(crate) enum SettledTurnMetadata {
    Unresolved,
    Duplicate,
    Committed {
        exchange_id: String,
        turn_id: String,
        edit: Box<TurnMetadataEdit>,
    },
}

/// The normalized owner of one exact native turn address.
pub(super) struct TurnOwner {
    pub(super) exchange_id: String,
    pub(super) turn_id: String,
    pub(super) settled: bool,
    pub(super) clock: Option<String>,
    facts: TurnFacts,
}

#[derive(Deserialize)]
struct TurnFacts {
    id: String,
    provider: TurnAddress,
    state: TurnState,
    started_at_ms: i64,
    resolved_model: Option<ResolvedModel>,
    errors: Vec<ProviderFailure>,
}

impl SqliteStore {
    /// Persist the retry schedule of the exchange that owns the original attempt.
    pub(crate) fn save_provider_retry(
        &mut self,
        exchange: &Exchange,
        address: &TurnAddress,
        previous: Option<&crate::provider::retry::ProviderRetry>,
        now_ms: i64,
    ) -> Result<()> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        if self.uses_event_history() {
            return self.save_event_provider_retry(exchange, address, previous, now_ms);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let owner = load_owner(&transaction, &exchange.session_id, address)?
            .context("provider retry lost its original durable turn")?;
        ensure!(
            owner.exchange_id == exchange.id
                && exchange
                    .turn_by_address(address)
                    .is_some_and(|turn| turn.id() == owner.turn_id),
            "provider retry changed its owning exchange"
        );
        let changed = transaction.execute(
            "UPDATE exchange_record SET payload=json_set(payload,'$.provider_retry',json(?5))
             WHERE id=?1 AND session_id=?2 AND agent_id=?3
               AND json_extract(payload,'$.state')='running'
               AND json(coalesce(payload -> '$.provider_retry','null'))=json(?4)",
            params![
                exchange.id,
                exchange.session_id,
                exchange.agent_id,
                super::encode(&previous)?,
                super::encode(&exchange.provider_retry)?
            ],
        )?;
        ensure!(changed == 1, "provider retry lost its durable predecessor");
        history_order::advance_observed_elapsed(
            &transaction,
            &exchange.id,
            exchange.metrics.observed_elapsed_ms,
        )?;
        transaction.commit()?;
        Ok(())
    }

    /// Persist the exact accepted model or diagnostic edit and its elapsed coordinate.
    pub(crate) fn save_turn_metadata(
        &mut self,
        exchange: &Exchange,
        edit: &TurnMetadataEdit,
    ) -> Result<()> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        if self.uses_event_history() {
            return self.save_event_turn_metadata(exchange, edit);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let retained = load_owner(&transaction, &exchange.session_id, &edit.address)?
            .context("accepted metadata has no durable turn owner")?;
        let turn = exchange
            .turn_by_address(&edit.address)
            .context("accepted metadata lost its turn")?;
        ensure!(
            retained.exchange_id == exchange.id && retained.turn_id == turn.id(),
            "accepted metadata changed its original owner"
        );
        write_metadata(&transaction, &retained, edit)?;
        transaction.commit()?;
        Ok(())
    }

    /// Resolve late model and diagnostic evidence without hydrating source, message, or tool rows.
    pub(crate) fn save_settled_turn_metadata(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        event: &TurnEvent,
        now_ms: i64,
    ) -> Result<SettledTurnMetadata> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
            return Err(failure.into());
        }
        if self.uses_event_history() {
            return self.save_event_settled_turn_metadata(session_id, address, event, now_ms);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let Some(retained) =
            load_owner(&transaction, session_id, address)?.filter(|owner| owner.settled)
        else {
            return Ok(SettledTurnMetadata::Unresolved);
        };
        let Some(change) = TurnMetadataChange::prepare(
            retained.facts.state,
            retained.facts.resolved_model.as_ref(),
            &retained.facts.errors,
            event,
        )?
        else {
            return Ok(SettledTurnMetadata::Duplicate);
        };
        let clock: ToolClock = super::decode(
            retained
                .clock
                .as_deref()
                .context("metadata owner has no clock")?,
        )?;
        let edit = TurnMetadataEdit {
            address: address.clone(),
            state: retained.facts.state,
            elapsed_ms: clock.elapsed(now_ms),
            change,
        };
        write_metadata(&transaction, &retained, &edit)?;
        transaction.commit()?;
        Ok(SettledTurnMetadata::Committed {
            exchange_id: retained.exchange_id,
            turn_id: retained.turn_id,
            edit: Box::new(edit),
        })
    }

    /// Confirm the latest root turn by durable identity without loading its exchange.
    pub(crate) fn latest_root_turn_is(
        &self,
        session_id: &str,
        exchange_id: &str,
        turn_id: &str,
    ) -> Result<bool> {
        if self.uses_event_history() {
            return Ok(self
                .latest_exchange_frontier(session_id)?
                .is_some_and(|frontier| {
                    frontier.id == exchange_id
                        && frontier.turn_count > 0
                        && (frontier
                            .last_turn
                            .is_some_and(|address| address.scope.turn_id.as_str() == turn_id)
                            || format!("{}:turn:{}", frontier.id, frontier.turn_count) == turn_id)
                }));
        }
        Ok(self.connection.query_row(
            "SELECT ?2 IS (SELECT id FROM exchange_record WHERE session_id=?1 AND agent_id=?4
                           ORDER BY ordinal DESC LIMIT 1)
                AND ?3 IS (SELECT turn_id FROM exchange_turn_header WHERE exchange_id=?2
                           ORDER BY ordinal DESC LIMIT 1)",
            params![
                session_id,
                exchange_id,
                turn_id,
                crate::session::HarnessSession::primary_agent_id(session_id)
            ],
            |row| row.get(0),
        )?)
    }

    /// Validate a native start replay under its original scope. An unknown address still needs admission.
    pub(crate) fn native_start_replay(
        &self,
        session_id: &str,
        address: &TurnAddress,
        started_at_ms: i64,
    ) -> Result<bool> {
        if self.uses_event_history() {
            return self.event_native_start_replay(session_id, address, started_at_ms);
        }
        let Some(owner) = load_owner(&self.connection, session_id, address)? else {
            return Ok(false);
        };
        ensure!(
            owner.facts.started_at_ms == started_at_ms,
            "native start timestamp cannot change"
        );
        Ok(true)
    }

    /// Validate a native completion replay without opening a settled exchange's body.
    pub(crate) fn settled_terminal_replay(
        &self,
        session_id: &str,
        address: &TurnAddress,
        received: &forge_provider_api::CompletedTurn,
    ) -> Result<bool> {
        if self.uses_event_history() {
            return self.event_terminal_replay(session_id, address, received);
        }
        self.read_snapshot(|| {
            let Some(owner) =
                load_owner(self.connection(), session_id, address)?.filter(|owner| owner.settled)
            else {
                return Ok(false);
            };
            let payload: Option<String> = self.connection.query_row(
                "SELECT json_extract(payload,'$.completed') FROM exchange_turn_header
                 WHERE exchange_id=?1 AND turn_id=?2",
                params![owner.exchange_id, owner.turn_id],
                |row| row.get(0),
            )?;
            let Some(payload) = payload else {
                return Ok(false);
            };
            let retained: forge_provider_api::CompletedTurn = super::decode(&payload)?;
            ensure!(&retained == received, "collected turn result cannot change");
            Ok(true)
        })
    }

    pub(crate) fn settled_turn_owner(
        &self,
        session_id: &str,
        address: &TurnAddress,
    ) -> Result<Option<String>> {
        if self.uses_event_history() {
            return self.event_settled_turn_owner(session_id, address);
        }
        Ok(load_owner(self.connection(), session_id, address)?
            .filter(|owner| owner.settled)
            .map(|owner| owner.exchange_id))
    }
}

/// Resolve and validate the turn's durable address under the caller's snapshot.
pub(super) fn load_owner(
    connection: &Connection,
    session_id: &str,
    address: &TurnAddress,
) -> Result<Option<TurnOwner>> {
    let owner = address.scope.owner();
    ensure!(
        owner.session_id().as_str() == session_id,
        "turn metadata crosses original session"
    );
    let retained = connection
        .query_row(
            "SELECT origin.exchange_id,origin.turn_id,origin.settled,header.payload,timing.clock
         FROM exchange_turn_address AS origin
         JOIN exchange_record AS exchange ON exchange.id=origin.exchange_id
           AND exchange.session_id=origin.session_id AND exchange.agent_id=origin.agent_id
         LEFT JOIN exchange_turn_header AS header USING(exchange_id,turn_id)
         LEFT JOIN exchange_tool_timing AS timing ON timing.exchange_id=origin.exchange_id
         WHERE origin.session_id=?1 AND origin.agent_id=?2 AND origin.invocation_thread=?3
           AND origin.invocation_exchange=?4 AND origin.invocation_turn=?5
           AND origin.native_thread=?6 AND origin.native_turn=?7",
            params![
                session_id,
                owner.agent_id().as_str(),
                address.scope.thread_id.as_str(),
                address.scope.exchange_id.as_str(),
                address.scope.turn_id.as_str(),
                address.thread_id.as_str(),
                address.turn_id.as_str()
            ],
            |row| {
                Ok((
                    row.get::<_, String>(0)?,
                    row.get::<_, String>(1)?,
                    row.get::<_, bool>(2)?,
                    row.get::<_, Option<String>>(3)?,
                    row.get::<_, Option<String>>(4)?,
                ))
            },
        )
        .optional()?;
    let Some((exchange_id, turn_id, settled, payload, clock)) = retained else {
        return Ok(None);
    };
    let facts: TurnFacts = super::decode(
        payload
            .as_deref()
            .context("turn metadata header is missing")?,
    )?;
    ensure!(
        facts.id == turn_id
            && &facts.provider == address
            && settled == (facts.state != TurnState::Running),
        "stored turn metadata disagrees with its original address"
    );
    Ok(Some(TurnOwner {
        exchange_id,
        turn_id,
        settled,
        clock,
        facts,
    }))
}

fn write_metadata(
    connection: &Connection,
    owner: &TurnOwner,
    edit: &TurnMetadataEdit,
) -> Result<()> {
    ensure!(
        owner.facts.state == edit.state,
        "stored turn metadata changed state"
    );
    let (path, payload) = match &edit.change {
        TurnMetadataChange::Model { previous, model } => {
            ensure!(
                &owner.facts.resolved_model == previous,
                "stored turn model changed predecessor"
            );
            ("$.resolved_model", super::encode(model)?)
        }
        TurnMetadataChange::Diagnostic { position, error } => {
            ensure!(
                owner.facts.errors.len() == *position && !owner.facts.errors.contains(error),
                "stored turn diagnostics changed predecessor"
            );
            ("$.errors[#]", super::encode(error)?)
        }
    };
    let updated = connection.execute(
        "UPDATE exchange_turn_header SET payload=json_set(payload,?3,json(?4))
         WHERE exchange_id=?1 AND turn_id=?2",
        params![owner.exchange_id, owner.turn_id, path, payload],
    )?;
    ensure!(
        updated == 1,
        "accepted metadata lost its durable turn header"
    );
    history_order::advance_observed_elapsed(connection, &owner.exchange_id, edit.elapsed_ms)
}

/// Check the original native turn and its still-uncollected terminal predecessor.
pub(super) fn verify_terminal_owner(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    terminal: &crate::turn::TurnCompletion,
) -> Result<()> {
    let owner = load_owner(connection, session_id, &terminal.address)?
        .context("terminal turn has no durable owner")?;
    ensure!(
        owner.exchange_id == exchange_id
            && owner.turn_id == terminal.turn_id
            && owner.facts.state == terminal.previous_state,
        "terminal turn changed its durable owner or state"
    );
    let predecessor: bool = connection.query_row(
        "SELECT json_extract(payload,'$.started_at_ms') IS ?3
            AND json_extract(payload,'$.completed_at_ms') IS ?4
            AND json_type(payload,'$.completed')='null'
         FROM exchange_turn_header WHERE exchange_id=?1 AND turn_id=?2",
        params![
            exchange_id,
            terminal.turn_id,
            terminal.started_at_ms,
            terminal.previous_completed_at_ms
        ],
        |row| row.get(0),
    )?;
    ensure!(
        predecessor,
        "terminal turn changed its durable completion predecessor"
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use forge_provider_api::{
        ModelId, ProviderEvent, ProviderFailureKind, ProviderOperation, turn::TurnCompletionReason,
    };

    #[test]
    fn turn_metadata_is_addressed_and_timing_failure_rolls_back() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("turn-metadata");
        let address = crate::turn::test_support::address(&exchange, "turn");
        let indexed = store.uses_event_history();
        let scope = address.scope.clone().into();
        let evidence = |event| ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event,
        };
        if indexed {
            store.save_event_exchange_opening(&exchange)?;
            super::super::test::seed_event_turn_request(&store, &address.scope, 9)?;
            let start = exchange
                .observe_provider_evidence(
                    &scope,
                    &evidence(TurnEvent::Started(
                        forge_provider_api::turn::TurnStarted::new(10),
                    )),
                    10,
                    Vec::new(),
                )?
                .turn_start
                .context("admitted native start")?;
            assert!(store.save_native_turn_start(&exchange, &start)?);
        } else {
            exchange.start_turn(address.clone(), 10)?;
            store.save_exchange(&exchange)?;
        }
        let model = |id, observed_at_ms| -> Result<ResolvedModel> {
            Ok(ResolvedModel {
                model_id: ModelId::new(id)?,
                observed_at_ms,
            })
        };
        let first = model("model-a", 15)?;
        let changed = exchange.observe_provider_evidence(
            &scope,
            &evidence(TurnEvent::ModelResolved(first.clone())),
            15,
            Vec::new(),
        )?;
        let edit = changed.turn_metadata.context("accepted model")?;
        store.connection().execute_batch(if indexed {
            "CREATE TEMP TRIGGER fail_metadata_timing BEFORE INSERT ON session_event
             WHEN NEW.kind = 'exchange_clock_changed'
             BEGIN SELECT RAISE(ABORT,'timing rejected'); END;"
        } else {
            "CREATE TEMP TRIGGER fail_metadata_timing BEFORE UPDATE ON exchange_tool_timing
             BEGIN SELECT RAISE(ABORT,'timing rejected'); END;"
        })?;
        let error = store.save_turn_metadata(&exchange, &edit).unwrap_err();
        assert!(format!("{error:#}").contains("timing rejected"));
        let restored = store
            .load_exchange(&exchange.id)?
            .context("metadata owner")?;
        assert!(
            restored
                .turn_by_address(&address)
                .unwrap()
                .resolved_model()
                .is_none()
        );
        store.connection().execute_batch(if indexed {
            "DROP TRIGGER fail_metadata_timing;
             CREATE TEMP TRIGGER forbid_metadata_rewrite BEFORE UPDATE ON session_event
             WHEN OLD.kind = 'exchange_opened'
             BEGIN SELECT RAISE(ABORT,'metadata rewrote exchange history'); END;"
        } else {
            "DROP TRIGGER fail_metadata_timing;
             CREATE TEMP TRIGGER forbid_metadata_rewrite BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'metadata rewrote exchange history'); END;"
        })?;
        store.save_turn_metadata(&exchange, &edit)?;
        let restored = store
            .load_exchange(&exchange.id)?
            .context("metadata owner")?;
        assert_eq!(
            restored.turn_by_address(&address).unwrap().resolved_model(),
            Some(&first)
        );
        assert!(store.latest_root_turn_is(
            &exchange.session_id,
            &exchange.id,
            restored.turn_by_address(&address).unwrap().id(),
        )?);

        store
            .connection()
            .execute_batch("DROP TRIGGER forbid_metadata_rewrite")?;
        let outcome = crate::turn::TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::Normal,
        };
        if indexed {
            let message = exchange
                .observe_provider_evidence(
                    &scope,
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: forge_provider_api::ItemId::new("history-body")?,
                        event: forge_provider_api::ItemEvent::Started(
                            forge_provider_api::ItemStart::AgentMessage(
                                forge_provider_api::AgentMessageStart {
                                    text: "retained message".to_owned().into(),
                                    classification:
                                        forge_provider_api::MessageClassification::Unclassified,
                                },
                            ),
                        ),
                    },
                    16,
                    Vec::new(),
                )?
                .message
                .context("admitted message")?;
            assert!(store.save_addressed_item_admission(&exchange, Some(&message), None)?);
            let result = forge_provider_api::TurnResult::new(
                outcome,
                18,
                None,
                Vec::new(),
                Vec::new(),
                None,
            )?;
            let receipt =
                crate::provider::test_support::completed_turn(address.scope.clone(), result)?;
            let terminal = exchange
                .prepare_terminal_turn(&address, &receipt, 18)?
                .context("terminal evidence")?;
            store.save_terminal_turn(&exchange, &terminal)?;
            exchange.apply_terminal_turn(&terminal);
            exchange.finish(crate::exchange::ExchangeOutcome::Complete, 19)?;
            store.save_event_exchange_close(&exchange)?;
        } else {
            let completed = crate::turn::test_support::completed_event(&address, outcome, 18);
            exchange.observe_event(&completed, 18)?;
            exchange.finish(crate::exchange::ExchangeOutcome::Complete, 19)?;
            store.save_exchange(&exchange)?;
        }
        let diagnostic = TurnEvent::Error {
            error: ProviderFailure::new(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Rejected,
            ),
        };
        store.connection().execute(
            if indexed {
                "DELETE FROM content_chunk WHERE stream_id IN (
                   SELECT stream_id FROM session_event WHERE exchange_id=?1 AND kind = 'message_opened'
                 )"
            } else {
                "DELETE FROM exchange_source_order WHERE exchange_id=?1"
            },
            [&exchange.id],
        )?;
        assert!(store.load_exchange(&exchange.id).is_err());
        let SettledTurnMetadata::Committed { edit, .. } =
            store.save_settled_turn_metadata(&exchange.session_id, &address, &diagnostic, 21)?
        else {
            anyhow::bail!("diagnostic did not reach its settled owner");
        };
        assert!(exchange.project_turn_metadata(&edit));
        assert!(matches!(
            store.save_settled_turn_metadata(&exchange.session_id, &address, &diagnostic, 23)?,
            SettledTurnMetadata::Duplicate,
        ));
        let conflict = TurnEvent::ModelResolved(model("model-b", 24)?);
        assert!(
            store
                .save_settled_turn_metadata(&exchange.session_id, &address, &conflict, 24)
                .unwrap_err()
                .to_string()
                .contains("completed turn rejects model changes")
        );
        Ok(())
    }
}
