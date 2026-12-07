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
        {
            return self.save_event_provider_retry(exchange, address, previous, now_ms);
        }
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
        {
            return self.save_event_turn_metadata(exchange, edit);
        }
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
        {
            return self.save_event_settled_turn_metadata(session_id, address, event, now_ms);
        }
    }

    /// Confirm the latest root turn by durable identity without loading its exchange.
    pub(crate) fn latest_root_turn_is(
        &self,
        session_id: &str,
        exchange_id: &str,
        turn_id: &str,
    ) -> Result<bool> {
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

    /// Validate a native start replay under its original scope. An unknown address still needs admission.
    pub(crate) fn native_start_replay(
        &self,
        session_id: &str,
        address: &TurnAddress,
        started_at_ms: i64,
    ) -> Result<bool> {
        return self.event_native_start_replay(session_id, address, started_at_ms);
    }

    /// Validate a native completion replay without opening a settled exchange's body.
    pub(crate) fn settled_terminal_replay(
        &self,
        session_id: &str,
        address: &TurnAddress,
        received: &forge_provider_api::CompletedTurn,
    ) -> Result<bool> {
        return self.event_terminal_replay(session_id, address, received);
    }

    pub(crate) fn settled_turn_owner(
        &self,
        session_id: &str,
        address: &TurnAddress,
    ) -> Result<Option<String>> {
        return self.event_settled_turn_owner(session_id, address);
    }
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

        let scope = address.scope.clone().into();
        let evidence = |event| ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event,
        };
        {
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
        store.connection().execute_batch({
            "CREATE TEMP TRIGGER fail_metadata_timing BEFORE INSERT ON session_event
             WHEN NEW.kind = 'exchange_clock_changed'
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
        store.connection().execute_batch({
            "DROP TRIGGER fail_metadata_timing;
             CREATE TEMP TRIGGER forbid_metadata_rewrite BEFORE UPDATE ON session_event
             WHEN OLD.kind = 'exchange_opened'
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
        {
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
        }
        let diagnostic = TurnEvent::Error {
            error: ProviderFailure::new(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Rejected,
            ),
        };
        store.connection().execute(
            {
                "DELETE FROM content_chunk WHERE stream_id IN (
                   SELECT stream_id FROM session_event WHERE exchange_id=?1 AND kind = 'message_opened'
                 )"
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
