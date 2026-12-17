use crate::error::Result;

use crate::exchange::Exchange;
use crate::turn::TurnMetadataEdit;
use forge_provider_api::{TurnAddress, TurnEvent};

use super::SqliteStore;

#[derive(Debug)]
pub(crate) enum SettledTurnMetadata {
    Unresolved,
    Duplicate,
    Retracted,
    Committed {
        exchange_id: String,
        turn_id: String,
        edit: Box<TurnMetadataEdit>,
    },
}

impl SqliteStore {
    /// Persist the exact accepted model or diagnostic edit.
    pub(crate) fn save_turn_metadata(
        &mut self,
        exchange: &Exchange,
        edit: &TurnMetadataEdit,
    ) -> Result<()> {
        if let Some(failure) = self.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        self.save_event_turn_metadata(exchange, edit)
    }

    /// Resolve late model and diagnostic evidence without hydrating source, message, or tool rows.
    pub(crate) fn save_settled_turn_metadata(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        event: &TurnEvent,
        now_ms: i64,
    ) -> Result<SettledTurnMetadata> {
        if let Some(failure) = self.history_write_failure(session_id) {
            return Err(failure.into());
        }
        self.save_event_settled_turn_metadata(session_id, address, event, now_ms)
    }

    /// Confirm the latest root turn by durable identity without loading its exchange.
    pub(crate) fn latest_root_turn_is(
        &self,
        session_id: &str,
        exchange_id: &str,
        turn_id: &str,
    ) -> Result<bool> {
        Ok(self
            .latest_exchange_frontier(session_id)?
            .is_some_and(|frontier| {
                frontier.id == exchange_id
                    && frontier.turn_count > 0
                    && (frontier
                        .last_turn
                        .is_some_and(|address| address.scope.turn_id.as_str() == turn_id)
                        || format!("{}:turn:{}", frontier.id, frontier.turn_count) == turn_id)
            }))
    }

    /// Validate a native start replay under its original scope. An unknown address still needs admission.
    pub(crate) fn native_start_replay(
        &self,
        session_id: &str,
        address: &TurnAddress,
        started_at_ms: i64,
    ) -> Result<bool> {
        self.event_native_start_replay(session_id, address, started_at_ms)
    }

    /// Validate a native completion replay without opening a settled exchange's body.
    pub(crate) fn settled_terminal_replay(
        &self,
        session_id: &str,
        address: &TurnAddress,
        received: &forge_provider_api::CompletedTurn,
    ) -> Result<bool> {
        self.event_terminal_replay(session_id, address, received)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::error::Context;
    use crate::session::SessionStore;
    use forge_provider_api::{
        ModelId, ProviderEvent, ProviderFailure, ProviderFailureKind, ProviderOperation,
        ResolvedModel, turn::TurnCompletionReason,
    };
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    #[test]
    fn turn_metadata_commits_without_reads_and_rolls_back_with_its_notice() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("1");
        store.save_event_exchange_opening(&exchange)?;
        let address = super::super::test::allocate_fixture_turn(&store, &exchange, 9)?;
        let scope = address.scope.clone().into();
        let evidence = |event| ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event,
        };
        let start = crate::exchange::fixture::start(
            &mut exchange,
            &scope,
            &evidence(TurnEvent::Started(
                forge_provider_api::turn::TurnStarted::new(10),
            )),
        )?
        .context("admitted native start")?;
        assert!(store.save_native_turn_start(&exchange, &start, &[])?);
        let model = ResolvedModel {
            model_id: ModelId::new("model-a")?,
            observed_at_ms: 15,
        };
        let crate::exchange::ExchangeChange::Metadata(edit) = exchange.observe_provider_evidence(
            &scope,
            &evidence(TurnEvent::ModelResolved(model.clone())),
            15,
            Vec::new(),
        )?
        else {
            crate::error::bail!("accepted model");
        };
        store
            .connection()
            .authorizer(Some(|context: AuthContext<'_>| {
                if matches!(context.action, AuthAction::Select) {
                    Authorization::Deny
                } else {
                    Authorization::Allow
                }
            }))?;
        let written = store.save_turn_metadata(&exchange, &edit);
        store
            .connection()
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        written?;

        let turn_id = address.scope.turn_id.as_str();
        let saved_model: String = store.connection().query_row(
            "SELECT resolved_model_json FROM turn WHERE id = ?1",
            [turn_id],
            |row| row.get(0),
        )?;
        assert_eq!(serde_json::from_str::<ResolvedModel>(&saved_model)?, model);

        let result = forge_provider_api::TurnResult::new(
            crate::turn::TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            18,
            None,
            Vec::new(),
            Vec::new(),
            None,
        )?;
        let receipt = crate::provider::test_support::completed_turn(address.scope.clone(), result)?;
        let terminal = exchange
            .prepare_terminal_turn(&address, &receipt, 18)?
            .context("terminal evidence")?;
        store.save_terminal_turn(&exchange, &terminal, &[])?;
        exchange.apply_terminal_turn(&terminal);

        store.connection().execute_batch(
            "CREATE TEMP TRIGGER fail_turn_notice BEFORE INSERT ON notice
             BEGIN SELECT RAISE(ABORT, 'turn notice rejected'); END;",
        )?;
        let error =
            ProviderFailure::new(ProviderOperation::TurnStart, ProviderFailureKind::Rejected);
        let diagnostic = TurnEvent::Error {
            error,
            message: None,
        };
        let failed = store
            .save_settled_turn_metadata(&exchange.session_id, &address, &diagnostic, 21)
            .unwrap_err();
        assert!(crate::storage::distinct_cause_message(&failed).contains("turn notice rejected"));
        let saved_diagnostic_count = |store: &SqliteStore| -> Result<usize> {
            Ok(store.connection().query_row(
                "SELECT json_array_length(diagnostics_json) FROM turn WHERE id = ?1",
                [turn_id],
                |row| row.get(0),
            )?)
        };
        assert_eq!(saved_diagnostic_count(&store)?, 0);

        store
            .connection()
            .execute_batch("DROP TRIGGER fail_turn_notice")?;
        let SettledTurnMetadata::Committed { edit, .. } =
            store.save_settled_turn_metadata(&exchange.session_id, &address, &diagnostic, 21)?
        else {
            crate::error::bail!("diagnostic did not reach its settled owner");
        };
        assert!(exchange.project_turn_metadata(&edit));
        assert_eq!(saved_diagnostic_count(&store)?, 1);
        assert!(matches!(
            store.save_settled_turn_metadata(&exchange.session_id, &address, &diagnostic, 23)?,
            SettledTurnMetadata::Duplicate,
        ));
        let conflict = TurnEvent::ModelResolved(ResolvedModel {
            model_id: ModelId::new("model-b")?,
            observed_at_ms: 24,
        });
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
