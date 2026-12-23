#[cfg(test)]
use crate::clock::{Clock as _, SystemClock};
use crate::error::Result;
#[cfg(test)]
use crate::error::ensure;
use forge_provider_api::turn::TurnOutcome;
#[cfg(test)]
use forge_provider_api::{CompletedTurn, TurnAddress};
use rusqlite::Connection;
#[cfg(test)]
use rusqlite::TransactionBehavior;

#[cfg(test)]
use crate::{
    history::{SqliteStore, history_turn_metadata::SettledTurnMetadata},
    session::Exchange,
};
#[cfg(test)]
use forge_exchange::turn::{TurnMetadataChange, TurnMetadataEdit, TurnState};

use super::notice::{self, NoticeOwner, StatusNotice};
#[cfg(test)]
use forge_history::turn::metadata::write_metadata;

#[cfg(test)]
pub(super) use forge_history::turn::addressed_owner;
pub(super) use forge_history::turn::{InterruptionCause, TurnFinish, TurnOwner, record};
#[cfg(test)]
impl SqliteStore {
    /// Append the accepted metadata edit under the exact executing or finished request.
    #[cfg(test)]
    pub(in crate::history) fn save_event_turn_metadata(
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
        let now = SystemClock.now_ms();
        write_metadata(owner, &transaction, edit, now)?;
        transaction.commit()?;
        Ok(())
    }

    #[cfg(test)]
    pub(in crate::history) fn save_event_settled_turn_metadata(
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
        if owner.acknowledged_id(&transaction)?.is_none() {
            return Ok(SettledTurnMetadata::Unresolved);
        }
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
            edit: Box::new(edit),
        })
    }

    #[cfg(test)]
    pub(in crate::history) fn event_settled_turn_owner(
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

    #[cfg(test)]
    pub(in crate::history) fn event_native_start_replay(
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

    #[cfg(test)]
    pub(in crate::history) fn event_terminal_replay(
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
    let Some(heading) = forge_transcript::event::turn_stop_notice(stop_reason) else {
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
    .map_err(crate::HarnessError::from)
}

#[cfg(test)]
pub(super) mod fixture {
    use super::{Connection, Result, TurnOwner, ensure};

    /// Create a collected receipt for fixtures that seed indexed terminal rows directly.
    pub(in crate::history::event_store) fn collected(
        owner: TurnOwner<'_>,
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
        let mut scope = forge_provider_api::InvocationScope::new(
            crate::session::provider::ThreadOwner::root(owner.session_id),
            owner.exchange_id,
        );
        scope.turn_id = forge_provider_api::TurnId::new(owner.turn_id)?;
        Ok(crate::session::provider::test_support::completed_turn(
            scope, result,
        )?)
    }

    /// Admit a real turn while seeding its owning exchange's storage fixture.
    pub(in crate::history::event_store) fn admit(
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
