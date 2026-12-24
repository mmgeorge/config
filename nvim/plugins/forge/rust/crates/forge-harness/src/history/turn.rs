use crate::error::Result;
use forge_provider_api::turn::TurnOutcome;
use rusqlite::Connection;

use super::notice::{self, NoticeLocation, StatusNotice};
#[cfg(test)]
pub(super) use forge_history::turn::turn_key;
pub(super) use forge_history::turn::{InterruptionCause, TurnFinish, TurnKey, record};

/// Save a provider stop-reason notice under the committed native turn.
pub(super) fn retain_stop_reason(
    turn_key: TurnKey<'_>,
    connection: &Connection,
    occurred_at_ms: i64,
    outcome: TurnOutcome,
) -> Result<()> {
    use forge_provider_api::turn::TurnEndReason;

    let TurnOutcome::Completed { stop_reason } = outcome else {
        return Ok(());
    };
    let Some(heading) = forge_transcript::event::turn_stop_notice(stop_reason) else {
        return Ok(());
    };
    let kind = match stop_reason {
        TurnEndReason::Refusal => StatusNotice::TurnRefused,
        TurnEndReason::TokenLimit => StatusNotice::TurnTokenLimit,
        TurnEndReason::RequestLimit => StatusNotice::TurnRequestLimit,
        TurnEndReason::Normal => {
            unreachable!("normal completion has no terminal notice")
        }
    };
    notice::record_turn_status_row(
        connection,
        NoticeLocation::invocation(turn_key.session_id, turn_key.exchange_id, turn_key.turn_id)?,
        &format!("turn:{}:outcome", turn_key.turn_id),
        occurred_at_ms,
        kind,
        heading,
    )
    .map_err(crate::HarnessError::from)
}

#[cfg(test)]
pub(super) mod fixture {
    use super::{Connection, Result, TurnKey};
    use crate::error::ensure;

    /// Create a collected receipt for fixtures that seed indexed terminal rows directly.
    pub(in crate::history) fn collected(
        turn_key: TurnKey<'_>,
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
            crate::session::provider::ThreadIdentity::root(turn_key.session_id),
            turn_key.exchange_id,
        );
        scope.turn_id = forge_provider_api::TurnId::new(turn_key.turn_id)?;
        Ok(crate::session::provider::test_support::completed_turn(
            scope, result,
        )?)
    }

    /// Admit a real turn while seeding its owning exchange's storage fixture.
    pub(in crate::history) fn admit(
        connection: &Connection,
        turn_key: TurnKey<'_>,
        requested_at_ms: i64,
    ) -> Result<()> {
        let provider = connection.query_row(
            "SELECT provider FROM session WHERE id = ?1",
            [turn_key.session_id],
            |row| row.get::<_, String>(0),
        )?;
        let turn_id = forge_history::exchange::start::allocate_turn(
            connection,
            &turn_key.exchange_id.into(),
            &provider,
            None,
            requested_at_ms,
            &forge_history::exchange::start::TurnInput::default(),
        )?;
        ensure!(
            turn_id.as_str() == turn_key.turn_id,
            "fixture admitted a different turn ({turn_id})"
        );
        Ok(())
    }
}
