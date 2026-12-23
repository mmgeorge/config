use crate::error::Result;
use forge_provider_api::turn::TurnOutcome;
use rusqlite::Connection;

use super::notice::{self, NoticeOwner, StatusNotice};
#[cfg(test)]
pub(super) use forge_history::turn::addressed_owner;
pub(super) use forge_history::turn::{InterruptionCause, TurnFinish, TurnOwner, record};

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
    use super::{Connection, Result, TurnOwner};
    use crate::error::ensure;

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
