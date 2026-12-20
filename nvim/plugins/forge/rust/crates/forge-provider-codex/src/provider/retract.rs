//! Withdraw only the exact cancelled input authorized for rollback.

use super::CodexProvider;
use super::history::{ThreadHistory, retractable_turn};
use super::session::CodexBinding;
use crate::error::failure;
use crate::transport::requests;
use forge_provider_api::ProviderError;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::events;
use forge_provider_api::session::BindingId;
use std::sync::atomic::Ordering;

impl CodexProvider {
    pub(super) async fn retract_input(
        &self,
        binding: &BindingId,
        request: forge_provider_api::InputRetractRequest,
    ) -> Result<forge_provider_api::InputRetractOutcome, ProviderError> {
        use forge_provider_api::{
            InputRetractOutcome as Outcome, InputRetractUnavailable as Unavailable,
            RetractionAuthorization,
        };
        let session = self.binding(binding).await?;
        let _admission = session.admission.lock().await;
        match request.authorization {
            RetractionAuthorization::OutputFreeCancellation => {}
        }
        session.check_input_admission(ProviderOperation::InputRetract)?;
        if session.active.lock().await.is_some() {
            return Ok(Outcome::Unavailable(Unavailable::HistoryBoundaryChanged));
        }
        let rollback = session.rollback.lock().await;
        let Some(authorization) = rollback.as_ref() else {
            return Ok(Outcome::Unavailable(Unavailable::NotCancelled));
        };
        if authorization.scope != request.scope
            || authorization.submission_id != request.submission_id
            || authorization.attempt_id != request.attempt_id
        {
            return Ok(Outcome::Unavailable(Unavailable::WrongInvocation));
        }
        if authorization.turn_id.as_str() != request.boundary.as_str() {
            return Ok(Outcome::Unavailable(Unavailable::HistoryBoundaryChanged));
        }
        if session.normalization.lock().await.replay_sensitive {
            return Ok(Outcome::Unavailable(Unavailable::NotCancelled));
        }
        if !session.settlements.lock().await.get(&request.scope).is_some_and(|settlement| matches!(settlement, Ok(settlement) if matches!(settlement.completed.result().outcome(), forge_provider_api::turn::TurnOutcome::Interrupted))) {
            return Ok(Outcome::Unavailable(Unavailable::NotCancelled));
        }
        let rpc = session.rpc.lock().await;
        let history = rpc
            .request::<ThreadHistory>(
                "thread/read",
                requests::ReadThread {
                    thread_id: &authorization.thread_id,
                    include_turns: true,
                },
                ProviderOperation::InputRetract,
            )
            .await?;
        let history = history.map_err(|source| {
            failure(
                ProviderOperation::InputRetract,
                ProviderFailureKind::Protocol,
            )
            .with_source(source)
        })?;
        let turns = history.thread.turns;
        let Some(turn) = turns.last() else {
            return Ok(Outcome::Unavailable(Unavailable::HistoryBoundaryChanged));
        };
        if !retractable_turn(turn, &request) {
            return Ok(Outcome::Unavailable(Unavailable::HistoryBoundaryChanged));
        }
        let previous = turns.iter().rev().nth(1).and_then(|turn| turn.id.clone());
        // Record uncertainty before native mutation; a lost response never authorizes a second rollback.
        crate::operation::mark_changed();
        crate::operation::check()?;
        session.fenced.store(true, Ordering::Release);
        if let Err(error) = rpc
            .acknowledge(
                "thread/revert",
                requests::Revert {
                    thread_id: &authorization.thread_id,
                    before_turn_id: authorization.turn_id.as_str(),
                },
                ProviderOperation::InputRetract,
            )
            .await
        {
            // A runtime without `thread/revert` rejects it through the generic invalid-request
            // path before touching history. A positive rejection proves the cancelled turn
            // remains, so the binding stays live and the turn stays cancelled.
            if matches!(&error, ProviderError::Failure { failure, .. } if failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
            {
                if !session.closing.load(Ordering::Acquire)
                    && !session.invalidated.load(Ordering::Acquire)
                {
                    session.fenced.store(false, Ordering::Release);
                }
                return Ok(Outcome::Unavailable(Unavailable::Unsupported));
            }
            invalidate_retraction(&session, error).await;
            return Ok(Outcome::Unknown);
        }
        let history = match rpc
            .request::<ThreadHistory>(
                "thread/read",
                requests::ReadThread {
                    thread_id: &authorization.thread_id,
                    include_turns: true,
                },
                ProviderOperation::InputRetract,
            )
            .await
        {
            Ok(history) => history,
            Err(error) => {
                invalidate_retraction(&session, error).await;
                return Ok(Outcome::Unknown);
            }
        };
        let turns = match history {
            Ok(turns) => turns.thread.turns,
            Err(error) => {
                let error = failure(
                    ProviderOperation::InputRetract,
                    ProviderFailureKind::Protocol,
                )
                .with_source(error);
                invalidate_retraction(&session, error).await;
                return Ok(Outcome::Unknown);
            }
        };
        let checked = !turns
            .iter()
            .any(|turn| turn.id.as_deref() == Some(request.boundary.as_str()))
            && turns.last().and_then(|turn| turn.id.as_deref()) == previous.as_deref();
        if !checked {
            invalidate_retraction(
                &session,
                failure(
                    ProviderOperation::InputRetract,
                    ProviderFailureKind::HistoryConflict,
                ),
            )
            .await;
            return Ok(Outcome::Unknown);
        }
        let outcome = Outcome::Retracted {
            boundary: request.boundary.clone(),
        };
        drop(rollback);
        session.rollback.lock().await.take();
        // Harness clears its delivery record on retraction, so the next turn re-sends any
        // context the revert removed.
        if !session.closing.load(Ordering::Acquire) && !session.invalidated.load(Ordering::Acquire)
        {
            session.fenced.store(false, Ordering::Release);
        }
        Ok(outcome)
    }
}

/// Retain the first typed destructive-mutation failure and revoke every new binding admission.
async fn invalidate_retraction(session: &CodexBinding, error: ProviderError) {
    session.invalidated.store(true, Ordering::Release);
    session.fenced.store(true, Ordering::Release);
    session.sink.fail(events::EventDeliveryError::Observation(
        forge_provider_api::ObservationFailure::LifecycleUnavailable.with_cause(
            "Codex input retraction could not be confirmed",
            error.clone(),
        ),
    ));
    let mut retained = session.close_failure.lock().await;
    if retained.is_none() {
        *retained = Some(error.for_operation(ProviderOperation::InputRetract));
    }
}
