//! Finish the work an ended input leaves behind.
use super::*;
use super::cleanup::StoppedTurn;
use crate::session::provider::ProviderError;
use crate::session::provider::lifecycle_error::classify;
use crate::session::turn_interrupt::{InterruptFailure, TurnInterrupt};
use forge_provider_api::ProviderOperation;

/// How the input ended, which decides what still has to stop.
pub(super) enum InputEnd {
    /// The exchange closed itself and already finished its tools and provider work.
    Closed(RecoveryAction),
    /// An error escaped the exchange, so its turn can still be running.
    Unhandled(Result<Option<TurnInterrupt>, InterruptFailure>),
    /// The user pressed Stop, and history already records it.
    Stopped(Result<Option<TurnInterrupt>, InterruptFailure>),
}

/// Stop the input's provider work, then collect its jobs and updates.
///
/// This runs outside the session loop and changes no session state.
pub(super) async fn finish_ended_input(
    mut input: Option<RunningInput>,
    original: crate::HarnessError,
    end: InputEnd,
    approvals: Arc<crate::session::provider::approval::Approvals>,
    session_id: String,
) -> EndedInput {
    if let Some(input) = input.as_mut() {
        if let Some(request) = &mut input.request {
            request.reject_callbacks();
        }
        input.release_steering();
        input.reject_pending_callbacks();
        input.jobs.pending.retain(|job| job.runs_during_stop());
        input.start_cleanup_jobs();
    }
    let stopped = matches!(end, InputEnd::Stopped(_));
    let tools_finished = matches!(end, InputEnd::Closed(_));
    let mut errors = Vec::new();
    let approvals = catch_panic(async {
        approvals
            .cancel_thread(
                &crate::session::provider::ThreadIdentity::root(&session_id),
                None,
            )
            .map_err(|error| classify(ProviderOperation::TurnStart, error))
    });
    let provider = std::panic::AssertUnwindSafe(end_provider_work(end, &original)).catch_unwind();
    let (approvals, provider) = tokio::join!(approvals, provider);
    let (mut action, failure) = match provider {
        Ok(Ok(action)) => (action, None),
        Ok(Err(failure)) => (failure.action, Some(failure)),
        Err(_) => (
            RecoveryAction::ReplaceSession,
            Some(InterruptFailure::new(
                RecoveryAction::ReplaceSession,
                ProviderError::MutationUnconfirmed,
            )),
        ),
    };
    let mut stop = stopped.then_some(StoppedTurn {
        closing_capture: None,
        retired: false,
        failure: None,
    });
    if let Some(failure) = failure {
        errors.extend(failure.error);
        if let Some(stop) = &mut stop {
            stop.retired = failure.retired;
            stop.failure = failure.reported.map(|report| (report.code, report.message));
        }
    }
    if let Err(error) = approvals {
        errors.push(error);
        if stopped {
            action = block_host(action);
        }
    }
    let mut updates = Vec::new();
    if let Some(input) = input.as_mut() {
        let failures = collect_jobs(input, tools_finished, &mut updates).await;
        if !failures.is_empty() && !tools_finished {
            action = block_host(action);
        }
        errors.extend(
            failures
                .into_iter()
                .map(|error| classify(ProviderOperation::TurnStart, error)),
        );
    }
    EndedInput {
        action,
        input,
        original,
        cleanup: forge_provider_api::error::combine_errors(errors),
        updates,
        stop,
    }
}

async fn end_provider_work(
    end: InputEnd,
    original: &crate::HarnessError,
) -> Result<RecoveryAction, InterruptFailure> {
    match end {
        InputEnd::Closed(action) => Ok(action),
        InputEnd::Unhandled(interrupt) => {
            if let Some(interrupt) = interrupt? {
                interrupt.run(None).await?;
            }
            Ok(RecoveryAction::unsettled(original))
        }
        InputEnd::Stopped(interrupt) => {
            if let Some(interrupt) = interrupt? {
                interrupt.abandon().await?;
            }
            Ok(RecoveryAction::Interrupt)
        }
    }
}

/// Wait for the input's jobs, keep their events in order, and return their failures.
async fn collect_jobs(
    input: &mut RunningInput,
    tools_finished: bool,
    updates: &mut Vec<crate::session::updates::SessionUpdate>,
) -> Vec<crate::HarnessError> {
    let mut failures = Vec::new();
    if !tools_finished
        && let Some(running) = input.request.as_mut().and_then(InputRequest::running_mut)
        && let Err(error) = running.turn.abort_send().await
    {
        failures.push(error);
    }
    input
        .jobs
        .drain(|wake| match wake {
            Ok(ExchangeWake::Update(update)) => updates.push(*update),
            Ok(ExchangeWake::Event(event)) => input.unapplied.push(*event),
            Err(error) => failures.push(error),
        })
        .await;
    if !tools_finished && let Err(error) = input.finish_cancelled_tools() {
        failures.push(error);
    }
    // A steering job that finished during collection can return its input to this turn.
    input.release_steering();
    failures
}

/// Forge's own state is uncertain, so a new provider thread alone cannot fix it.
fn block_host(action: RecoveryAction) -> RecoveryAction {
    match action {
        RecoveryAction::Block(BlockReason::Storage) => action,
        _ => RecoveryAction::Block(BlockReason::Host),
    }
}

async fn catch_panic(
    work: impl Future<Output = Result<(), ProviderError>>,
) -> Result<(), ProviderError> {
    std::panic::AssertUnwindSafe(work)
        .catch_unwind()
        .await
        .unwrap_or(Err(ProviderError::MutationUnconfirmed))
}
