//! Finish the work an ended input leaves behind.
use super::*;
use crate::session::provider::ProviderError;
use crate::session::provider::lifecycle_error::classify;
use crate::session::turn_interrupt::{InterruptFailure, TurnInterrupt};
use forge_provider_api::ProviderOperation;

/// How the input ended, which decides what still has to stop.
pub(super) enum InputEnd {
    /// The exchange closed itself and already finished its tools and provider work.
    Closed(FailureAction),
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
        input.waiting_change = None;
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
            FailureAction::ReplaceSession,
            Some(InterruptFailure::new(
                FailureAction::ReplaceSession,
                ProviderError::MutationUnconfirmed,
            )),
        ),
    };
    let (retired, stop_failure) = match failure {
        Some(failure) => {
            errors.extend(failure.error);
            let reported = failure.reported.map(|report| (report.code, report.message));
            (failure.retired, reported)
        }
        None => (false, None),
    };
    if let Err(error) = approvals {
        errors.push(error);
        if stopped {
            action = block_host(action);
        }
    }
    let mut catalog = None;
    let mut updates = Vec::new();
    if let Some(input) = input.as_mut() {
        let failures = collect_jobs(input, tools_finished, &mut catalog, &mut updates).await;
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
        catalog,
        updates,
        stopped,
        closing_capture: None,
        retired,
        stop_failure,
    }
}

async fn end_provider_work(
    end: InputEnd,
    original: &crate::HarnessError,
) -> Result<FailureAction, InterruptFailure> {
    match end {
        InputEnd::Closed(action) => Ok(action),
        InputEnd::Unhandled(interrupt) => {
            if let Some(interrupt) = interrupt? {
                interrupt.run(None).await?;
            }
            Ok(FailureAction::unsettled(original))
        }
        InputEnd::Stopped(interrupt) => {
            if let Some(interrupt) = interrupt? {
                interrupt.abandon().await?;
            }
            Ok(FailureAction::Interrupt)
        }
    }
}

/// Wait for the input's jobs, keep their events in order, and return their failures.
async fn collect_jobs(
    input: &mut RunningInput,
    tools_finished: bool,
    catalog: &mut Option<Box<crate::session::provider::ProviderSessionSettings>>,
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
            Ok(ExchangeWake::Update(update)) => {
                if let crate::session::updates::SessionUpdate::Configuration {
                    catalog: next, ..
                } = &*update
                {
                    *catalog = Some(next.clone());
                }
                updates.push(*update);
            }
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
fn block_host(action: FailureAction) -> FailureAction {
    match action {
        FailureAction::Block(BlockReason::Storage) => action,
        _ => FailureAction::Block(BlockReason::Host),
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
