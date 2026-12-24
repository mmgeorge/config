use super::*;

/// Start an approved clarification after its notifications have been published.
pub(super) fn clarification_published(
    session: &mut Session,
    phase: &mut TurnPhase,
    transaction: &mut RunningTurn,
    start: &mut TurnStart,
    result: Result<()>,
) -> Result<ForegroundAction> {
    let finalization = transaction.finalization.as_mut().context("finalization is missing")?;
    crate::error::ensure!(
        finalization.phase == FinalizationPhase::ClarificationPublication,
        "clarification publication was not pending"
    );
    result?;
    if finalization.collection.is_some() {
        finalization.clarification_request = None;
        start.clarification = None;
        finalization.resume(Err(ProviderError::Cancelled), None)?;
        return Ok(ForegroundAction::Wait);
    }
    let request = finalization
        .clarification_request
        .take()
        .context("clarification request is missing")?;
    start.clarification = None;
    let task = session
        .tasks
        .current()?
        .filter(|task| task.entry_accepted());
    transaction.context.task = task.as_ref().map(TurnTask::from);
    transaction.mode = request.mode;
    let continuation = PendingContinuation { request, command: None, retry: Default::default() };
    restart_native(session, phase, transaction, continuation)
}

/// Restart a continuation that never reached the provider after its questions resolve.
pub(super) fn resume_stale(
    session: &mut Session,
    phase: &mut TurnPhase,
    transaction: &mut RunningTurn,
) -> Result<ForegroundAction> {
    let finalization = transaction.finalization.as_mut().context("finalization is missing")?;
    if finalization.collection.is_some() {
        finalization.pending_stale_continuation = None;
        finalization.resume(Err(ProviderError::Cancelled), None)?;
        return Ok(ForegroundAction::Wait);
    }
    if session
        .observer.questions
        .snapshot()
        .required_in_exchange(&transaction.context.exchange.record().id)
    {
        finalization.phase = FinalizationPhase::WaitingStaleQuestion;
        transaction.question_enabled = true;
        return Ok(ForegroundAction::Wait);
    }
    let pending = finalization
        .pending_stale_continuation
        .take()
        .context("stale continuation input is missing")?;
    crate::error::ensure!(
        transaction.context.exchange.record().state() != ExchangeState::Complete,
        "stale continuation cannot reopen a completed exchange"
    );
    restart_native(session, phase, transaction, pending)
}

fn restart_native(
    session: &Session,
    phase: &mut TurnPhase,
    transaction: &mut RunningTurn,
    continuation: PendingContinuation,
) -> Result<ForegroundAction> {
    let PendingContinuation { request, command, retry } = continuation;
    transaction.request = request;
    transaction.queue_continuation(session, command, retry)?;
    *phase = TurnPhase::Running;
    Ok(ForegroundAction::Wait)
}
