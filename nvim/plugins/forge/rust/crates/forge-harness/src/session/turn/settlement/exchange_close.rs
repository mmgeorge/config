use super::*;
use crate::session::{
    ExchangeOutcome, checks::CheckReservation, plan_execution::PendingExecutionPhase,
    provider::threads::SettlementError, tasks::PreparedPhaseClose,
};

type VerifiedPhase = (PreparedPhaseClose, CheckReservation);

enum ExchangeAfterTurn {
    Waiting,
    Closed,
    Released,
}

struct SettledReply {
    response: Result<CommandReply, ProtocolError>,
    events: Vec<SessionEvent>,
    exchange: ExchangeAfterTurn,
}

#[derive(Serialize)]
struct PlanVerificationNotice<'a> {
    kind: &'static str,
    code: &'static str,
    text: &'a str,
}

/// Close or park the exchange after the provider acknowledges settlement.
pub(super) fn turn_acknowledged(
    session: &mut Session,
    foreground: &mut ForegroundTurn,
    result: Result<(), SettlementError>,
) -> Result<ForegroundAction> {
    let ForegroundTurn::Active {
        phase: TurnPhase::Finalizing,
        transaction,
        start,
    } = foreground else {
        crate::error::bail!("foreground turn is not finalizing");
    };
    let finalization = transaction.finalization.as_mut().context("finalization is missing")?;
    let native_outcome = match &result {
        Ok(()) => "succeeded",
        Err(SettlementError::Stale) => "stale",
        Err(SettlementError::Unavailable) => "unavailable",
        Err(SettlementError::Provider(_)) => "provider_failed",
    };
    tracing::debug!(native_outcome, "native settlement completed");
    let action = finalization.apply_acknowledgment(
        transaction.engine.clone(),
        transaction.context.scope.clone(),
        result,
    )?;
    if !finalization.is_complete() {
        return Ok(action);
    }
    let reply = settle_exchange(session, transaction, start)?;
    release_turn(session, foreground, reply)
}

fn settle_exchange(
    session: &mut Session,
    transaction: &mut RunningTurn,
    start: &mut TurnStart,
) -> Result<SettledReply> {
    let finalization = transaction.finalization.as_mut().context("finalization is missing")?;
    let exchange = &mut transaction.context.exchange;
    let should_close = exchange.record().state() == ExchangeState::Finalizing;
    if should_close {
        close_exchange(
            session,
            finalization,
            exchange,
            transaction.pending_execution_phase.as_deref(),
            &mut start.events,
        )?;
    }
    crate::error::ensure!(finalization.reply.is_some(), "settled response is missing");
    crate::error::ensure!(
        session.exchange_runtime.is_none(),
        "another foreground runtime is already installed"
    );
    transaction.native.tool_admission.finish_foreground()?;
    session.turn_settlement.finish(&transaction.settlement)?;
    session.discard_answered_timeout_feedback(exchange.record())?;
    let response = finalization.reply.take().context("settled response is missing")?;
    let exchange_after_turn = if exchange.record().awaiting_input()
        || finalization.waiting_for_checks
        || (finalization.collection == Some(ForegroundCollection::Restart)
            && exchange.record().is_waiting())
    {
        let runtime = transaction.context.runtime.as_mut().context("missing exchange runtime")?;
        session.wait_for_next_turn(exchange, runtime)?;
        ExchangeAfterTurn::Waiting
    } else if should_close {
        ExchangeAfterTurn::Closed
    } else {
        ExchangeAfterTurn::Released
    };
    let events = std::mem::take(&mut start.events);
    finalization.submission.take();
    transaction.steering.active.retire();
    Ok(SettledReply { response, events, exchange: exchange_after_turn })
}

fn release_turn(
    session: &mut Session,
    foreground: &mut ForegroundTurn,
    reply: SettledReply,
) -> Result<ForegroundAction> {
    let old = std::mem::replace(foreground, ForegroundTurn::Transitioning);
    let ForegroundTurn::Active {
        phase: TurnPhase::Finalizing,
        mut transaction,
        mut start,
    } = old else {
        unreachable!("turn was finalizing when its exchange settled")
    };
    let SettledReply { response, mut events, exchange } = reply;
    transaction._check_lease.bind_lifecycle(None)?;
    transaction.update_sink = None;
    start.sink = None;
    match exchange {
        ExchangeAfterTurn::Waiting => session.exchange_runtime = transaction.context.runtime.take(),
        ExchangeAfterTurn::Closed => {
            transaction.context.runtime.take();
            let patch = session.publish_exchange(transaction.context.exchange.shared_mut())?;
            events.extend(patch.document_event()?);
        }
        ExchangeAfterTurn::Released => {}
    }
    drop(start);
    *foreground = ForegroundTurn::Done(ForegroundResult { response, event: events });
    Ok(ForegroundAction::Finish)
}

fn close_exchange(
    session: &mut Session,
    finalization: &mut ForegroundFinalization,
    exchange: &mut ActiveExchange,
    pending: Option<&PendingExecutionPhase>,
    events: &mut Vec<SessionEvent>,
) -> Result<()> {
    let outcome = if matches!(finalization.collection, Some(ForegroundCollection::Cancel(_))) {
        ExchangeOutcome::Cancelled
    } else {
        finalization.closing_outcome.context("missing admitted close outcome")?
    };
    let phase = match pending {
        Some(pending) => verify_execution_phase(session, pending, exchange.record(), outcome, events)?,
        None => None,
    };
    save_closed_exchange(
        session,
        exchange,
        finalization.closing_checkpoint.take(),
        outcome,
        phase.as_ref().map(|(phase, _)| phase),
        events,
    )?;
    if let Some((phase, _)) = phase
        && outcome == ExchangeOutcome::Complete
        && session.tasks.current()?.is_none()
        && let Some(now_ms) = exchange.record().completed_at_ms()
    {
        append_execution_report(exchange, phase, now_ms);
    }
    events.push(session.event(
        forge_protocol::contract::SessionEventName::ExchangeComplete,
        ExchangeStatus { id: &exchange.record().id, state: exchange.record().state() },
    )?);
    events.extend(unknown_outcome_warning(exchange.record())?);
    if let Some(Ok(CommandReply::Prompt(receipt))) = finalization.reply.as_mut() {
        receipt.exchange.state = exchange.record().state();
        receipt.session = session.live_session_view()?;
    }
    Ok(())
}

fn verify_execution_phase(
    session: &mut Session,
    pending: &PendingExecutionPhase,
    exchange: &Exchange,
    outcome: ExchangeOutcome,
    events: &mut Vec<SessionEvent>,
) -> Result<Option<VerifiedPhase>> {
    if outcome != ExchangeOutcome::Complete
        || !crate::session::tasks::latest_turn_completed_normally(exchange)
        || exchange.requires_explicit_continuation()
    {
        session.store.reject_terminal_request(
            &session.info.id, pending.request_id(), "exchange did not complete normally",
        )?;
        return Ok(None);
    }
    let refusal = match session.validate_phase_report(pending, exchange) {
        Ok(verified) => return Ok(Some(verified)),
        Err(error) => error.to_string(),
    };
    session.tasks.phase_refusal_record(
        &mut session.store, pending.permit(), &exchange.id, session.clock.now_ms(), &refusal,
    )?;
    session.store.reject_terminal_request(&session.info.id, pending.request_id(), &refusal)?;
    events.push(session.event(
        forge_protocol::contract::SessionEventName::ProviderEvent,
        PlanVerificationNotice { kind: "error", code: "plan_completion_refused", text: &refusal },
    )?);
    Ok(None)
}

fn save_closed_exchange(
    session: &mut Session,
    exchange: &mut ActiveExchange,
    checkpoint: Option<checkpoint_settlement::FinalCheckpointResult>,
    outcome: ExchangeOutcome,
    phase: Option<&PreparedPhaseClose>,
    events: &mut Vec<SessionEvent>,
) -> Result<()> {
    if let Some(checkpoint) = checkpoint {
        let committed = session.commit_final_checkpoint_as(
            exchange.record_mut(), checkpoint, outcome, Some(&mut *events), phase,
        )?;
        if let Some(reason) = committed.unavailable_reason() {
            exchange.set_finalization_error(reason);
        }
    }
    if !exchange.record().is_finished() {
        session.close_foreground_without_checkpoint(exchange.record_mut(), outcome, events, phase)?;
    }
    Ok(())
}

fn append_execution_report(exchange: &mut ActiveExchange, phase: PreparedPhaseClose, now_ms: i64) {
    let row = phase.report_row(exchange.record(), now_ms);
    let report = phase.report;
    if !exchange.record().has_content_node(report.id()) {
        exchange.record_mut().append_content_node(report);
    }
    if let Some((_, event)) = crate::session::timeline::execution_event(&phase.execution.id, row) {
        exchange.record_mut().append_plan_event(Arc::new(event));
    }
}

fn unknown_outcome_warning(exchange: &Exchange) -> Result<Option<SessionEvent>> {
    let message = if exchange.state() == ExchangeState::Unknown {
        "The provider finished the turn without a confirmed outcome."
    } else if exchange
        .tools()
        .any(|(_, tool)| tool.state() == forge_exchange::turn::ToolState::Unknown)
    {
        "The provider finished one or more tools without confirmed outcomes."
    } else {
        return Ok(None);
    };
    let diagnostic = updates::DiagnosticView {
        kind: forge_provider_api::ProviderErrorKind::Unknown,
        message: forge_provider_api::SanitizedMessage::new(message)
            .expect("static diagnostic is nonempty"),
        severity: updates::DiagnosticSeverity::Warning,
        scope: forge_provider_api::EventScope::Binding {
            thread_id: forge_provider_api::ThreadId::from(
                crate::session::provider::ThreadIdentity::root(&exchange.session_id),
            ),
        },
        native_scope: forge_provider_api::WarningScope::Provider,
    };
    Ok(Some(updates::encode_session_event(
        &exchange.session_id,
        &updates::SessionUpdate::Diagnostic { diagnostic },
    )?))
}
