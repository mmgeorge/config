use super::*;
use crate::session::{
    ExchangeOutcome, checks::CheckReservation, plan_execution::PendingExecutionPhase,
    provider::threads::SettlementError, tasks::PreparedPhaseClose,
};

type VerifiedPhase = (PreparedPhaseClose, CheckReservation);

#[derive(Serialize)]
struct PlanVerificationNotice<'a> {
    kind: &'static str,
    code: &'static str,
    text: &'a str,
}

/// Close the exchange or keep it available for an answer or a pending check.
pub(super) fn turn_acknowledged(
    session: &mut Session,
    active: &mut ActiveExchange,
    stream: &mut ProviderStream,
    start: &mut InputStart,
    result: Result<(), SettlementError>,
) -> Result<ExchangeAction> {
    let finalization = stream.finalization.as_mut().context("finalization is missing")?;
    let native_outcome = match &result {
        Ok(()) => "succeeded",
        Err(SettlementError::Stale) => "stale",
        Err(SettlementError::Unavailable) => "unavailable",
        Err(SettlementError::Provider(_)) => "provider_failed",
    };
    tracing::debug!(native_outcome, "native settlement completed");
    let action = finalization.apply_acknowledgment(
        stream.engine.clone(),
        stream.scope.clone(),
        result,
    )?;
    if !finalization.is_complete() {
        return Ok(action);
    }
    let exchange = active;
    let should_close = exchange.record().state() == ExchangeState::Finalizing;
    if should_close {
        close_exchange(
            session,
            finalization,
            exchange,
            stream.pending_execution_phase.as_deref(),
            &mut start.events,
        )?;
    }
    stream.tool_admission.finish_call()?;
    crate::error::ensure!(
        stream.settlement.is_empty()?,
        "provider acknowledgment is still pending"
    );
    session.discard_answered_timeout_feedback(exchange.record())?;
    let response = finalization.reply.take().context("settled response is missing")?;
    stream.steering.active.retire();
    stream._check_lease.bind_lifecycle(None)?;
    stream.update_sink = None;
    start.sink = None;
    if exchange.record().awaiting_input()
        || finalization.waiting_for_checks
        || (finalization.collection == Some(StopReason::Pause) && exchange.record().is_waiting())
    {
        session.wait_for_next_turn(exchange)?;
    } else if should_close {
        let patch = session.update_shared_exchange(exchange.shared_mut())?;
        start.events.extend(patch.document_event()?);
    }
    Ok(ExchangeAction::Finish(Box::new(ExchangeResult {
        response,
        event: std::mem::take(&mut start.events),
    })))
}

fn close_exchange(
    session: &mut Session,
    finalization: &mut ExchangeFinish,
    exchange: &mut ActiveExchange,
    pending: Option<&PendingExecutionPhase>,
    events: &mut Vec<SessionEvent>,
) -> Result<()> {
    let outcome = if matches!(finalization.collection, Some(StopReason::Cancel(_))) {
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
        || exchange.requires_user_input()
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
            exchange.record_mut().finalization_error = Some(reason);
        }
    }
    if !exchange.record().is_finished() {
        session.close_without_checkpoint(exchange.record_mut(), outcome, events, phase)?;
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
    let update = updates::SessionUpdate::Diagnostic { diagnostic };
    Ok(Some(update.editor_event(&exchange.session_id)?))
}
