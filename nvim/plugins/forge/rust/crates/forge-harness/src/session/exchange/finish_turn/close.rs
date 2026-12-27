//! Close the acknowledged turn's exchange, or leave it open for its next turn.

use super::*;
use crate::session::{
    checks::CheckReservation, plan_execution::PendingExecutionPhase, tasks::PreparedPhaseClose,
};

type VerifiedPhase = (PreparedPhaseClose, CheckReservation);

#[derive(Serialize)]
struct PlanVerificationNotice<'a> {
    kind: &'static str,
    code: &'static str,
    text: &'a str,
}

/// Release the turn's tools and save the exchange if nothing keeps it open.
pub(super) fn end_turn(session: &mut Session, finishing: &mut Finishing<'_>, next: NextStep) -> Result<ExchangeAction> {
    let closes = finishing.active.record().state() == ExchangeState::Finalizing;
    if closes {
        close_exchange(session, finishing)?;
    }
    finishing.running.tools.finish()?;
    crate::error::ensure!(
        finishing.running.turn.settlement().is_empty()?,
        "provider acknowledgment is still pending"
    );
    crate::session::exchange::start::approval_timeout::discard_answered_timeout_feedback(session, finishing.active.record())?;
    let response = reply::turn_reply(session, finishing);
    let Finishing {
        active,
        running,
        input,
        ..
    } = finishing;
    running.turn.steering.close();
    if active.record().awaiting_input()
        || matches!(next, NextStep::Wait)
        || (running.turn.pausing() && active.record().is_waiting())
    {
        crate::session::exchange::open_exchange::wait_for_next_turn(session, active)?;
    } else if closes {
        let patch = crate::session::exchange::timeline_updates::update_shared_exchange(session, active.shared_mut())?;
        input.events.extend(patch.into_update());
    }
    Ok(ExchangeAction::Finish(Box::new(ExchangeResult {
        response,
        events: std::mem::take(&mut input.events),
    })))
}

fn close_exchange(session: &mut Session, finishing: &mut Finishing<'_>) -> Result<()> {
    let outcome = if finishing.running.turn.cancelling() {
        ExchangeOutcome::Cancelled
    } else {
        finishing
            .active
            .record()
            .finalization_outcome()
            .context("closing exchange has no outcome")?
    };
    let Finishing {
        active,
        running,
        input,
        finished,
        ..
    } = finishing;
    let events = &mut input.events;
    let phase = match running.plan.pending_phase.as_deref() {
        Some(pending) => {
            verify_execution_phase(session, pending, active.record(), outcome, events)?
        }
        None => None,
    };
    let checkpoint = finished.closing_checkpoint.take();
    events.extend(crate::session::checkpoint_settlement::save_close(session,
        active.record_mut(),
        outcome,
        checkpoint.map(Ok),
        phase.as_ref().map(|(phase, _)| phase),
    )?);
    if let Some((phase, _)) = phase
        && outcome == ExchangeOutcome::Complete
        && session.tasks.current()?.is_none()
        && let Some(now_ms) = active.record().completed_at_ms()
    {
        append_execution_report(active, phase, now_ms);
    }
    events.push(session.state_changed()?);
    events.extend(unknown_outcome_warning(active.record())?);
    Ok(())
}

fn verify_execution_phase(
    session: &mut Session,
    pending: &PendingExecutionPhase,
    exchange: &Exchange,
    outcome: ExchangeOutcome,
    events: &mut Vec<EditorUpdate>,
) -> Result<Option<VerifiedPhase>> {
    if outcome != ExchangeOutcome::Complete
        || !crate::session::tasks::latest_turn_completed_normally(exchange)
        || exchange.requires_user_input()
    {
        return Ok(None);
    }
    let refusal = match crate::session::plan_execution::validate_phase_report(session, pending, exchange) {
        Ok(verified) => return Ok(Some(verified)),
        Err(error) => error.to_string(),
    };
    session
        .tasks
        .phase_refusal_record(pending.permit(), &exchange.id, &refusal)?;
    events.push(session.event(
        forge_protocol::contract::SessionEventName::ProviderEvent,
        PlanVerificationNotice {
            kind: "error",
            code: "plan_completion_refused",
            text: &refusal,
        },
    )?);
    Ok(None)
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

fn unknown_outcome_warning(exchange: &Exchange) -> Result<Option<EditorUpdate>> {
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
    };
    let update = updates::SessionUpdate::Diagnostic { diagnostic };
    Ok(Some(update.editor_update(&exchange.session_id)?))
}
