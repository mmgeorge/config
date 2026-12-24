use crate::error::Result;
use forge_exchange::RunningTurn;
use crate::session::provider::{EventScope, NativeBindingStatus, ThreadScope};
use crate::session::{TurnContext, Session, SessionTimeline, SessionUpdate};
use forge_exchange::metrics::context::ContextObservation;
use forge_provider_api::{BindingId, ThreadId};

/// Apply a thread reading once, independently of whether a turn can claim it.
pub(in crate::session) fn apply_context_report(
    live: &mut Session,
    binding: &BindingId,
    scope: &EventScope,
    foreground: Option<&mut TurnContext>,
    thread: &ThreadId,
    report: &forge_provider_api::context::ContextUsage,
) -> Result<(Option<SessionUpdate>, Option<crate::session::timeline::TimelineChange>)> {
    if live
        .provider_runtime
        .provider
        .binding_source_status(binding, &scope.thread(), Some(thread))?
        == NativeBindingStatus::RetiredKnown
    {
        return Ok((None, None));
    }
    let usage = crate::session::ContextUsage::from_report(report);
    live.record_context_usage(usage.clone())?;
    let Some(usage) = usage else {
        return Ok((None, None));
    };
    let used = usage.used;
    let notification = Some(SessionUpdate::ContextUsage { usage });
    let Some(active) = foreground.filter(|active| {
        !report.estimated
            && active.exchange.record().collection.is_none()
            && active.scope.thread_id() == scope.thread_id()
            && scope
                .invocation()
                .is_none_or(|invocation| invocation == &active.scope)
    }) else {
        return Ok((notification, None));
    };

    let mut timeline = SessionTimeline::lock(&live.observer.timeline)?;
    let before = active.exchange.record().context_endpoints();
    let changed = active.exchange.update(&mut timeline, |exchange| {
        let changed = RunningTurn::current(exchange, &active.scope, thread).is_some_and(|turn| {
            turn.observe_context(
                &mut live.context_growth,
                ContextObservation::Measured(used),
            )
        });
        Ok(changed)
    })?;
    if !changed {
        return Ok((notification, None));
    }
    let exchange = active.exchange.record();
    let change = crate::session::ExchangeChange::Usage {
        totals_changed: before != exchange.context_endpoints(),
    };
    let patch = timeline.update(exchange, change, None)?;
    drop(timeline);
    let patch = match patch {
        Some(patch) => patch,
        None => live.publish_exchange(active.exchange.shared_mut())?,
    };
    Ok((notification, Some(patch)))
}
