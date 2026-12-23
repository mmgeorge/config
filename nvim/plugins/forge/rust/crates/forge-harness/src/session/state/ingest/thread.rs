use crate::error::Result;
use crate::session::RunningTurn;
use crate::session::provider::{EventScope, NativeBindingStatus, ScopeOwner};
use crate::session::state::{HarnessBroker, OwnedForegroundTransaction, SessionUpdate};
use forge_exchange::metrics::context::{ContextChange, ContextObservation};
use forge_provider_api::{BindingId, ThreadId};

/// Apply a thread reading once, independently of whether a turn can claim it.
pub(in crate::session::state) fn apply_context_report(
    broker: &mut HarnessBroker,
    binding: &BindingId,
    scope: &EventScope,
    foreground: Option<&mut OwnedForegroundTransaction>,
    thread: &ThreadId,
    report: &forge_provider_api::context::ContextUsage,
) -> Result<(Option<SessionUpdate>, Option<ContextChange>)> {
    if broker
        .provider
        .binding_source_status(binding, &scope.owner(), Some(thread))?
        == NativeBindingStatus::RetiredKnown
    {
        return Ok((None, None));
    }
    let usage = crate::session::ContextUsage::from_report(report);
    broker.record_context_usage(usage.clone())?;
    let Some(usage) = usage else {
        return Ok((None, None));
    };
    let change = foreground
        .filter(|active| {
            !report.estimated
                && active.interaction.record().collection.is_none()
                && active.scope.owner() == scope.owner()
                && scope
                    .invocation()
                    .is_none_or(|owner| owner == &active.scope)
        })
        .and_then(|active| active.interaction.running_turn(&active.scope, thread))
        .and_then(|turn| {
            turn.observe_context(
                &mut broker.context_growth,
                ContextObservation::Measured(usage.used),
            )
        });
    Ok((Some(SessionUpdate::ContextUsage { usage }), change))
}

/// Apply the selected accounting change only after the resident write succeeds.
pub(in crate::session::state) fn accepted_compaction(
    record: &mut crate::session::Exchange,
    tracker: &mut forge_exchange::metrics::context::ContextGrowth,
    compaction: &crate::session::provider::Compaction,
    target: crate::session::state::compaction::CompactionTarget,
) -> Option<ContextChange> {
    use crate::session::state::compaction::CompactionTarget;
    match target {
        CompactionTarget::Running(address) => {
            RunningTurn::current(record, &address.scope, &address.thread_id)?.observe_context(
                tracker,
                ContextObservation::Compacted {
                    pre: compaction.result.pre_compaction_tokens,
                },
            )
        }
        CompactionTarget::BetweenTurns => {
            tracker.invalidate();
            None
        }
        CompactionTarget::OtherOwner => None,
    }
}
