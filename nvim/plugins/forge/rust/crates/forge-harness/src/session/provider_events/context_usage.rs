use {
  crate::{
    error::Result,
    session::{
      ActiveExchange, Session, SessionTimeline, SessionUpdate,
      provider::{EventScope, NativeBindingStatus, ThreadScope},
    },
  },
  forge_exchange::metrics::context::ContextSample,
  forge_provider_api::{BindingId, ThreadId},
  std::sync::Mutex,
};

/// Apply a thread reading once, independently of whether a turn can claim it.
pub(in crate::session) fn apply_context_report(
  live: &mut Session,
  binding: &BindingId,
  scope: &EventScope,
  active_exchange: Option<(&mut ActiveExchange, &crate::session::provider::InvocationScope)>,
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
  let Some(usage) = usage
  else {
    return Ok((None, None));
  };
  let used = usage.used;
  let update = Some(SessionUpdate::ContextUsage { usage });
  let Some((active, invocation)) = active_exchange.filter(|(active, expected)| {
    !report.estimated
      && active.record().collection.is_none()
      && expected.thread_id() == scope.thread_id()
      && scope
        .invocation()
        .is_none_or(|invocation| invocation == *expected)
  })
  else {
    return Ok((update, None));
  };

  let mut timeline = SessionTimeline::lock(live.view.get::<Mutex<SessionTimeline>>())?;
  let before = active.record().context_endpoints();
  let changed = active.update(&mut timeline, |exchange| {
    Ok(exchange.record_context_sample(
      invocation,
      thread,
      &mut live.context_growth,
      ContextSample::Measured(used),
    ))
  })?;
  if !changed {
    return Ok((update, None));
  }
  let exchange = active.record();
  let change = crate::session::ExchangeChange::Usage {
    totals_changed: before != exchange.context_endpoints(),
  };
  let patch = timeline.update(exchange, change, None)?;
  drop(timeline);
  let patch = match patch {
    Some(patch) => patch,
    None => {
      crate::session::exchange::timeline_updates::update_shared_exchange(live, active.shared_mut())?
    },
  };
  Ok((update, Some(patch)))
}
