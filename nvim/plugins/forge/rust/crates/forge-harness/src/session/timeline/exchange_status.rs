use {
  super::snapshot::current_exchange,
  crate::{
    error::Result,
    history::HistoryStore,
    session::{
      Exchange, ExchangeState, PlanRecord, timeline::SharedTimeline,
      phase::SessionPhase, questions::QuestionRecord,
    },
    task::{Task, TaskStatus},
  },
  std::sync::Arc,
};

/// Phase and facts needed to resolve status while an exchange is between turns.
pub(in crate::session) struct ExchangeStatus {
  phase: SessionPhase,
  waiting_with_checks: Option<(String, SessionPhase)>,
  unfinished: bool,
  running: bool,
}

impl ExchangeStatus {
  /// Read the newest unfinished exchange in the live timeline.
  pub(in crate::session) fn live(
    timeline: &SharedTimeline,
    plan: Option<&PlanRecord>,
  ) -> Result<Self> {
    timeline.read(|timeline| Self::of(plan, timeline.unfinished_exchange().map(Arc::as_ref)))
  }

  /// Read the status root from the live timeline, or from its saved record.
  pub(in crate::session) fn root(
    timeline: &SharedTimeline,
    store: &HistoryStore,
    plan: Option<&PlanRecord>,
    root: Option<&str>,
  ) -> Result<Self> {
    let Some(id) = root
    else {
      return Ok(Self::of(plan, None));
    };
    // Release the lock before reading history so provider updates can continue.
    if let Some(status) = timeline.read(|timeline| {
      current_exchange(timeline, id).map(|exchange| Self::of(plan, Some(exchange)))
    })? {
      return Ok(status);
    }
    let saved = store.load_exchange_metadata(id)?;
    Self::retained(timeline, plan, saved.as_slice())
  }

  /// Prefer a captured exchange that is running, then finalizing, then the
  /// newest one.
  pub(in crate::session) fn retained(
    timeline: &SharedTimeline,
    plan: Option<&PlanRecord>,
    exchanges: &[Exchange],
  ) -> Result<Self> {
    let Some(captured) = retained_exchange(exchanges)
    else {
      return Ok(Self::of(plan, None));
    };
    timeline.read(|timeline| {
      // Use the live clock only when its record still has the same state.
      let clocked = timeline
        .live_exchange(&captured.id)
        .map(Arc::as_ref)
        .filter(|live| live.state() == captured.state())
        .unwrap_or(captured);
      Self::sample(plan, Some(clocked), Some(captured))
    })
  }

  /// Read the exchange as supplied.
  pub(in crate::session) fn of(plan: Option<&PlanRecord>, exchange: Option<&Exchange>) -> Self {
    Self::sample(plan, exchange, exchange)
  }

  /// Identify the exchange whose pending checks can keep it working.
  pub(in crate::session) fn waiting_exchange(&self) -> Option<&str> {
    self.waiting_with_checks.as_ref().map(|(id, _)| id.as_str())
  }

  /// Apply task, check, compaction and question state.
  pub(in crate::session) fn phase(
    self,
    checks_pending: bool,
    task: Option<&Task>,
    compaction_started_at_ms: Option<i64>,
    plan: Option<&PlanRecord>,
    required: Option<&QuestionRecord>,
  ) -> SessionPhase {
    let mut phase = self.phase;
    if checks_pending
      && let Some((_, working)) = self.waiting_with_checks
    {
      phase = working;
    }
    if task.is_some_and(|task| task.status() == TaskStatus::Paused) {
      phase = phase.paused();
    }
    if let Some(started_at_ms) = compaction_started_at_ms {
      phase = SessionPhase::Compacting {
        started_at_ms,
        turn_waiting: self.unfinished,
      };
    }
    if let Some(question) = required
      && !matches!(phase, SessionPhase::Paused { .. })
      && !self.running
    {
      phase = SessionPhase::AwaitingInput {
        plan_id: plan.map(|plan| plan.id.clone()),
        exchange_id: Some(question.exchange_id.clone()),
      };
    }
    phase
  }

  fn sample(
    plan: Option<&PlanRecord>,
    phase_exchange: Option<&Exchange>,
    record: Option<&Exchange>,
  ) -> Self {
    let phase = SessionPhase::resolve(plan, phase_exchange);
    let waiting_with_checks = record
      .filter(|exchange| {
        matches!(phase, SessionPhase::Idle | SessionPhase::Paused { .. })
          && exchange.is_waiting()
          && !exchange.cancellation_requested
      })
      .map(|exchange| (exchange.id.clone(), SessionPhase::working_between_turns(Some(exchange))));
    Self {
      phase,
      waiting_with_checks,
      unfinished: record.is_some_and(|exchange| !exchange.is_finished()),
      running: record.is_some_and(|exchange| exchange.state() == ExchangeState::Running),
    }
  }
}

fn retained_exchange(exchanges: &[Exchange]) -> Option<&Exchange> {
  [ExchangeState::Running, ExchangeState::Finalizing]
    .into_iter()
    .find_map(|state| {
      exchanges
        .iter()
        .rev()
        .find(|exchange| exchange.state() == state)
    })
    .or_else(|| exchanges.last())
}
