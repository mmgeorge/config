use std::sync::{Arc, Mutex};

use crate::error::Result;
use crate::history::HistoryStore;
use crate::session::checks::CheckSupervisor;
use crate::session::questions::{QuestionRequirement, QuestionSnapshot};
use crate::session::phase::SessionPhase;
use crate::session::tasks::{Task, TaskStatus, WorkflowSnapshot};
use crate::session::{
    PlanQuestionSource, Exchange, ExchangeState, PlanRecord, SessionTimeline,
};

use super::{SnapshotSource, current_exchange};

/// Phase and facts needed to resolve status while an exchange is between turns.
pub(super) struct ExchangeStatus {
    phase: SessionPhase,
    waiting_with_checks: Option<(String, SessionPhase)>,
    unfinished: bool,
    running: bool,
}

impl ExchangeStatus {
    /// Read status from a borrowed live record or the persisted record for the selected exchange.
    pub(super) fn read<'a>(
        timeline: &Mutex<SessionTimeline>,
        store: &HistoryStore,
        plan: Option<&PlanRecord>,
        exchanges: &[Exchange],
        client_root: Option<&'a str>,
        source: SnapshotSource<'_>,
    ) -> Result<(Self, Option<&'a str>)> {
        if let Some(id) = client_root {
            // Borrow the live record without keeping a reference across provider updates.
            let timeline = SessionTimeline::lock(timeline)?;
            if let Some(exchange) = current_exchange(&timeline, id) {
                return Ok((Self::sample(plan, Some(exchange), Some(exchange)), Some(id)));
            }
        }
        let saved_client_exchange = match client_root {
            Some(id) => store.load_exchange_metadata(id)?,
            None => None,
        };
        let client_exchange_id = saved_client_exchange.as_ref().and(client_root);
        let retained = retained_exchange(exchanges).or(saved_client_exchange.as_ref());
        let opening = match source {
            SnapshotSource::Opening(exchange) => Some(exchange),
            _ => None,
        };
        let live = matches!(source, SnapshotSource::Live);
        let timeline = if live || (opening.is_none() && retained.is_some()) {
            Some(SessionTimeline::lock(timeline)?)
        } else {
            None
        };

        // Queued exchanges can be newer than the one running a provider turn.
        let current = opening.or_else(|| {
            timeline
                .as_ref()
                .filter(|_| live)
                .and_then(|timeline| timeline.unfinished_exchange())
                .map(Arc::as_ref)
        });
        // Use the live clock only when its record still has the same state.
        let phase_exchange = current.or_else(|| {
            retained.map(|retained| {
                timeline
                    .as_ref()
                    .and_then(|timeline| timeline.live_exchange(&retained.id))
                    .map(Arc::as_ref)
                    .filter(|live| live.state() == retained.state())
                    .unwrap_or(retained)
            })
        });
        Ok((
            Self::sample(plan, phase_exchange, current.or(retained)),
            client_exchange_id,
        ))
    }

    /// Apply task, check, compaction and question state after releasing the timeline lock.
    pub(super) fn phase(
        self,
        checks: &CheckSupervisor,
        task: Option<&Task>,
        compaction_started_at_ms: Option<i64>,
        plan: Option<&PlanRecord>,
        questions: &QuestionSnapshot,
    ) -> Result<SessionPhase> {
        let mut phase = self.phase;
        if let Some((exchange_id, working)) = self.waiting_with_checks
            && checks.has_pending_checks(&exchange_id)?
        {
            phase = working;
        }
        if task.is_some_and(|task| task.status() == TaskStatus::Paused) {
            phase = phase.paused();
        }
        if let Some(WorkflowSnapshot::Implement { execution }) = task.map(|task| &task.workflow) {
            phase.apply_execution(&execution.record);
        }
        if let Some(started_at_ms) = compaction_started_at_ms {
            phase = SessionPhase::Compacting {
                started_at_ms,
                turn_waiting: self.unfinished,
            };
        }
        if questions.required_pending()
            && !matches!(phase, SessionPhase::Paused { .. })
            && !self.running
        {
            phase = SessionPhase::AwaitingInput {
                source: PlanQuestionSource::Interaction,
                plan_id: plan.map(|plan| plan.id.clone()),
                exchange_id: questions
                    .questions
                    .iter()
                    .find(|question| {
                        question.pending() && question.requirement == QuestionRequirement::Required
                    })
                    .map(|question| question.exchange_id.clone()),
            };
        }
        Ok(phase)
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
            .map(|exchange| {
                (
                    exchange.id.clone(),
                    SessionPhase::working_between_turns(Some(exchange)),
                )
            });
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
        .find_map(|state| exchanges.iter().rev().find(|exchange| exchange.state() == state))
        .or_else(|| exchanges.last())
}
