//! Route expired approval replies back to the active task or next chat turn.

use crate::error::Result;
use crate::session::{
    Exchange, ExchangeAdmission, ExchangeOpening, ExchangeState, Session, TurnTarget,
    provider::{PromptMode, ProviderInput, ThreadIdentity},
    tasks::{TaskStatus, TaskTurnId, latest_turn_completed_normally},
    timeline::SessionTimeline,
    updates::{PendingUpdates, SessionUpdate, SessionUpdateSink},
};

use super::{StartStep, TurnStart};
use super::super::ForegroundTurn;

impl Session {
    /// Drop approval-timeout feedback that a normally completed exchange already answered.
    ///
    /// The provider receives an expiry as the tool's rejection inside the running turn. When
    /// that turn then completes normally, the model has already answered it, and a continuation
    /// would start a second exchange that repeats the answer. The exchange's own transcript keeps
    /// the timed-out request beside its tool row.
    pub(crate) fn discard_answered_timeout_feedback(
        &self,
        exchange: &Exchange,
    ) -> Result<()> {
        if exchange.state() != ExchangeState::Complete
            || !latest_turn_completed_normally(exchange)
        {
            return Ok(());
        }
        self.observer.approvals.discard_settled_timeout_feedback(
            &ThreadIdentity::root(&self.info.id),
            exchange,
        )
    }

    /// Stage approval-timeout feedback without borrowing session state across provider work.
    pub(crate) fn begin_timeout_turn(
        &mut self,
        sink: SessionUpdateSink,
    ) -> Result<(Option<ForegroundTurn>, PendingUpdates)> {
        let root_thread = ThreadIdentity::root(&self.info.id);
        let feedback = self.observer.approvals.take_timeout_feedback(&root_thread)?;
        let foreground = if let Some(feedback) = feedback {
            // Normal settlement discards this feedback. When a different turn starts first,
            // that turn takes it, so automatic dispatch uses the latest executed exchange.
            let (display, completed_turn) = {
                let timeline = SessionTimeline::lock(&self.observer.timeline)?;
                let exchange = timeline.latest_executed_root_exchange();
                (
                    feedback.display(exchange)?,
                    exchange
                        .filter(|exchange| {
                            exchange.is_finished() && feedback.belongs_to_exchange(exchange)
                        })
                        .map(|exchange| TaskTurnId {
                            exchange_ordinal: exchange.ordinal,
                            turn_ordinal: exchange.turn.len(),
                        }),
                )
            };
            let feedback = feedback.feedback();
            if let Some(task) = self.tasks.current()? {
                if let Some(source) = completed_turn
                    && matches!(
                        task.status(),
                        TaskStatus::Running
                            | TaskStatus::Waiting
                    )
                {
                    self.tasks.continuation_timeout_record(
                        &mut self.store,
                        &task.permit(),
                        &source,
                        feedback,
                        display,
                        self.clock.now_ms(),
                    )?;
                }
                None
            } else {
                let mut start = TurnStart::begin(
                    self,
                    feedback.clone(),
                    Default::default(),
                    sink,
                )?;
                let mut opening = ExchangeAdmission::chat(display.clone());
                opening.opening =
                    ExchangeOpening::task_continuation("An approval timed out");
                let interaction = self.stage_turn(
                    &display,
                    PromptMode::Chat,
                    TurnTarget::Open(&opening),
                    ProviderInput::kind(forge_provider_api::forge::TurnKind::PermissionTimeout {
                        feedback,
                    }),
                    None,
                )?;
                start.staged_turn = Some(interaction);
                start.phase = StartStep::Prepared;
                Some(ForegroundTurn::Starting(start))
            }
        } else {
            None
        };
        self.refresh_input_schedule()?;
        let patch = self.reconcile_timeline()?;
        let pending_updates =
            self.pending_updates(vec![SessionUpdate::DocumentChanged(patch)])?;
        Ok((foreground, pending_updates))
    }
}
