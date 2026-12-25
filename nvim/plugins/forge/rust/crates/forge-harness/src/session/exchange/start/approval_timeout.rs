//! Route expired approval replies back to the active task or next chat turn.

use crate::error::Result;
use crate::session::{
    Exchange,
    ExchangeAdmission,
    ExchangeOpening,
    ExchangeState,
    Session,
    TurnTarget,
    provider::{PromptMode, ProviderInput, ThreadIdentity},
    tasks::latest_turn_completed_normally,
    timeline::SessionTimeline,
    PendingUpdates,
    updates::{SessionUpdate, SessionUpdateSink},
};
use crate::task::{TaskStatus, TaskTurnId};

use super::{StartStep, InputStart};
use super::super::InputRequest;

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
        self.view.approvals.discard_settled_timeout_feedback(
            &ThreadIdentity::root(&self.info.id),
            exchange,
        )
    }

    /// Stage approval-timeout feedback without borrowing session state across provider work.
    pub(crate) fn begin_timeout_turn(
        &mut self,
        sink: SessionUpdateSink,
    ) -> Result<(Option<InputRequest>, PendingUpdates)> {
        let root_thread = ThreadIdentity::root(&self.info.id);
        let feedback = self.view.approvals.take_timeout_feedback(&root_thread)?;
        let input_request = if let Some(feedback) = feedback {
            // Normal settlement discards this feedback. When a different turn starts first,
            // that turn takes it, so automatic dispatch uses the latest executed exchange.
            let (display, completed_turn) = {
                let timeline = SessionTimeline::lock(&self.view.timeline)?;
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
                    self.tasks.add_timeout_to_follow_up(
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
                let mut start = InputStart::begin(
                    self,
                    feedback.clone(),
                    Default::default(),
                    sink,
                )?;
                let mut opening = ExchangeAdmission::chat(display.clone());
                opening.opening =
                    ExchangeOpening::task_follow_up("An approval timed out");
                let interaction = self.stage_turn(
                    &display,
                    PromptMode::Chat,
                    TurnTarget::Open(&opening),
                    ProviderInput::kind(forge_provider_api::forge::TurnKind::PermissionTimeout {
                        feedback,
                    }),
                    None,
                )?;
                start.prepared_prompt = Some(interaction);
                start.phase = StartStep::Prepared;
                Some(InputRequest::new(start))
            }
        } else {
            None
        };
        self.refresh_input_schedule()?;
        let patch = self.reconcile_timeline()?;
        let pending_updates =
            self.pending_updates(vec![SessionUpdate::DocumentChanged(patch)])?;
        Ok((input_request, pending_updates))
    }
}
