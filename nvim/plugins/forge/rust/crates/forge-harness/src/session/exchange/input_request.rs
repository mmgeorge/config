//! Follow one input from its opening through its provider turn to its result.

use super::*;
use crate::session::input::InputKind;
use finish_turn::FinishedTurn;
use super::end_input::{EndingInput, EndStep};
use start::{ExchangeDraft, Opening, PlanningContext, QuestionDiscussion};

/// One admitted input, from opening its exchange until its caller gets an answer.
pub(crate) struct InputRequest {
    pub(in crate::session) stage: InputStage,
    pub(super) input: Input,
    pub(super) reason: Option<end_input::InputEnd>,
    /// Operation waiting for earlier events, an answer, or a terminal to finish.
    pub(super) deferred: Option<Box<ExchangeStep>>,
}

pub(crate) enum InputStage {
    Opening(Box<ExchangeDraft>),
    /// The provider turn runs until `finished` holds its result. Then the exchange closes,
    /// waits or sends another prompt.
    Turn {
        running: Box<RunningTurn>,
        finished: Option<Box<FinishedTurn>>,
    },
}

/// What the input asked for and the session state to restore when it ends.
pub(crate) struct Input {
    pub(super) kind: InputKind,
    sink: updates::SessionUpdateSink,
    pub(super) events: Vec<EditorUpdate>,
    pub(super) question_discussion: Option<QuestionDiscussion>,
    pub(super) planning: Option<PlanningContext>,
}

/// Track whether Stop can still prevent the provider from receiving the input.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SendStage {
    /// The input is still marked `Prepared` and can be stopped before sending.
    Unsent,
    /// The provider may have received the input, but has not confirmed the turn started.
    InFlight,
    /// The send ended without confirmation. Retire the provider and fail the turn.
    Lost,
    /// The provider started this turn or no send remains.
    Settled,
}

impl Input {
    pub(in crate::session) fn new(kind: InputKind, sink: updates::SessionUpdateSink) -> Self {
        Self {
            kind,
            sink,
            events: Vec::new(),
            question_discussion: None,
            planning: None,
        }
    }
}

impl InputRequest {
    pub(in crate::session) fn new(input: Input, draft: ExchangeDraft) -> Self {
        Self {
            stage: InputStage::Opening(Box::new(draft)),
            input,
            reason: None,
            deferred: None,
        }
    }

    pub(super) fn opening(&mut self) -> Result<Opening<'_>> {
        let InputStage::Opening(draft) = &mut self.stage else {
            crate::error::bail!("the input already started its turn");
        };
        Ok(Opening {
            input: &mut self.input,
            draft,
        })
    }

    pub(crate) fn running(&self) -> Option<&RunningTurn> {
        match &self.stage {
            InputStage::Turn { running, .. } => Some(running),
            InputStage::Opening(_) => None,
        }
    }

    pub(crate) fn running_mut(&mut self) -> Option<&mut RunningTurn> {
        match &mut self.stage {
            InputStage::Turn { running, .. } => Some(running),
            InputStage::Opening(_) => None,
        }
    }

    pub(super) fn finished(&self) -> Option<&FinishedTurn> {
        match &self.stage {
            InputStage::Turn { finished, .. } => finished.as_deref(),
            InputStage::Opening(_) => None,
        }
    }

    /// Refuse the turn's tool calls.
    pub(crate) fn reject_callbacks(&mut self) {
        if let Some(running) = self.running_mut() {
            running.tools.reject_callbacks();
        }
    }

    pub(crate) fn prepared_submission(&self) -> Option<&Arc<provider::submission::Submission>> {
        match &self.stage {
            InputStage::Opening(draft) => draft
                .prepared_prompt
                .as_ref()
                .map(|prompt| &prompt.submission),
            InputStage::Turn { .. } => None,
        }
    }

    pub(super) fn stop(&self) -> Option<&turn::RequestedStop> {
        match &self.stage {
            InputStage::Opening(draft) => draft.stop.as_ref(),
            InputStage::Turn { running, .. } => running.turn.stop(),
        }
    }

    pub(crate) fn stop_requested(&self) -> bool {
        self.stop().is_some()
    }

    /// Check whether Stop or a failure has ended the input.
    pub(in crate::session) fn ended(&self) -> bool {
        self.stop_requested() || self.reason.is_some()
    }

    /// Select the thread and its current invocation together when interrupting a turn.
    pub(in crate::session) fn interrupt_target(
        &self,
    ) -> Option<turn_interrupt::InterruptTarget<'_>> {
        let turn = &self.running()?.turn;
        Some(turn_interrupt::InterruptTarget {
            thread: turn.thread(),
            scope: turn.invocation_scope(),
        })
    }

    pub(crate) fn invocation_scope(
        &self,
    ) -> Result<Option<provider::InvocationScope>, ProviderError> {
        self.running()
            .map(|running| running.turn.invocation_scope())
            .transpose()
    }

    pub(crate) fn accepts_steering(&self) -> bool {
        self.running()
            .is_some_and(|running| running.turn.is_active())
    }

    /// Start only after the session has applied pending Stop and configuration commands.
    pub(crate) fn send_prompt(&mut self) {
        if let Some(running) = self.running_mut() {
            running.turn.send();
        }
    }

    pub(in crate::session) fn update_sink(&self) -> updates::SessionUpdateSink {
        self.input.sink.clone()
    }

    /// Restore the opening prompt only if the provider has not started sending it.
    pub(crate) fn stop_unsent_prompt(
        &self,
        can_restore: bool,
        timeline: &Arc<std::sync::Mutex<SessionTimeline>>,
    ) -> Result<Option<(String, forge_provider_api::SubmissionId)>> {
        let submission = match &self.stage {
            InputStage::Opening(draft) => self
                .prepared_submission()
                .or(draft.input_submission.as_ref()),
            InputStage::Turn { running, .. }
                if can_restore || self.send_stage(timeline) == SendStage::Unsent =>
            {
                running.turn.prompt().submission.as_ref()
            }
            InputStage::Turn { .. } => None,
        };
        let Some(submission) = submission else {
            return Ok(None);
        };
        let record = submission.record()?;
        if !record.belongs_to_queue() || record.task_receipt.is_some() {
            return Ok(None);
        }
        let Some(input_id) = &record.input_message_id else {
            return Ok(None);
        };
        let retirement = submission.retire_attempt(
            Some(&record.attempt_id),
            Some(provider::submission::RetiredFor::Stop),
        )?;
        Ok(
            (retirement == provider::submission::SubmissionRetirement::Cancelled)
                .then(|| (input_id.clone(), submission.receipt_id().clone())),
        )
    }

    /// Distinguish an unsent prompt from one the provider could already be processing.
    pub(crate) fn send_stage(
        &self,
        timeline: &Arc<std::sync::Mutex<SessionTimeline>>,
    ) -> SendStage {
        let Some(running) = self.running() else {
            return SendStage::Unsent;
        };
        let prompt = running.turn.prompt();
        match prompt.send_tracker.subscribe().current() {
            Ok(None) => match prompt
                .submission
                .as_ref()
                .map(|submission| submission.record())
            {
                Some(Ok(record))
                    if matches!(
                        record.send_state,
                        provider::submission::SubmissionStatus::Prepared
                    ) =>
                {
                    SendStage::Unsent
                }
                _ => SendStage::InFlight,
            },
            // A confirmed send can precede the start event for this specific invocation.
            Ok(Some(_))
                if self.finished().is_none()
                    && self.invocation_scope().ok().flatten().is_none_or(|scope| {
                        SessionTimeline::lock(timeline).ok().is_none_or(|timeline| {
                            timeline
                                .exchange(scope.exchange_id.as_str())
                                .is_none_or(|exchange| !exchange.has_invocation(&scope))
                        })
                    }) =>
            {
                SendStage::InFlight
            }
            Ok(Some(_)) => SendStage::Settled,
            Err(_) => SendStage::Lost,
        }
    }

    /// Determine whether Stop must still collect a late native checkpoint.
    pub(crate) fn needs_checkpoint(
        &self,
        exchange: Option<&Exchange>,
        timeline: &Arc<std::sync::Mutex<SessionTimeline>>,
    ) -> bool {
        if self.send_stage(timeline) == SendStage::Unsent {
            return false;
        }
        let Some(scope) = self.invocation_scope().ok().flatten() else {
            return true;
        };
        !exchange.is_some_and(|exchange| {
            exchange.turn.iter().any(|turn| {
                turn.provider().scope == scope
                    && turn
                        .completed()
                        .is_some_and(|completed| completed.result().checkpoint_id().is_some())
            })
        })
    }

    pub(crate) fn send_confirmation(
        &self,
    ) -> Option<(
        provider::InvocationScope,
        provider::SendConfirmationReceiver,
    )> {
        let turn = &self.running()?.turn;
        Some((turn.scope().clone(), turn.prompt().send_tracker.subscribe()))
    }

    /// Wait for one event without holding the session lock.
    pub(in crate::session) async fn next(&mut self) -> Result<ExchangeEvent> {
        match self.running_mut() {
            Some(running) => running.next().await,
            None => std::future::pending().await,
        }
    }

    /// Record each failed write while preserving the original cause and the remaining cleanup.
    pub(super) fn record_publication_error(&mut self, step: &EndStep, error: crate::HarnessError) -> Result<()> {
        let during = match step {
            EndStep::EarlierPublished(_) => "publish opening events",
            EndStep::ReportPublished => "send editor updates after failure",
            _ => return Err(error),
        };
        self.reason.as_mut().context("input end reason missing")?.secondary.push(error.context(during));
        Ok(())
    }

    pub(super) fn ending(&mut self) -> Result<EndingInput<'_>> {
        let (draft, running) = match &mut self.stage {
            InputStage::Opening(draft) => (Some(&mut **draft), None),
            InputStage::Turn { running, .. } => (None, Some(&mut **running)),
        };
        Ok(EndingInput {
            reason: self.reason.as_mut().context("input end reason missing")?,
            input: &mut self.input,
            draft,
            running,
        })
    }
}
