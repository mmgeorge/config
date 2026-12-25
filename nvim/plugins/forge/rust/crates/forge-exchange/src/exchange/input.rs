//! Place accepted input in source order and track when the provider consumes it.

use crate::{
    Exchange, ExchangeInput, ExchangeNode, ExchangeOpening, ExchangeState, InputConsumption,
    InputIntent, MessageChange, QuestionInput,
    error::Result,
    input::{InputAttachment, InputRoute},
    source_sequence::{SourceHandle, SourcePosition},
};
use forge_plan::{PlanElicitation, PlanQuestionResponse};
use forge_protocol::ResolutionSource;
use forge_provider_api::{InvocationScope, SubmissionId};

/// What one recorded turn message is, as far as the transcript is concerned.
#[derive(Debug, PartialEq, Eq)]
pub(crate) enum NativeInput {
    /// A message the model produced.
    NotInput,
    /// The echo of a Forge submission, whose own input node stands for it.
    Submission(forge_provider_api::SubmissionId),
    /// Input Harness wrote, which the transcript never shows.
    HarnessAuthored,
    /// Input from outside Forge, such as another client of the same thread, which keeps a row.
    Foreign,
    /// Native input whose text the provider has not reported yet.
    Unread,
}

#[derive(Debug)]
pub(crate) struct AdmissionInputUndo {
    position: SourcePosition,
    rank: usize,
    consumption: InputConsumption,
    restarted_submission: Option<forge_provider_api::SubmissionId>,
    access_label: Option<String>,
}

impl AdmissionInputUndo {
    /// Restore an input moved or confirmed by a rejected native echo.
    pub(crate) fn restore(self, record: &mut Exchange) {
        record.restore_admission_input(
            self.position,
            self.rank,
            self.consumption,
            self.restarted_submission,
            self.access_label,
        );
    }
}

/// Where input came from, which determines when the model can consume it.
#[derive(Clone, Copy, Debug)]
enum InputOrigin<'turn> {
    User,
    /// An answered or clarified question can remain attached to a completed exchange.
    QuestionFeedback,
    /// The provider acknowledged receipt under this invocation.
    Steering(&'turn InvocationScope),
    /// The provider accepted the input as the prompt of this invocation.
    TurnPrompt(&'turn InvocationScope),
    /// The provider accepted the fallback prompt before its history row was saved.
    RecoveredPrompt(&'turn InvocationScope),
}

/// A validated input and its placement in the exchange's current source order.
pub struct PreparedInput(PreparedInputRecord);

impl PreparedInput {
    /// Retain the same attachments used by the acknowledged native steer.
    pub fn retain_steering_attachments(
        &mut self,
        route: InputRoute,
        attachments: &[InputAttachment],
    ) {
        if matches!(route, InputRoute::Steering)
            && let PreparedInputRecord::New { prompt, .. } = &mut self.0
        {
            prompt.steering_attachments = attachments.to_vec();
        }
    }

    /// Keep the native message timestamp when a late receipt takes its place.
    pub fn display_at_ms(&self, exchange: &Exchange, now_ms: i64) -> i64 {
        if let PreparedInputRecord::New {
            placement: InputPlacement { anchor: Some(handle), before: None }, ..
        } = &self.0
            && let Some(message) = exchange.message_for_node(&exchange.node_list[*handle])
        {
            return message.opened_at_ms();
        }
        now_ms
    }

    /// Borrow the input to persist.
    pub fn prompt<'input>(&'input self, exchange: &'input Exchange) -> &'input ExchangeInput {
        match &self.0 {
            PreparedInputRecord::New { prompt, .. } => prompt,
            PreparedInputRecord::Existing(handle) => exchange.input_at(*handle),
        }
    }

    /// Find where to place input, or keep its first recorded position on a repeat.
    #[allow(clippy::too_many_arguments)]
    fn new(
        exchange: &Exchange,
        origin: InputOrigin<'_>,
        id: Option<String>,
        submission_id: Option<SubmissionId>,
        intent: InputIntent,
        text: String,
        question: Option<QuestionInput>,
        now_ms: i64,
    ) -> Result<Self> {
        let state = exchange.state();
        let accepts_input = match origin {
            InputOrigin::User => state == ExchangeState::Running,
            InputOrigin::QuestionFeedback => matches!(
                state,
                ExchangeState::Running | ExchangeState::Complete | ExchangeState::Interrupted
            ),
            InputOrigin::Steering(_) | InputOrigin::TurnPrompt(_) => matches!(
                state,
                ExchangeState::Running | ExchangeState::Finalizing
            ),
            InputOrigin::RecoveredPrompt(_) => true,
        };
        let by_id = id.as_deref().and_then(|id| exchange.input_handle(id));
        let by_submission = submission_id
            .as_ref()
            .and_then(|submission| {
                exchange.content_index
                    .input_by_submission
                    .get(submission)?
                    .first()
            })
            .map(|position| position.handle);
        if let Some(position) = by_id
            .into_iter()
            .chain(by_submission)
            .min_by_key(|&handle| exchange.node_list.rank(handle))
        {
            return Ok(Self(PreparedInputRecord::Existing(position)));
        }
        crate::error::ensure!(
            accepts_input,
            "input append rejected: exchange={}, state={:?}, origin={origin:?}, input_id={id:?}, question={}",
            exchange.id,
            state,
            question.is_some()
        );
        // Only steering with a submission ID can report consumption. Other input is part of the
        // exchange as soon as Harness records it.
        let steering = match (origin, &submission_id) {
            (InputOrigin::Steering(invocation), Some(submission))
                if matches!(intent, InputIntent::User { .. }) =>
            {
                Some((invocation, submission))
            }
            _ => None,
        };
        let prompt_invocation = match origin {
            InputOrigin::TurnPrompt(invocation) | InputOrigin::RecoveredPrompt(invocation) => {
                Some(invocation)
            }
            InputOrigin::User | InputOrigin::QuestionFeedback | InputOrigin::Steering(_) => {
                None
            }
        };
        let anchor = steering
            .or(prompt_invocation.zip(submission_id.as_ref()))
            .and_then(|(invocation, submission)| {
                exchange
                    .content_index
                    .consumption_anchors
                    .get(submission)?
                    .get(invocation)?
                    .first()
                    .map(|position| position.handle)
            });
        let consumption = match steering {
            None => InputConsumption::Consumed,
            Some(_) if anchor.is_some() => InputConsumption::Consumed,
            Some((invocation, _)) if exchange.closed_input_consumption.contains(invocation) => {
                InputConsumption::Unconfirmed
            }
            Some((invocation, _)) => InputConsumption::AwaitingConsumption {
                invocation: invocation.clone(),
            },
        };
        let receiving_turn = steering
            .map(|(invocation, _)| invocation)
            .or(prompt_invocation)
            .and_then(|invocation| exchange.turn_by_invocation.get(invocation))
            .map(|&position| &exchange.turn[position]);
        let before = prompt_invocation
            .and(receiving_turn)
            .and_then(|turn| exchange.content_index.turn_nodes.get(turn.id())?.first())
            .map(|position| position.handle)
            .filter(|&first| {
                anchor.is_none_or(|anchor| {
                    exchange.node_list.rank(first) < exchange.node_list.rank(anchor)
                })
            });
        let prompt_ordinal = exchange.content_index.input_positions.len() + 1;
        let prompt = ExchangeInput {
            saved_steer_id: None,
            access_label: receiving_turn
                .and_then(crate::turn::Turn::access_label)
                .map(str::to_owned),
            adopted_attachments: None,
            steering_attachments: Vec::new(),
            question,
            intent,
            id: id.unwrap_or_else(|| format!("{}:input:{prompt_ordinal}", exchange.id)),
            text,
            created_at_ms: now_ms,
            submission_id,
            restarted_submission: None,
            consumption,
        };
        Ok(Self(PreparedInputRecord::New {
            prompt,
            placement: InputPlacement { anchor, before },
        }))
    }


}

impl Exchange {
    /// Append a user input at the current timeline tail.
    pub fn append_input(
        &mut self,
        intent: InputIntent,
        text: String,
        now_ms: i64,
    ) -> crate::error::Result<&ExchangeInput> {
        self.record_input(InputOrigin::User, None, None, intent, text, None, now_ms)
    }

    /// Prepare an unsent steer without inventing a provider receipt.
    pub fn prepare_unsent_steer(
        &self,
        message: &crate::input::InputMessage,
        attachments: Vec<crate::input::InputAttachment>,
        now_ms: i64,
    ) -> crate::error::Result<ExchangeInput> {
        crate::error::ensure!(
            self.is_waiting() && message.is_pending_steering(),
            "steering transfer lost its waiting exchange or pending input"
        );
        crate::error::ensure!(
            !self.has_content_node(message.id.as_str()),
            "steering identity already retained"
        );
        Ok(ExchangeInput {
            saved_steer_id: None,
            access_label: None,
            id: message.id.as_str().to_owned(),
            text: message.text.clone(),
            created_at_ms: now_ms,
            intent: InputIntent::user_text(message.text.clone()),
            question: None,
            adopted_attachments: Some(attachments),
            steering_attachments: Vec::new(),
            submission_id: None,
            restarted_submission: None,
            consumption: InputConsumption::Unconfirmed,
        })
    }

    /// Retain accepted native input while its original exchange is still settling.
    ///
    /// Acknowledgement proves only that the provider owns the input. Tracked steering therefore
    /// waits as [`InputConsumption::AwaitingConsumption`] until its native echo reports the
    /// position where the provider consumed it. An echo that arrived first left an ordering
    /// anchor, which this acknowledgement replaces with a consumed row at that position.
    #[cfg(any(test, feature = "test-fixtures"))]
    pub fn append_acknowledged_input(
        &mut self,
        invocation: &forge_provider_api::InvocationScope,
        id: Option<String>,
        submission_id: Option<forge_provider_api::SubmissionId>,
        intent: InputIntent,
        text: String,
        now_ms: i64,
    ) -> crate::error::Result<ExchangeInput> {
        self.record_input(
            InputOrigin::Steering(invocation),
            id,
            submission_id,
            intent,
            text,
            None,
            now_ms,
        )
        .cloned()
    }

    /// Restore a normalized steering row with its retained consumption state.
    pub fn restore_retained_steering(
        &mut self,
        saved_steer_id: i64,
        id: String,
        text: String,
        consumption: InputConsumption,
        now_ms: i64,
        access_label: Option<String>,
    ) {
        self.append_content_node(ExchangeNode::ExchangeInput {
            prompt: ExchangeInput {
                saved_steer_id: Some(saved_steer_id),
                access_label,
                intent: InputIntent::user_text(text.clone()),
                text,
                id,
                consumption,
                created_at_ms: now_ms,
                question: None,
                adopted_attachments: None,
                steering_attachments: Vec::new(),
                submission_id: None,
                restarted_submission: None,
            },
        });
    }

    /// Locate an accepted fallback prompt while recovering its original exchange.
    pub fn prepare_recovered_prompt(
        &self,
        invocation: &forge_provider_api::InvocationScope,
        id: String,
        submission: forge_provider_api::SubmissionId,
        text: String,
        now_ms: i64,
    ) -> crate::error::Result<PreparedInput> {
        PreparedInput::new(
            self,
            InputOrigin::RecoveredPrompt(invocation),
            Some(id),
            Some(submission),
            InputIntent::user_text(text.clone()),
            text,
            None,
            now_ms,
        )
    }

    /// Prepare a persisted steer carried as a prelude into this invocation.
    pub fn prepare_pending_steer(
        &self,
        invocation: &forge_provider_api::InvocationScope,
        id: String,
        input: &crate::input::ProviderInput,
        now_ms: i64,
    ) -> crate::error::Result<PreparedInput> {
        let text = input.text();
        PreparedInput::new(
            self,
            InputOrigin::RecoveredPrompt(invocation),
            Some(id),
            None,
            InputIntent::user_text(text.clone()),
            text,
            None,
            now_ms,
        )
    }

    /// Record accepted input that the provider received as the prompt of `invocation`.
    ///
    /// A steer the provider refused before dispatch is resent as the next invocation's prompt.
    /// The model reads that prompt when its turn starts. Mark it consumed on acceptance and
    /// place it before the turn's content, even when the acknowledgement follows streaming
    /// output. An earlier echo is consumed once at the same turn boundary.
    #[cfg(any(test, feature = "test-fixtures"))]
    pub fn append_fallback_prompt(
        &mut self,
        invocation: &forge_provider_api::InvocationScope,
        id: Option<String>,
        submission_id: Option<forge_provider_api::SubmissionId>,
        intent: InputIntent,
        text: String,
        now_ms: i64,
    ) -> crate::error::Result<ExchangeInput> {
        self.record_input(
            InputOrigin::TurnPrompt(invocation),
            id,
            submission_id,
            intent,
            text,
            None,
            now_ms,
        )
        .cloned()
    }

    /// Validate an accepted receipt and locate its source placement before persistence.
    ///
    /// Steering waits for its native echo. An accepted turn prompt is already consumed and
    /// belongs before output from the invocation it started.
    #[allow(clippy::too_many_arguments)]
    pub fn prepare_accepted_input(
        &self,
        invocation: &forge_provider_api::InvocationScope,
        id: String,
        submission: forge_provider_api::SubmissionId,
        intent: InputIntent,
        text: String,
        route: InputRoute,
        now_ms: i64,
    ) -> crate::error::Result<PreparedInput> {
        let origin = match route {
            InputRoute::Steering => InputOrigin::Steering(invocation),
            InputRoute::Turn => InputOrigin::TurnPrompt(invocation),
        };
        PreparedInput::new(
            self,
            origin,
            Some(id),
            Some(submission),
            intent,
            text,
            None,
            now_ms,
        )
    }

    /// Install a prepared input after persistence and borrow the retained record.
    pub fn apply_prepared_input(&mut self, input: PreparedInput) -> &ExchangeInput {
        let handle = match input.0 {
            PreparedInputRecord::New { prompt, placement } => placement.insert(self, prompt),
            PreparedInputRecord::Existing(handle) => handle,
        };
        self.input_at(handle)
    }

    /// Install accepted input and report whether it changes the transcript.
    pub fn apply_accepted_input(
        &mut self,
        input: PreparedInput,
        now_ms: i64,
    ) -> (&ExchangeInput, bool) {
        let (handle, visible) = match input.0 {
            PreparedInputRecord::Existing(handle) => (handle, false),
            PreparedInputRecord::New { prompt, placement } if prompt.is_check_result() => {
                placement.insert_check_result(self, prompt)
            }
            PreparedInputRecord::New { prompt, placement } => {
                let visible = !prompt.is_awaiting_consumption();
                (placement.insert(self, prompt), visible)
            }
        };
        // Provider acceptance ends the agent wait before the model consumes the input.
        self.metrics.block("agent_wait".into(), false, self.elapsed(now_ms));
        (self.input_at(handle), visible)
    }

    #[allow(clippy::too_many_arguments)]
    fn record_input(
        &mut self,
        origin: InputOrigin<'_>,
        id: Option<String>,
        submission_id: Option<forge_provider_api::SubmissionId>,
        intent: InputIntent,
        text: String,
        question: Option<QuestionInput>,
        now_ms: i64,
    ) -> crate::error::Result<&ExchangeInput> {
        let input =
            PreparedInput::new(self, origin, id, submission_id, intent, text, question, now_ms)?;
        Ok(self.apply_prepared_input(input))
    }

    /// Classify one recorded message of a turn as native input or as model output.
    ///
    /// A native echo with a Forge submission ID confirms input without creating another row.
    /// Input from Harness itself starts with a `<forge>` block or repeats a task prompt. The
    /// transcript keeps other native input once the provider reports its text.
    pub(crate) fn classify_native_input(&self, turn_index: usize, message_id: &str) -> NativeInput {
        let Some(message) = self.turn[turn_index]
            .message(message_id)
            .filter(|message| message.kind() == crate::turn::MessageKind::User)
        else {
            return NativeInput::NotInput;
        };
        if let Some(submission) = message.submission_id() {
            return NativeInput::Submission(submission.clone());
        }
        let text = message.text().trim();
        if text.is_empty() {
            return NativeInput::Unread;
        }
        let task_prompt = matches!(
            self.opening,
            ExchangeOpening::TaskStarted { .. }
                | ExchangeOpening::TaskFollowUp { .. }
        )
        .then(|| self.prompt.trim())
        .filter(|prompt| !prompt.is_empty());
        if forge_provider_api::forge::opens_with_block(text)
            || task_prompt.is_some_and(|prompt| text.contains(prompt))
        {
            NativeInput::HarnessAuthored
        } else {
            NativeInput::Foreign
        }
    }

    /// Identify a native user item retained only as a consumption anchor.
    ///
    /// A native echo of a Forge submission has no transcript row of its own: once acknowledged,
    /// the input's `ExchangeInput` replaces it, and until then it only reserves a position.
    pub fn consumption_anchor_submission(
        &self,
        node: &ExchangeNode,
    ) -> Option<(
        &forge_provider_api::InvocationScope,
        &forge_provider_api::SubmissionId,
    )> {
        let ExchangeNode::TurnContent {
            turn_id,
            item: crate::turn::TurnItem::Message { id },
            ..
        } = node
        else {
            return None;
        };
        let turn = self.turn_by_id(turn_id)?;
        let message = turn.message(id)?;
        if message.kind() != crate::turn::MessageKind::User {
            return None;
        }
        Some((&turn.provider().scope, message.submission_id()?))
    }

    /// Locate an existing input by its node ID.
    fn input_handle(&self, id: &str) -> Option<SourceHandle> {
        self.content_node_handle(id).filter(|&position| {
            matches!(self.node_list[position], ExchangeNode::ExchangeInput { .. })
        })
    }

    pub fn has_input_node(&self, id: &str) -> bool {
        self.input_node(id).is_some()
    }

    pub fn input_node(&self, id: &str) -> Option<&ExchangeInput> {
        self.input_handle(id)
            .map(|position| self.input_at(position))
    }

    fn input_at(&self, position: SourceHandle) -> &ExchangeInput {
        let ExchangeNode::ExchangeInput { prompt } = &self.node_list[position] else {
            unreachable!("input index must point to an input node");
        };
        prompt
    }

    /// Visit recorded inputs in transcript order.
    pub fn input_nodes(&self) -> impl DoubleEndedIterator<Item = &ExchangeInput> {
        self.content_index
            .input_positions
            .iter()
            .map(|position| self.input_at(position.handle))
    }

    pub fn pending_status_inputs(&self) -> impl Iterator<Item = &ExchangeInput> {
        self.input_nodes()
            .filter(|input| self.input_waits_in_status(input))
    }

    pub fn input_waits_in_status(&self, input: &ExchangeInput) -> bool {
        if self.is_finished()
            || matches!(&input.intent, InputIntent::User { content }
            if content.is_question_reply() || input.is_check_result())
        {
            return false;
        }
        // A steer carried into a committed replacement is that turn's prompt, so the transcript
        // shows it at once rather than after the replacement reports consumption.
        if input.restarted_submission.is_some() {
            return false;
        }
        // The old invocation can lose its ability to echo before a replacement starts.
        // Keep ordinary steers in status across that gap and reveal unconfirmed rows at close.
        input.is_awaiting_consumption()
            || (input.consumption == InputConsumption::Unconfirmed
                && matches!(
                    &input.intent,
                    InputIntent::User {
                        content: crate::input::UserInputContent::UserText { .. },
                    }
                ))
    }

    pub(crate) fn input_after(&self, position: usize) -> Option<&ExchangeInput> {
        use std::ops::Bound::{Excluded, Unbounded};
        let position = self.node_list.position(self.node_list.handle_at(position)?);
        self.content_index
            .input_positions
            .range((Excluded(&position), Unbounded))
            .next()
            .map(|position| self.input_at(position.handle))
    }

    pub fn awaiting_inputs(&self) -> impl Iterator<Item = &ExchangeInput> {
        self.content_index
            .awaiting_input
            .iter()
            .map(|position| self.input_at(position.handle))
    }

    pub fn restarted_steering_inputs(
        &self,
        submission: &forge_provider_api::SubmissionId,
    ) -> impl Iterator<Item = &ExchangeInput> {
        self.content_index
            .restarted_inputs
            .get(submission)
            .into_iter()
            .flatten()
            .map(|&position| self.input_at(position))
    }

    /// Confirm carried steers and label drafts first accepted by the replacement turn.
    pub fn confirm_restarted_steering(
        &mut self,
        submission: &forge_provider_api::SubmissionId,
        invocation: &forge_provider_api::InvocationScope,
    ) -> Vec<String> {
        let Some(positions) = self.content_index.restarted_inputs.remove(submission) else {
            return Vec::new();
        };
        let access_label = self
            .turn_by_invocation
            .get(invocation)
            .and_then(|&position| self.turn[position].access_label());
        positions
            .into_iter()
            .map(|position| {
                let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[position] else {
                    unreachable!("restart index must point to an input node");
                };
                prompt.consumption = InputConsumption::Consumed;
                prompt.restarted_submission = None;
                if prompt.submission_id.is_none() {
                    prompt.access_label = access_label.map(str::to_owned);
                }
                let id = prompt.id.clone();
                self.content_index
                    .awaiting_input
                    .remove(&self.node_list.position(position));
                id
            })
            .collect()
    }

    pub fn bind_restarted_steering(
        &mut self,
        id: &str,
        submission: forge_provider_api::SubmissionId,
    ) -> crate::error::Result<()> {
        let position = self.input_handle(id).ok_or_else(|| {
            crate::error::rejected!("restarted steer missing from originating exchange")
        })?;
        let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[position] else {
            unreachable!("position matched an input node");
        };
        crate::error::ensure!(
            !prompt.consumption.is_consumed(),
            "cannot restart consumed steering"
        );
        let restarted = &mut self.content_index.restarted_inputs;
        if let Some(previous) = prompt.restarted_submission.replace(submission.clone())
            && let std::collections::hash_map::Entry::Occupied(mut entry) =
                restarted.entry(previous)
        {
            entry.get_mut().remove(&position);
            if entry.get().is_empty() {
                entry.remove();
            }
        }
        restarted.entry(submission).or_default().insert(position);
        Ok(())
    }

    /// Apply a native consumption report for a tracked submission.
    ///
    /// An acknowledged input of the reporting invocation becomes consumed at the current tail,
    /// which is where the provider reported including it. A report that precedes acknowledgement
    /// retains `anchor` at the tail instead. A repeated report, a report for an input that
    /// already settled, and a report from another invocation change nothing.
    pub(crate) fn consume_input(
        &mut self,
        turn_index: usize,
        submission: &forge_provider_api::SubmissionId,
        anchor: ExchangeNode,
        edit: &mut MessageChange,
    ) -> Option<ExchangeInput> {
        let invocation = self.turn[turn_index].provider().scope.clone();
        edit.restarted
            .extend(self.confirm_restarted_steering(submission, &invocation));
        if let Some(position) = self
            .content_index
            .input_by_submission
            .get(submission)
            .and_then(|positions| positions.first())
            .map(|position| position.handle)
        {
            if !matches!(&self.input_at(position).consumption,
                InputConsumption::AwaitingConsumption { invocation: expected } if *expected == invocation)
            {
                return None;
            }
            edit.placed = true;
            edit.moved = Some(self.input_at(position).id.clone());
            let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[position] else {
                unreachable!("position matched an input node");
            };
            prompt.consumption = InputConsumption::Consumed;
            let consumed = prompt.clone();
            self.advance_consumed_input(position);
            return Some(consumed);
        }
        if self
            .content_index
            .consumption_anchors
            .contains_key(submission)
        {
            return None;
        }
        edit.placed = true;
        self.append_content_node(anchor);
        None
    }

    /// Settle every input still awaiting consumption as unconfirmed.
    ///
    /// The submission stays `Accepted` and cannot be replayed.
    pub fn settle_input_consumption(&mut self) -> bool {
        self.settle_inputs(|_, _| {})
    }

    pub(in crate::exchange) fn settle_inputs(
        &mut self,
        mut retain: impl FnMut(SourcePosition, InputConsumption),
    ) -> bool {
        let positions = std::mem::take(&mut self.content_index.awaiting_input);
        let changed = !positions.is_empty();
        for index in positions {
            let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[index.handle] else {
                unreachable!("waiting index must point to an input node");
            };
            retain(
                index,
                std::mem::replace(&mut prompt.consumption, InputConsumption::Unconfirmed),
            );
        }
        changed
    }

    /// Record that no provider of this exchange's invocations can report consumption anymore.
    ///
    /// Recovery calls this when it detaches execution, including while it retains `Finalizing`.
    /// Awaiting inputs settle as unconfirmed, and a later acknowledgement under one of these
    /// invocations settles at once instead of recreating a status row that nothing would clear.
    pub fn close_input_consumption(&mut self) -> bool {
        let mut changed = self.settle_input_consumption();
        for turn in &self.turn {
            let invocation = &turn.provider().scope;
            if !self.closed_input_consumption.contains(invocation) {
                self.closed_input_consumption.push(invocation.clone());
                changed = true;
            }
        }
        changed
    }

    /// Build the exchange with resolved answers and keep the current record available until saved.
    pub fn with_question_answers(&self, questions: PlanElicitation, now_ms: i64) -> Result<Self> {
        let mut exchange = self.clone();
        exchange.set_elicitation(None);
        exchange.set_awaiting_input(false);
        if exchange.check_setup.is_some()
            && questions.answer.iter().any(|answer| {
                answer.source == ResolutionSource::User
                    && !matches!(answer.response, PlanQuestionResponse::Skipped)
            })
        {
            exchange.check_setup = Some(crate::checks::CheckSetupState::Reviewed);
        }
        let feedback = questions.feedback();
        let set_id = questions.question_set.id;
        exchange.node_list.visit_mut(|node| {
            if let ExchangeNode::QuestionPresented { question, answer, .. } = node
                && question.id == set_id
            {
                *answer = Some(feedback.as_str().into());
            }
        });
        let input = QuestionInput {
            set_id,
            question_id: None,
            answer: questions.answer,
        };
        exchange.append_question_input(InputIntent::Answer, feedback, input, now_ms)?;
        Ok(exchange)
    }

    /// Admit question feedback with a durable target before the provider can produce a reply.
    pub fn append_question_input(
        &mut self,
        intent: InputIntent,
        text: String,
        question: QuestionInput,
        now_ms: i64,
    ) -> crate::error::Result<()> {
        crate::error::ensure!(
            matches!(intent, InputIntent::Clarification | InputIntent::Answer),
            "question feedback requires clarification or answer intent"
        );
        crate::error::ensure!(
            !question.set_id.is_empty()
                && (intent != InputIntent::Clarification || question.question_id.is_some()),
            "question clarification requires a durable question target"
        );
        self.record_input(
            InputOrigin::QuestionFeedback,
            None,
            None,
            intent,
            text,
            Some(question),
            now_ms,
        )?;
        Ok(())
    }

    pub(crate) fn stage_admission_inputs(
        &self,
        submission: &forge_provider_api::SubmissionId,
    ) -> Vec<AdmissionInputUndo> {
        let moved = self
            .content_index
            .input_by_submission
            .get(submission)
            .and_then(|positions| positions.first())
            .map(|position| position.handle)
            .into_iter();
        let restarted = self
            .content_index
            .restarted_inputs
            .get(submission)
            .into_iter()
            .flatten()
            .copied();
        moved
            .chain(restarted)
            .collect::<std::collections::BTreeSet<_>>()
            .into_iter()
            .map(|handle| {
                let input = self.input_at(handle);
                AdmissionInputUndo {
                    position: self.node_list.position(handle),
                    rank: self.node_list.rank(handle),
                    consumption: input.consumption.clone(),
                    restarted_submission: input.restarted_submission.clone(),
                    access_label: input.access_label.clone(),
                }
            })
            .collect()
    }
}

#[allow(
    clippy::large_enum_variant,
    reason = "new inputs move directly into source order"
)]
enum PreparedInputRecord {
    New {
        prompt: ExchangeInput,
        placement: InputPlacement,
    },
    Existing(SourceHandle),
}

struct InputPlacement {
    anchor: Option<SourceHandle>,
    before: Option<SourceHandle>,
}

impl InputPlacement {
    fn insert(&self, exchange: &mut Exchange, prompt: ExchangeInput) -> SourceHandle {
        exchange.place_admitted_input(
            ExchangeNode::ExchangeInput { prompt },
            self.anchor,
            self.before,
        )
    }

    // A hidden check result can release a previously blocked response.
    fn insert_check_result(
        &self,
        exchange: &mut Exchange,
        prompt: ExchangeInput,
    ) -> (SourceHandle, bool) {
        let node = ExchangeNode::ExchangeInput { prompt };
        let waiting: Vec<_> = exchange
            .check_result_dependents(&node)
            .into_iter()
            .filter(|node| {
                exchange
                    .message_for_node(node)
                    .is_some_and(|message| exchange.awaits_check_result(node, message))
            })
            .filter_map(|node| exchange.content_node_handle(node.id()))
            .collect();
        let handle = exchange.place_admitted_input(node, self.anchor, self.before);
        let changed = self.anchor.is_some()
            || exchange.check_result_changes_previous_boundary(&exchange.node_list[handle])
            || waiting.into_iter().any(|candidate| {
                let node = &exchange.node_list[candidate];
                let message = exchange.message_for_node(node).expect("check-dependent message");
                !exchange.awaits_check_result(node, message)
            });
        (handle, changed)
    }
}
