//! Open or continue an exchange with the input accepted by its provider turn.

use super::*;
use crate::session::provider::{
    ThreadIdentity,
    submission::{SubmissionRecord, SubmissionStatus},
};
use forge_provider_api::{QuestionReply, SubmissionId, forge::TurnKind};

impl Session {
    /// Record the new or resumed exchange before sending the next turn.
    pub(in crate::session) fn admit_exchange(
        &mut self,
        text: &str,
        mode: PromptMode,
        target: TurnTarget<'_>,
        input: &ProviderInput,
        submission: &crate::session::provider::submission::Submission,
    ) -> Result<(Arc<Exchange>, Vec<SessionUpdate>)> {
        let mut updates = Vec::new();
        let opening = match target {
            TurnTarget::Open(admission) => Some(admission),
            _ => None,
        };
        let (mut exchange, previous) = match target {
            TurnTarget::Open(admission) => {
                let exchange = self.open_exchange(
                    admission, text, input, mode, submission.record()?.as_ref(), &mut updates,
                )?;
                (Arc::new(exchange), None)
            }
            _ => self.resume_exchange(target, input, mode, submission)?,
        };
        let patch = match (opening, previous) {
            (Some(admission), _) if mode == PromptMode::Chat
                && admission.check_scope_id.is_none() && admission.plan_event_id.is_none() =>
            {
                let status = self.exchange_status(Some(&exchange))?;
                SessionTimeline::lock(&self.view.timeline)?.admit_root_exchange(
                    Arc::clone(&exchange), &status,
                    self.view.status_thoughts.load(Ordering::Relaxed),
                )?
            }
            (None, Some(previous)) => {
                let restarted = input.turn().restarted_steering_ids().map(str::to_owned).collect();
                Some(self.apply_turn_input(&previous, &mut exchange, restarted)?)
            }
            _ => None,
        };
        let patch = match patch {
            Some(patch) => patch,
            None => self.update_shared_exchange(&mut exchange)?,
        };
        updates.push(SessionUpdate::DocumentChanged(patch));
        if mode == PromptMode::Plan || opening.is_some_and(|value| value.plan_event_id.is_some()) {
            updates.push(SessionUpdate::DocumentChanged(self.reconcile_timeline()?));
        }
        let snapshot = self.snapshot_and_cache_metadata(crate::session::view::SnapshotSource::Opening(&exchange))?;
        updates.push(SessionUpdate::SessionChanged { snapshot: Box::new(snapshot) });
        Ok((exchange, updates))
    }

    fn open_exchange(
        &mut self,
        admission: &ExchangeAdmission,
        text: &str,
        input: &ProviderInput,
        mode: PromptMode,
        receipt: &crate::session::provider::submission::SubmissionRecord,
        updates: &mut Vec<SessionUpdate>,
    ) -> Result<Exchange> {
        let opening = match &admission.opening {
            crate::session::ExchangeOpening::User { .. } => {
                let content = self.view.questions.input_content(input.turn(), text)?;
                crate::session::ExchangeOpening::User { content }
            }
            opening => opening.clone(),
        };
        let mut exchange = self.new_exchange(&admission.prompt, opening, self.clock.now_ms(), updates)?;
        exchange.input_message_id.clone_from(&receipt.input_message_id);
        let access = self.prompt_access(self.info.access.clone());
        exchange.opening_access_label = Some(access.abbreviation().to_owned());
        if self.check_setup {
            exchange.check_setup = Some(crate::session::checks::CheckSetupState::Discovery);
        } else if mode == PromptMode::Chat {
            exchange.check_setup = self.continued_check_setup()?;
        }
        exchange.check_scope_id.clone_from(&admission.check_scope_id);
        let prompt = match exchange.input_message_id.as_deref() {
            Some(id) if receipt.belongs_to_queue() => self.prompt_id(id)?,
            _ => None,
        };
        self.store.save_allocated_exchange_opening(
            &mut exchange, prompt, admission.plan_event_id.as_deref(),
        )?;
        exchange.metrics.live_edits = Some(Default::default());
        Ok(exchange)
    }

    fn resume_exchange(
        &mut self,
        target: TurnTarget<'_>,
        input: &ProviderInput,
        mode: PromptMode,
        submission: &crate::session::provider::submission::Submission,
    ) -> Result<(Arc<Exchange>, Option<Arc<Exchange>>)> {
        let receipt = submission.record()?;
        let now_ms = self.clock.now_ms();
        let answer = match target {
            TurnTarget::Answer(question) => Some(question),
            _ => None,
        };
        let selected = !matches!(target, TurnTarget::Current);
        let delivers_result = matches!(
            input.turn().kind(),
            forge_provider_api::forge::TurnKind::CheckResult { .. }
                | forge_provider_api::forge::TurnKind::ChildResults
        );
        let mut exchange = match target {
            TurnTarget::Open(_) => unreachable!("new exchanges use open_exchange"),
            TurnTarget::Clarification(exchange) => exchange,
            TurnTarget::Resume(id) if delivers_result => self.waiting_exchange()?
                .filter(|exchange| exchange.id == id.as_str())
                .context("result delivery lost its exchange")?,
            _ => self.current_exchange()?
                .filter(|exchange| match target {
                    TurnTarget::Resume(id) => exchange.id == id.as_str(),
                    TurnTarget::Answer(question) => exchange.id == question.exchange_id,
                    _ => true,
                })
                .context("follow-up has no exchange")?,
        };
        let discussion = selected && matches!(
            input.turn().kind(),
            forge_provider_api::forge::TurnKind::PendingQuestions {
                scope: forge_provider_api::forge::PendingScope::Chat,
                ..
            }
        );
        // Keep the previous record until the receipt commits. Changed questions need a full
        // refresh that also brings in answers from the question store.
        let previous = (!discussion && answer.is_none()).then(|| Arc::clone(&exchange));
        let record = Arc::make_mut(&mut exchange);
        if discussion && let Some(questions) = self.view.questions.interaction(&record.id) {
            record.set_elicitation(Some(questions));
        }
        let clarifying = discussion && record.elicitation()
            .is_some_and(|question| question.clarification_active);
        let steering = selected && !delivers_result && !clarifying
            && receipt.belongs_to_queue() && receipt.input_message_id.is_some();
        if delivers_result || steering {
            crate::error::ensure!(
                selected && record.session_id == self.info.id && record.is_waiting()
                    && record.disposition() == crate::session::HistoryDisposition::Current,
                "result delivery or steering requires its original waiting exchange"
            );
            if steering {
                crate::error::ensure!(
                    self.exchange_awaiting_checks()?.is_some_and(|id| id.as_str() == record.id),
                    "steering lost its exchange waiting for check results"
                );
            }
        }
        if let Some(answer) = answer {
            record.continue_required_question(answer, now_ms)?;
        } else {
            crate::error::ensure!(
                mode == PromptMode::Chat || (selected && record.is_waiting()) || clarifying,
                "retained exchange admission has no recorded resume"
            );
            record.resume(now_ms)?;
            if !delivers_result && !steering && let Some(id) = &receipt.input_message_id {
                record.input_message_id = Some(id.clone());
            }
        }
        record.approval_mode = Some(self.info.approval_mode);
        for id in input.turn().restarted_steering_ids() {
            record.bind_restarted_steering(id, submission.receipt_id().clone())?;
        }
        self.validate_and_save_resume(record, answer, clarifying, submission.receipt_id(), &receipt)?;
        Ok((exchange, previous))
    }

    fn validate_and_save_resume(
        &mut self,
        exchange: &Exchange,
        answer: Option<&forge_exchange::question::QuestionRecord>,
        clarifying: bool,
        receipt: &SubmissionId,
        submission: &SubmissionRecord,
    ) -> Result<()> {
        use forge_exchange::{ExchangeState, HistoryDisposition};

        if clarifying && answer.is_none() {
            crate::error::ensure!(
                exchange.elicitation().is_some_and(|question| question.clarification_active),
                "clarification has no active question set"
            );
        } else if answer.is_none() {
            crate::error::ensure!(
                exchange.state() == ExchangeState::Running && exchange.elicitation().is_none(),
                "addressed resume requires an open exchange without elicitation"
            );
            if let Some(failure) = self.store.history_write_failure(&exchange.session_id) {
                return Err(failure.into());
            }
        }
        crate::error::ensure!(
            exchange.state() == ExchangeState::Running
                && exchange.disposition() == HistoryDisposition::Current
                && !exchange.cancellation_requested,
            "resume lost its live exchange owner"
        );
        if let Some(answer) = answer {
            self.store.check_required_answer_resume(
                &exchange.session_id,
                &exchange.id,
                answer,
                prepared_question_reply(exchange, receipt, submission)?,
            )?;
        }
        self.store.update_exchange_cache(exchange)
    }

    /// Get the saved authored prompt of the exact live input being admitted.
    pub(in crate::session) fn prompt_id(
        &self,
        input_id: &str,
    ) -> Result<Option<crate::history::PromptId>> {
        Ok(self
            .view
            .input
            .snapshot()?
            .messages
            .iter()
            .find(|message| message.id.as_str() == input_id)
            .and_then(crate::session::input::InputMessage::prompt_id))
    }
    /// Append accepted input in place when the transcript still shows the original exchange.
    fn apply_turn_input(
        &self,
        previous: &Arc<Exchange>,
        exchange: &mut Arc<Exchange>,
        restarted: Vec<String>,
    ) -> Result<TimelineChange> {
        let status = self.exchange_status(Some(exchange))?;
        let patch = SessionTimeline::lock(&self.view.timeline)?
            .append_turn_input(previous, exchange, restarted, &status)?;
        match patch {
            Some(patch) => Ok(patch),
            None => self.update_shared_exchange(exchange),
        }
    }

    /// Build the replacement from input retained by the current exchange owner.
    pub(crate) fn restarted_turn_input(
        &mut self,
        exchange: &Exchange,
        reason: String,
        selected: Option<&[crate::session::command::InputId]>,
    ) -> Result<ProviderInput> {
        let last_turn = exchange.turn.last().map(|turn| &turn.provider().scope);
        let retained = self
            .exchange
            .as_ref()
            .and_then(|active| active.last_turn_input.as_ref())
            .filter(|(scope, _)| {
                scope.exchange_id.as_str() == exchange.id
                    && last_turn.is_none_or(|last| last == scope)
            });
        let mut input = if let Some((_, input)) = retained {
            input.clone()
        } else if last_turn.is_some() {
            crate::error::bail!("the exchange no longer has the selected turn's input");
        } else {
            let input = ProviderInput::from_user_text(format!(
                "{reason}\n\nOriginal request: {}",
                exchange.prompt
            ));
            return self.with_restart_steering(exchange, input, selected);
        };
        input.push_notice(forge_provider_api::forge::Notice::TurnRestarted {
            reason,
        });
        self.with_restart_steering(exchange, input, selected)
    }

    /// Carry outstanding steers in the next model request without readmitting user messages.
    pub(in crate::session) fn with_restart_steering(
        &self,
        exchange: &Exchange,
        mut input: ProviderInput,
        selected: Option<&[crate::session::command::InputId]>,
    ) -> Result<ProviderInput> {
        let mut steering = Vec::new();
        let mut attachments = Vec::new();
        let mut rows: Vec<_> = exchange.input_nodes().collect();
        // Strip the attachments of previously carried steers before selecting the
        // current set. Equal files in the base input still belong to that input.
        let mut previous = Vec::new();
        for id in input.turn().restarted_steering_ids() {
            let row = exchange.input_node(id)
                .context("missing previous steering row")?;
            previous.extend_from_slice(row.restart_attachments());
        }
        attachments.extend_from_slice(
            input
                .attachments()
                .strip_suffix(previous.as_slice())
                .context("previous steering attachments changed")?,
        );
        if let Some(ids) = selected {
            rows.retain(|row| ids.iter().any(|id| id.as_str() == row.id));
            rows.sort_by_key(|row| ids.iter().position(|id| id.as_str() == row.id));
        }
        for prompt in rows {
            if (prompt.submission_id.is_none() && prompt.adopted_attachments.is_none())
                || prompt.consumption.is_consumed()
                || !matches!(
                    &prompt.intent,
                    crate::session::InputIntent::User {
                        content: crate::session::input::UserInputContent::UserText { .. }
                    }
                )
            {
                continue;
            }
            attachments.extend_from_slice(prompt.restart_attachments());
            steering.push((prompt.id.clone(), prompt.text.clone()));
        }
        input.set_restarted_steering(steering);
        Ok(input.with_attachments(attachments))
    }

    /// Apply queued provider events before checking whether the selected inputs can restart.
    pub(crate) fn pending_restart_steering(
        &mut self,
        scope: &crate::session::provider::InvocationScope,
        exchange: &Exchange,
        queue: &crate::session::input::SessionInputQueue,
        inputs: &[crate::session::command::InputId],
    ) -> Result<(bool, Vec<SessionEvent>)> {
        let events = self.drain_session_events()?;
        let snapshot = queue.snapshot()?;
        let pending = exchange.state() == ExchangeState::Running
            && exchange.turn.last().is_some_and(|turn| {
                &turn.provider().scope == scope
                    && turn.state() == forge_exchange::turn::TurnState::Running
            })
            && crate::session::input::pending_for_restart(scope, exchange, &snapshot, inputs);
        Ok((pending, events))
    }

    /// Move the selected inputs to the interrupted exchange before updating the editor.
    pub(crate) fn adopt_restart_steering(
        &mut self,
        scope: &crate::session::provider::InvocationScope,
        queue: &crate::session::input::SessionInputQueue,
        operation: &crate::session::command::CommandId,
        inputs: &[crate::session::command::InputId],
    ) -> Result<Vec<SessionEvent>> {
        let mut events = self.drain_session_events()?;
        let previous = self.waiting_exchange()?.context("missing interrupted exchange")?;
        crate::error::ensure!(
            previous.id == scope.exchange_id.as_str()
                && previous.is_waiting()
                && previous.turn.last().is_some_and(|turn| &turn.provider().scope == scope),
            "the interrupted prompt no longer belongs to this exchange"
        );
        let mut exchange = Arc::clone(&previous);
        let update = queue.transfer_restart_steering(
            operation.as_str(), Arc::make_mut(&mut exchange), inputs,
        )?;
        if let Some(error) = &update.error {
            crate::error::bail!("{error}");
        }
        let patch = self.apply_turn_input(&previous, &mut exchange, Vec::new());
        if patch.is_err() {
            self.retain_exchange(&mut ActiveExchange::new(exchange))?;
        }
        let patch = patch?;
        events.push(self.event(
            forge_protocol::contract::SessionEventName::InputChanged,
            update,
        )?);
        events.extend(patch.document_event()?);
        Ok(events)
    }
}

fn prepared_question_reply<'a>(
    exchange: &Exchange,
    receipt: &SubmissionId,
    submission: &'a SubmissionRecord,
) -> Result<&'a QuestionReply> {
    crate::error::ensure!(
        receipt.as_str() == submission.id
            && submission.send_state == SubmissionStatus::Prepared
            && submission.request.thread()? == ThreadIdentity::root(&exchange.session_id)
            && exchange.turn.iter().all(|turn| turn.state() != forge_exchange::turn::TurnState::Running),
        "the follow-up changed or the preceding turn is still active"
    );
    match submission.request.input.turn().kind() {
        TurnKind::QuestionResponse { response } => Some(response),
        TurnKind::QuestionBatch { responses } => responses.first(),
        _ => None,
    }.context("the follow-up is missing its required answer")
}

impl Session {
    /// Close any superseded work and carry its usage into a new exchange.
    pub(in crate::session) fn new_exchange(
        &mut self,
        text: &str,
        opening: crate::session::ExchangeOpening,
        now_ms: i64,
        updates: &mut Vec<SessionUpdate>,
    ) -> Result<Exchange> {
        let current = self.current_exchange()?.filter(|exchange| exchange.state() == ExchangeState::Running);
        // Cancelled checks no longer block the next exchange.
        if let Some(previous) = &current {
            self.retire_superseded_check_results(previous)?;
        }
        crate::error::ensure!(
            self.exchange_awaiting_checks()?.is_none(),
            "the current exchange is waiting for check results"
        );
        let metrics = if let Some(previous) = current {
            let mut previous = Arc::unwrap_or_clone(previous);
            let metrics = crate::session::ExchangeMetrics::following(&previous.metrics);
            let outcome = previous.outcome_when_replaced();
            let removed = self.finish_or_remove_exchange(&mut previous, outcome, now_ms)?;
            let patch = if removed {
                self.hide_exchange(&previous)?
            } else {
                self.update_live_exchange(previous)?
            };
            updates.push(SessionUpdate::DocumentChanged(patch));
            metrics
        } else {
            self.following_usage
                .as_ref()
                .map_or_else(crate::session::ExchangeMetrics::default, |(_, baseline)| {
                    crate::session::ExchangeMetrics::from_usage_baseline(baseline.clone())
                })
        };
        Ok(Exchange {
            finalization_error: None,
            collection: None,
            cancellation_requested: false,
            stop_unrecorded_provider_work: false,
            check_scope_id: None,
            input_message_id: None,
            provider_retry: None,
            agent_id: self.info.primary_agent_id.clone(),
            id: String::new(),
            session_id: self.info.id.clone(),
            ordinal: 0,
            prompt: text.to_owned(),
            opening,
            opening_access_label: None,
            approval_mode: Some(self.info.approval_mode),
            phase: crate::session::ExchangePhase::Running,
            checkpoint_before: None,
            checkpoint_after: None,
            checkpoint_diff_text: None,
            provider_checkpoint_id: None,
            approval_resolution: Vec::new(),
            tool_timeout: Vec::new(),
            host_file_changes: Vec::new(),
            check_setup: None,
            turn: Vec::new(),
            turn_by_invocation: Default::default(),
            created_at_ms: now_ms,
            tool_counter: Default::default(),
            content_index: Default::default(),
            entry: Default::default(),
            node_list: Default::default(),
            metrics,
            comment: Vec::new(),
            closed_input_consumption: Vec::new(),

            question: crate::session::ExchangeQuestion::None,
            clock: crate::session::ExchangeClock::Running {
                elapsed_ms: 0,
                started_at_ms: now_ms,
            },
        })
    }
}
