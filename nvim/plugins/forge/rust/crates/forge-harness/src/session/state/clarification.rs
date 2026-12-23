//! Stage only the planning or exchange question explicitly captured by user input.

use super::execution::admission::{ClarificationContext, StagedInteraction};
use super::*;
use crate::session::command::InputSubmissionTarget;
use crate::session::updates::TimelineOwner;

impl HarnessBroker {
    /// Retire the questions of a stopped exchange and say in the transcript which ones a task lost.
    ///
    /// A question's waiting tool cannot return an answer once its turn has stopped, by an
    /// interrupt or a host stop: the provider keeps no pending tool call across either. The task
    /// pauses, so the row names the question and how to continue, instead of leaving a paused plan
    /// with no question to answer and no word of what became of it.
    pub(crate) fn retire_stopped_questions(&mut self, exchange_id: Option<&str>) -> Result<()> {
        let lost = self.questions.cancel_chat(exchange_id)?;
        self.report_lost_questions(&lost).map(drop)
    }

    /// End the interrupted tool waits while keeping replies already committed by the user.
    pub(crate) fn interrupt_chat_questions(&mut self, exchange_id: &str) -> Result<()> {
        let lost = self.questions.cancel_chat(Some(exchange_id))?;
        self.report_lost_questions(&lost).map(drop)
    }

    /// Revoke the live question destinations before a task command collects the turn.
    ///
    /// A task command revokes delivery before it collects the turn, but whether its task
    /// survives is known only once the command commits; the caller passes the returned
    /// questions to [`Self::report_lost_questions`] then.
    pub(crate) fn revoke_question_delivery(
        &mut self,
    ) -> Result<Vec<crate::session::questions::QuestionRecord>> {
        // An uncommitted conversation cannot have dispatched a question-producing turn.
        if self.is_provisional() {
            return Ok(Vec::new());
        }
        let active = self.owner_current_exchange()?;
        self.questions
            .cancel_chat(active.as_ref().map(|exchange| exchange.id.as_str()))
    }

    /// Add a `Question lost` row for each retired question whose task can still resume.
    ///
    /// A question whose task is no longer current, because a control such as `/plan cancel`
    /// cleared or replaced it, ends with that task and gets no row: its advice to resume would
    /// name a task that no longer exists.
    pub(crate) fn report_lost_questions(
        &mut self,
        lost: &[crate::session::questions::QuestionRecord],
    ) -> Result<Vec<String>> {
        let current_task = self.task_controller.current()?;
        let resumable = |question: &&crate::session::questions::QuestionRecord| {
            current_task
                .as_ref()
                .is_some_and(|task| question.task_id.as_deref() == Some(task.id.as_str()))
        };
        let now_ms = self.clock.now_ms();

        let mut owner_by_exchange = std::collections::HashMap::<&str, TimelineOwner>::new();
        for question in lost.iter().filter(resumable) {
            let owner = {
                if let Some(owner) = owner_by_exchange.get(question.exchange_id.as_str()) {
                    owner.clone()
                } else {
                    let presentation = self.presentation.lock().map_err(|_| {
                        crate::HarnessError::Poisoned("session presentation lock poisoned")
                    })?;
                    let owner = presentation
                        .resident_exchange(&question.exchange_id)
                        .map(TimelineOwner::exchange)
                        .unwrap_or_else(|| TimelineOwner::Exchange {
                            session_id: self.session.id.clone(),
                            exchange_id: question.exchange_id.clone(),
                            node_count: 0,
                        });
                    owner_by_exchange.insert(question.exchange_id.as_str(), owner.clone());
                    owner
                }
            };
            self.store
                .save_session_event(&crate::session::updates::SessionEventRecord {
                    id: format!("{}:question-lost:{}", self.session.id, question.id.as_str()),
                    session_id: self.session.id.clone(),
                    owner,
                    created_at_ms: now_ms,
                    detail: crate::session::updates::SessionEventKind::TaskAdvancement {
                        message: lost_question_message(&question.content.header),
                    },
                })?;
        }
        Ok(owner_by_exchange.into_keys().map(str::to_owned).collect())
    }

    /// Revalidate selected question authority before preparing its clarification turn.
    pub(super) fn prepare_selected_clarification(
        &mut self,
        admission: &mut ForegroundAdmission,
    ) -> Result<Option<StagedInteraction>> {
        let crate::session::input::InputPurpose::Clarification { target } = &admission.purpose
        else {
            return Ok(None);
        };
        let target = target.clone();
        if !matches!(&target, InputSubmissionTarget::Interaction { .. }) {
            crate::error::ensure!(
                crate::session::input_target::is_current(
                    &self.data_root,
                    &self.session.id,
                    &target,
                    false,
                )?,
                "selected clarification question changed before dispatch"
            );
        }
        let discussion = self.prepare_question_discussion(admission)?;
        let text = admission.text.clone();
        let staged = match target {
            InputSubmissionTarget::Plan { .. } => {
                crate::error::bail!("plan question clarification requires a retained discussion");
            }
            InputSubmissionTarget::Interaction {
                id,
                set_id,
                revision,
                question_id,
            } => {
                let mut exchange = self
                    .owner_current_exchange()?
                    .filter(|exchange| exchange.id == id.as_str())
                    .context("selected question exchange lost its live owner")?;
                let mut questions = self
                    .questions
                    .interaction(id.as_str())
                    .context("selected exchange questions are missing")?;
                crate::error::ensure!(
                    questions.question_set.id == set_id.as_str()
                        && questions.revision == revision.get()
                        && questions.question(question_id.as_str()).is_some(),
                    "selected clarification question changed before dispatch"
                );
                questions.begin_clarification(question_id.as_str())?;
                let prompt = PlanPrompt::question_follow_up(
                    &questions,
                    crate::session::provider::parse_user_input(&text),
                );
                let question = crate::session::QuestionInput {
                    set_id: questions.question_set.id.clone(),
                    question_id: Some(question_id.as_str().into()),
                    answer: Vec::new(),
                };
                exchange.set_elicitation(Some(questions));
                exchange.append_question_input(
                    crate::session::InputIntent::Clarification,
                    text.clone(),
                    question,
                    self.clock.now_ms(),
                )?;
                self.store
                    .save_interaction_question(&exchange, self.clock.now_ms())?;
                admission.clarification = Some(ClarificationContext::Interaction);
                let source = crate::session::provider::ExchangeId::from(exchange.id);
                self.stage_selected_foreground_interaction(
                    &text,
                    self.task_prompt_mode()?,
                    None,
                    ProviderInput::new(prompt),
                    Some(&source),
                )?
            }
            InputSubmissionTarget::PlanReview { id, .. } => {
                let plan = self
                    .store
                    .load_plan(id.as_str())?
                    .context("selected review plan is missing")?;
                let questions = plan
                    .review_questions()
                    .context("selected review questions are missing")?;
                let prompt = PlanPrompt::question_follow_up(
                    questions,
                    crate::session::provider::parse_user_input(&text),
                );
                // Approval evidence remains unchanged; only a later explicit command may execute the plan.
                self.stage_foreground_interaction(
                    &text,
                    PromptMode::Chat,
                    None,
                    ProviderInput::new(prompt),
                )?
            }
            InputSubmissionTarget::Conversation
            | InputSubmissionTarget::StatusDiff { .. }
            | InputSubmissionTarget::Question { .. } => {
                crate::error::bail!("clarification source is not supported")
            }
        };
        admission.question_discussion = discussion;
        Ok(Some(staged))
    }
}

/// Name a question whose turn stopped before it was answered, and how the task continues.
fn lost_question_message(header: &str) -> String {
    format!(
        "Question lost: {header}. Its turn stopped before you answered; type the answer as a \
         prompt, then run /task resume to continue"
    )
}
