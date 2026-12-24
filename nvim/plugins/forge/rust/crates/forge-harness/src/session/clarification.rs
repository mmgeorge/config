//! Stage only the planning or exchange question explicitly captured by user input.

use super::turn::start::{ClarificationContext, StagedTurn};
use super::*;
use crate::session::command::InputSubmissionTarget;
use crate::session::timeline::TimelinePlacement;

impl Session {
    /// Retire the questions of a stopped exchange and say in the transcript which ones a task lost.
    ///
    /// A question's waiting tool cannot return an answer once its turn has stopped, by an
    /// interrupt or a host stop: the provider keeps no pending tool call across either. The task
    /// pauses, so the row names the question and how to continue, instead of leaving a paused plan
    /// with no question to answer and no word of what became of it.
    pub(crate) fn retire_stopped_questions(&mut self, exchange_id: Option<&str>) -> Result<()> {
        let lost = self.observer.questions.cancel_chat(exchange_id)?;
        self.report_lost_questions(&lost).map(drop)
    }

    /// End the interrupted tool waits while keeping replies already committed by the user.
    pub(crate) fn interrupt_chat_questions(&mut self, exchange_id: &str) -> Result<()> {
        let lost = self.observer.questions.cancel_chat(Some(exchange_id))?;
        self.report_lost_questions(&lost).map(drop)
    }

    /// Revoke the live question destinations before a task command collects the turn.
    ///
    /// A task command revokes delivery before it collects the turn, but whether its task
    /// survives is known only once the command commits; the caller passes the returned
    /// questions to [`Self::report_lost_questions`] then.
    pub(crate) fn cancel_open_questions(
        &mut self,
    ) -> Result<Vec<crate::session::questions::QuestionRecord>> {
        // An uncommitted conversation cannot have dispatched a question-producing turn.
        if self.is_provisional() {
            return Ok(Vec::new());
        }
        let active = self.current_exchange()?;
        self.observer.questions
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
        let current_task = self.tasks.current()?;
        let resumable = |question: &&crate::session::questions::QuestionRecord| {
            current_task
                .as_ref()
                .is_some_and(|task| question.task_id.as_deref() == Some(task.id.as_str()))
        };
        let now_ms = self.clock.now_ms();

        let mut placements = std::collections::HashMap::<&str, TimelinePlacement>::new();
        for question in lost.iter().filter(resumable) {
            let placement = {
                if let Some(placement) = placements.get(question.exchange_id.as_str()) {
                    placement.clone()
                } else {
                    let timeline = SessionTimeline::lock(&self.observer.timeline)?;
                    let placement = timeline
                        .exchange(&question.exchange_id)
                        .map(TimelinePlacement::exchange)
                        .unwrap_or_else(|| TimelinePlacement::Exchange {
                            session_id: self.info.id.clone(),
                            exchange_id: question.exchange_id.clone(),
                            node_count: 0,
                        });
                    placements.insert(question.exchange_id.as_str(), placement.clone());
                    placement
                }
            };
            self.store
                .save_session_event(&crate::session::timeline::SessionEventRecord {
                    id: format!("{}:question-lost:{}", self.info.id, question.id.as_str()),
                    session_id: self.info.id.clone(),
                    placement,
                    created_at_ms: now_ms,
                    detail: crate::session::timeline::SessionEventKind::TaskAdvancement {
                        message: lost_question_message(&question.content.header),
                    },
                })?;
        }
        Ok(placements.into_keys().map(str::to_owned).collect())
    }

    /// Revalidate selected question authority before preparing its clarification turn.
    pub(super) fn prepare_selected_clarification(
        &mut self,
        start: &mut TurnStart,
    ) -> Result<Option<StagedTurn>> {
        let crate::session::input::InputKind::Clarification { target } = &start.kind
        else {
            return Ok(None);
        };
        let target = target.clone();
        if !matches!(&target, InputSubmissionTarget::Interaction { .. }) {
            crate::error::ensure!(
                crate::session::input_target::is_current(
                    &self.observer.data_root,
                    &self.info.id,
                    &target,
                    false,
                )?,
                "selected clarification question changed before dispatch"
            );
        }
        start.question_discussion = self.prepare_question_discussion(start)?;
        let text = start.text.clone();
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
                    .current_exchange()?
                    .filter(|exchange| exchange.id == id.as_str())
                    .context("selected question exchange is no longer active")?;
                let mut questions = self
                    .observer.questions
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
                let record = Arc::make_mut(&mut exchange);
                record.set_elicitation(Some(questions));
                record.append_question_input(
                    crate::session::InputIntent::Clarification,
                    text.clone(),
                    question,
                    self.clock.now_ms(),
                )?;
                self.store
                    .save_interaction_question(&exchange, self.clock.now_ms())?;
                start.clarification = Some(ClarificationContext::Interaction);
                self.stage_turn(
                    &text,
                    self.task_prompt_mode()?,
                    TurnTarget::Clarification(exchange),
                    ProviderInput::new(prompt),
                    start.input_submission.take(),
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
                self.stage_turn(
                    &text,
                    PromptMode::Chat,
                    TurnTarget::Current,
                    ProviderInput::new(prompt),
                    start.input_submission.take(),
                )?
            }
            InputSubmissionTarget::Chat
            | InputSubmissionTarget::StatusDiff { .. }
            | InputSubmissionTarget::Question { .. } => {
                crate::error::bail!("clarification source is not supported")
            }
        };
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
