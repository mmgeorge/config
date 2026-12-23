use super::*;
use crate::session::tasks::command::{ResumeRequest, SessionAction};
use crate::session::tasks::{Task, TaskChange, WorkflowSnapshot};

use crate::session::tasks::PreparedTaskChange;

pub(crate) enum PlanTaskRequest {
    New { objective: String },
    Attach { plan_id: String },
    Fork { plan_id: String },
    Replan { plan_id: String, revision: u32 },
}

impl HarnessBroker {
    /// Get the plan the current Plan task works on.
    fn current_plan_record(&self) -> Result<Option<PlanRecord>> {
        Ok(self
            .task_controller
            .current()?
            .and_then(|task| match &task.workflow {
                WorkflowSnapshot::Plan { plan } => Some(plan.artifact.clone()),
                _ => None,
            }))
    }

    /// Prepare the planner's input for one dispatched turn while a plan awaits review or revision.
    ///
    /// A message during review is a plan discussion. It keeps the user's words unmodified and
    /// carries the review comments and edits pending on the plan in the form a revision request
    /// uses, so a revision the discussion leads to keeps the edits and answers the comments.
    /// A revision request carries them itself. Either way the prompt delivered them, which this
    /// records, so a later model revision retires them instead of replaying them at acceptance.
    pub(crate) fn plan_turn_input(
        &self,
        input: ProviderInput,
        mode: PromptMode,
    ) -> Result<ProviderInput> {
        if mode == PromptMode::PlanDiscussion {
            let review = self.pending_plan_review()?;
            return Ok(input.plan_discussion(review));
        }
        if PlanPrompt::is_revision_request(input.turn())
            && let Some(plan) = self.current_plan_record()?
        {
            self.plan_file.record_review_delivery(&plan)?;
        }
        Ok(input)
    }

    /// Collect the review comments and edits pending on the plan under review, and record that
    /// the prompt about to carry them delivered them.
    fn pending_plan_review(&self) -> Result<Option<forge_provider_api::forge::PendingPlanReview>> {
        let Some(plan) = self.current_plan_record()? else {
            return Ok(None);
        };
        let Some(digest) = plan.review_digest.as_deref() else {
            return Ok(None);
        };
        let reviewed = self
            .observer
            .capture_plan_review(&plan.id, digest)
            .context("read the review pending on the discussed plan")?;
        let saved = self.plan_file.saved_review_comments(&reviewed)?;
        let annotation = crate::session::planning::prepare_review_annotations(
            self.providers,
            &self.data_root,
            &self.session,
            &reviewed.rendered,
            saved,
        )?;
        let comments = if annotation.is_empty() {
            String::new()
        } else {
            crate::session::planning::render_review_feedback(&reviewed.document, &annotation)?
        };
        let comments = crate::session::planning::with_unplaced_comments(
            comments,
            &plan.unplaced_review_comments,
        );
        let review = forge_provider_api::forge::PendingPlanReview::new(
            forge_provider_api::forge::ReviewFeedback::new(None, comments),
            plan.manual_changes.clone(),
        );
        if review.is_some() {
            self.plan_file.record_review_delivery(&plan)?;
        }
        Ok(review)
    }

    pub(super) fn commit_session_command(
        &mut self,
        command: crate::session::tasks::command::SessionCommand,
    ) -> Result<(CommandReply, Vec<SessionEvent>)> {
        let current = self.task_controller.current()?;
        let now_ms = self.clock.now_ms();
        let prepared = self.observer.prepare_task_change(
            &command.action,
            current.as_ref(),
            self.goal_max_turns,
            now_ms,
        )?;
        let plan = prepared.effects.plan.last().cloned();
        let lifecycle = prepared.effects.lifecycle.last().cloned();
        let event_name = command
            .action
            .event_name(lifecycle.as_ref().map(|record| record.kind));
        self.task_controller.change_with_effects(
            &mut self.store,
            current.as_ref().map(|task| &task.revision),
            prepared.change,
            prepared.effects,
            now_ms,
        )?;
        self.session.active_task = self.task_controller.current()?;
        let snapshot = self.snapshot()?;
        let events = event_name
            .map(|name| {
                self.event(
                    name,
                    PlanLifecycle {
                        plan: plan.as_ref(),
                        lifecycle: lifecycle.as_ref(),
                    },
                )
            })
            .transpose()?
            .into_iter()
            .collect();
        let response = match command.response {
            crate::session::tasks::command::CommandResponse::Snapshot => {
                CommandReply::snapshot(snapshot)
            }
            crate::session::tasks::command::CommandResponse::Receipt => CommandReply::Receipt {
                id: command.operation_id,
                state: crate::protocol::CommandCompletionState::Completed,
                action: command.action.name(),
            },
        };
        Ok((response, events))
    }
}

impl BrokerObserver {
    pub(crate) fn prepare_task_change(
        &self,
        action: &SessionAction,
        current: Option<&Task>,
        goal_max_turns: u32,
        now_ms: i64,
    ) -> Result<PreparedTaskChange> {
        let effects = crate::history::TaskEffects::default();
        let mut change = match action {
            SessionAction::PlanAccept { enabled } => TaskChange::SetPlanAcceptance(*enabled),
            SessionAction::NewGoal { text } => {
                let mut task = Task::goal(
                    text.clone(),
                    crate::session::continuation::ContinuationBudget::new(goal_max_turns, 5),
                    now_ms,
                );
                // The objective travels in the `<task kind="goal">` section, which the delivery
                // record re-sends after compaction, so the entry only starts the goal.
                task.request_entry(
                    crate::session::planning::task_step(
                        forge_provider_api::forge::TaskStep::GoalStart,
                    ),
                    now_ms,
                )?;
                TaskChange::Install(Box::new(task))
            }
            SessionAction::NewPlan { text } => {
                let mut task = self.prepare_plan_task(
                    PlanTaskRequest::New {
                        objective: text.clone(),
                    },
                    now_ms,
                )?;
                // The provider thread still holds the abandoned plan's turns, so the first
                // planning turn says that plan is not to be continued.
                let store = crate::history::HistoryReader::current(&self.data_root)?;
                // Cancelling a plan in review deletes its plan record and keeps its lifecycle,
                // so the session's latest plan was cancelled when its record is gone or ended
                // cancelled.
                let starting = match &task.workflow {
                    WorkflowSnapshot::Plan { plan } => Some(plan.artifact.id.clone()),
                    _ => None,
                };
                let latest = store
                    .list_plan_lifecycle(&self.session_id)?
                    .into_iter()
                    .filter(|event| Some(&event.plan_id) != starting.as_ref())
                    .max_by_key(|event| event.created_at_ms);
                let abandoned = match latest {
                    Some(event) => match store.load_plan(&event.plan_id)? {
                        None => Some(event.title),
                        Some(plan) if plan.state == PlanState::Cancelled => Some(plan.title),
                        Some(_) => None,
                    },
                    None => None,
                };
                if let Some(title) = abandoned {
                    task.edit(|draft| {
                        if let Some(entry) = draft.entry.as_mut() {
                            entry.instruction.push_notice(
                                forge_provider_api::forge::Notice::PlanAbandoned {
                                    title: title.clone(),
                                },
                            );
                        }
                        Ok(())
                    })?;
                }
                TaskChange::Install(Box::new(task))
            }
            SessionAction::Attach { plan_id } => {
                TaskChange::Install(Box::new(self.prepare_plan_task(
                    PlanTaskRequest::Attach {
                        plan_id: plan_id.clone(),
                    },
                    now_ms,
                )?))
            }
            SessionAction::Fork { plan_id } => {
                TaskChange::Install(Box::new(self.prepare_plan_task(
                    PlanTaskRequest::Fork {
                        plan_id: plan_id.clone(),
                    },
                    now_ms,
                )?))
            }
            SessionAction::Replan { plan_id, revision } => {
                TaskChange::Install(Box::new(self.prepare_plan_task(
                    PlanTaskRequest::Replan {
                        plan_id: plan_id.clone(),
                        revision: *revision,
                    },
                    now_ms,
                )?))
            }
            SessionAction::Execute { selection } => {
                let (task, effects) = self.prepare_execution(selection, goal_max_turns, now_ms)?;
                return Ok(PreparedTaskChange {
                    change: TaskChange::prepared(current, task),
                    effects,
                });
            }
            SessionAction::Pause => {
                if current.is_some_and(|task| !task.status().terminal()) {
                    TaskChange::Pause
                } else {
                    TaskChange::Preserve
                }
            }
            SessionAction::Clear => TaskChange::Clear,
            SessionAction::Resume { request } => {
                self.prepare_resume(current.context("session has no active task")?, request)?
            }
            SessionAction::ReserveContinuation { completed_turn } => self.prepare_continuation(
                current.context("session has no active task")?,
                completed_turn.as_ref(),
                now_ms,
            )?,
            SessionAction::RequestChanges { .. } | SessionAction::CancelPlan { .. } => {
                return self.prepare_review_change(action, current, now_ms);
            }
        };
        if let TaskChange::Install(task) = &mut change
            && task.kind() == crate::session::tasks::TaskKind::Plan
        {
            task.edit(|draft| {
                let WorkflowSnapshot::Plan { plan } = &mut draft.workflow else {
                    unreachable!()
                };
                plan.artifact.generation.budget =
                    crate::session::continuation::ContinuationBudget::new(goal_max_turns, 5);
                Ok(())
            })?;
        }
        Ok(PreparedTaskChange { change, effects })
    }

    fn prepare_resume(&self, task: &Task, request: &ResumeRequest) -> Result<TaskChange> {
        if matches!(&task.workflow, WorkflowSnapshot::Implement { execution }
            if execution.record.pending_revision_reason.is_some())
        {
            return Ok(TaskChange::Resume);
        }
        if task.entry.as_ref().is_some_and(|entry| {
            entry.delivery == crate::session::tasks::TaskInputDelivery::Pending
        }) && request.message.is_none()
            && request.continuation.is_none()
        {
            return Ok(TaskChange::Resume);
        }
        if matches!(&task.workflow,WorkflowSnapshot::Plan { plan } if matches!(plan.artifact.state,PlanState::AwaitingInput | PlanState::AwaitingReview))
            && request.message.is_none()
            && request.continuation.is_none()
        {
            return Ok(TaskChange::Resume);
        }
        if request.message.is_none()
            && request.continuation.is_none()
            && let Some(instruction) = task.unobserved_entry()
        {
            return Ok(TaskChange::ResumeWithEntry(instruction.clone()));
        }
        use forge_provider_api::forge::TaskStep;
        let step = match &task.workflow {
            WorkflowSnapshot::Goal { .. } => Some(TaskStep::GoalResume),
            WorkflowSnapshot::Plan { plan }
                if plan.artifact.state == PlanState::ConfiguringChecks =>
            {
                None
            }
            WorkflowSnapshot::Plan { .. } => Some(TaskStep::PlanResume),
            WorkflowSnapshot::Implement { execution } => {
                let mut resumed = execution.clone();
                crate::session::tasks::SessionTaskController::resume_execution(&mut resumed);
                Some(TaskStep::ExecuteContinue)
            }
        };
        // A user message given with the resume stays the user's own input; the resume step
        // becomes a notice beside it.
        let message = request
            .message
            .iter()
            .chain(request.continuation.iter())
            .map(String::as_str)
            .collect::<Vec<_>>()
            .join("\n\n");
        let instruction = match (step, message.is_empty()) {
            (None, _) => match &task.workflow {
                WorkflowSnapshot::Plan { plan } => PlanPrompt::checks_setup(&plan.artifact.request),
                _ => unreachable!("only check setup resumes without a step"),
            },
            (Some(step), true) => crate::session::planning::task_step(step),
            (Some(step), false) => {
                let mut input = forge_provider_api::forge::TurnInput::user(
                    crate::session::provider::parse_user_input(&message),
                );
                input.push_notice(forge_provider_api::forge::Notice::TaskResumed { step });
                input
            }
        };
        Ok(TaskChange::ResumeWithEntry(instruction))
    }

    /// Continue the active execution at its saved phase; the `<task>` section carries its design.
    pub(super) fn execution_continuation_prompt(
        &self,
        _execution: &crate::session::tasks::ExecutionSnapshot,
    ) -> Result<forge_provider_api::forge::TurnInput> {
        Ok(PlanPrompt::execution(PlanExecutionPromptKind::Continue))
    }

    fn prepare_continuation(
        &self,
        current: &Task,
        completed: Option<&crate::session::tasks::TaskTurnId>,
        now_ms: i64,
    ) -> Result<TaskChange> {
        let store = crate::history::HistoryReader::current(&self.data_root)?;
        let exchange = store
            .latest_exchange(&self.session_id)?
            .context("task has no completed exchange")?;
        crate::error::ensure!(exchange.is_finished(), "task exchange has not completed");
        let completed = completed
            .cloned()
            .unwrap_or(crate::session::tasks::TaskTurnId {
                exchange_ordinal: exchange.ordinal,
                turn_ordinal: exchange.turn.len(),
            });
        crate::error::ensure!(
            current.entry_accepted()
                && current.status() == crate::session::tasks::TaskStatus::Running,
            "task cannot continue before its entry is accepted or while paused"
        );
        if current.turn.as_ref().is_some_and(|turn| {
            turn.id > completed || turn.id == completed && turn.continuation.is_some()
        }) {
            return Ok(TaskChange::Preserve);
        }
        let work = match &current.workflow {
            WorkflowSnapshot::Implement { execution } => {
                crate::session::tasks::TaskWork::Provider {
                    instruction: self.execution_continuation_prompt(execution)?,
                }
            }
            WorkflowSnapshot::Goal { .. } => crate::session::tasks::TaskWork::Provider {
                instruction: crate::session::planning::task_step(
                    forge_provider_api::forge::TaskStep::GoalContinue,
                ),
            },
            WorkflowSnapshot::Plan { .. } => {
                crate::error::bail!("planning continuation is owned by its terminal turn")
            }
        };
        let mut task = current.draft();
        task.updated_at_ms = now_ms;
        task.turn = Some(crate::session::tasks::TaskTurn {
            id: completed,
            continuation: Some(crate::session::tasks::TaskContinuation {
                display: None,
                id: crate::session::tasks::TaskInputId::fresh(),
                reason: "The active task requires another turn".into(),
                delivery: crate::session::tasks::TaskInputDelivery::Pending,
                work,
            }),
        });
        Ok(TaskChange::Update(Box::new(Task::try_from(task)?)))
    }
    pub(crate) fn prepare_plan_task(
        &self,
        request: PlanTaskRequest,
        now_ms: i64,
    ) -> Result<crate::session::tasks::Task> {
        let prepared = match request {
            PlanTaskRequest::New { objective } => {
                self.plan_file
                    .prepare_entry(&self.session_id, objective, None, now_ms)?
            }
            PlanTaskRequest::Attach { plan_id } => {
                let store = crate::history::HistoryReader::current(&self.data_root)?;
                let record = store
                    .load_plan(&plan_id)?
                    .context("selected plan is missing")?;
                crate::error::ensure!(
                    record.session_id == self.session_id,
                    "plan belongs to another conversation"
                );
                crate::error::ensure!(
                    record.accepted_revision.is_none(),
                    "accepted plan must be forked before editing"
                );
                let mut task = crate::session::tasks::TaskSnapshot::plan(record, now_ms);
                if let crate::session::tasks::WorkflowSnapshot::Plan { plan } = &mut task.workflow
                    && !matches!(
                        plan.artifact.state,
                        PlanState::AwaitingInput | PlanState::AwaitingReview
                    )
                {
                    if plan.artifact.state == PlanState::Failed {
                        PlanStateMachine::apply(
                            &mut plan.artifact,
                            PlanEvent::RetryRequested,
                            now_ms,
                        )?;
                        plan.artifact.generation.reset();
                    }
                    let instruction = if plan.artifact.state == PlanState::ConfiguringChecks {
                        PlanPrompt::checks_setup(&plan.artifact.request)
                    } else {
                        PlanPrompt::draft(&plan.artifact.request)
                    };
                    task.request_entry(instruction, now_ms)?;
                }
                return Task::try_from(task);
            }
            PlanTaskRequest::Fork { plan_id } => {
                let store = crate::history::HistoryReader::current(&self.data_root)?;
                let source = store
                    .load_plan(&plan_id)?
                    .context("source plan is missing")?;
                crate::error::ensure!(
                    source.session_id == self.session_id,
                    "source plan belongs to another conversation"
                );
                let reopening = source.state == PlanState::Cancelled;
                crate::error::ensure!(
                    !reopening
                        || source.model_revision > 0
                        || self
                            .plan_file
                            .authoring_has_draft(&self.session_id, &plan_id)?,
                    "the cancelled plan has no saved draft or submitted revision"
                );
                let mut document = self
                    .plan_file
                    .read_working_document(&self.session_id, &plan_id)?;
                if self
                    .plan_file
                    .authoring_directory(&self.session_id, &plan_id)
                    .try_exists()?
                {
                    document = self
                        .plan_file
                        .authoring_import(&self.session_id, &document)?;
                }
                document.plan_id = Uuid::new_v4().to_string();
                document.version = 1;
                let objective = if reopening {
                    format!(
                        "Reopen {}. Continue the saved planning draft and reconcile it with the current repository. Original objective: {}",
                        source.title, source.request
                    )
                } else {
                    format!(
                        "Fork {}. Assess this saved design against the current repository and create a new plan. Original objective: {}",
                        source.title, source.request
                    )
                };
                document.prompt = objective.clone();
                self.plan_file
                    .prepare_entry(&self.session_id, objective, Some(document), now_ms)?
            }
            PlanTaskRequest::Replan { plan_id, revision } => {
                let store = crate::history::HistoryReader::current(&self.data_root)?;
                let source = store
                    .load_plan(&plan_id)?
                    .context("source plan not found")?;
                let owner = store
                    .load_session(&source.session_id)?
                    .context("source session not found")?;
                let session = store
                    .load_session(&self.session_id)?
                    .context("session is missing")?;
                crate::error::ensure!(
                    owner.workspace == session.workspace,
                    "source plan belongs to another workspace"
                );
                crate::error::ensure!(
                    revision > 0 && revision <= source.model_revision,
                    "source revision is unavailable"
                );
                let mut document = self
                    .plan_file
                    .capture_revision_source(&source.session_id, &source.id, revision)?
                    .into_data()
                    .revision
                    .into_parts()
                    .0;
                document.plan_id = Uuid::new_v4().to_string();
                document.version = 1;
                let request = format!(
                    "Replan {} from revision {revision}. Reassess this plan against the current workspace, preserve useful decisions, and ask about necessary changes. Original request: {}",
                    source.title, source.request
                );
                document.prompt = request.clone();
                self.plan_file
                    .prepare_entry(&self.session_id, request, Some(document), now_ms)?
            }
        };
        let mut task = crate::session::tasks::TaskSnapshot::plan(prepared.record, now_ms);
        task.request_entry(prepared.instruction, now_ms)?;
        Task::try_from(task)
    }
}
