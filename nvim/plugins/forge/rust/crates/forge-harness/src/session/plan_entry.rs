use super::plan_review::{ReviewDecision, SessionPlans};
use super::*;
use crate::session::command::{TaskCommand, TaskCommandError};
use crate::session::tasks::ReviewedPlan;
use crate::task::{Task, WorkflowSnapshot};

impl Session {
    /// Get the plan the current Plan task works on.
    fn current_plan_record(&self) -> Result<Option<PlanRecord>> {
        Ok(self
            .tasks
            .current()?
            .and_then(|task| match &task.workflow {
                WorkflowSnapshot::Plan { plan } => Some(plan.artifact.clone()),
                _ => None,
            }))
    }

    /// Prepare the planner's input for one provider turn while a plan awaits review or revision.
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
            self.view.plan_file.record_sent_review(&plan)?;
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
            .view
            .plans()
            .capture_plan_review(&plan.id, digest)
            .context("read the review pending on the discussed plan")?;
        let saved = self.view.plan_file.saved_review_comments(&reviewed)?;
        let annotation = crate::session::review_feedback::prepare_annotations(
            self.runtime.providers,
            &self.view.data_root,
            &self.info,
            &reviewed.rendered,
            saved,
        )?;
        let comments = if annotation.is_empty() {
            String::new()
        } else {
            forge_plan_review::feedback::render(&reviewed.document, &annotation)?
        };
        let comments = crate::plan::with_unplaced_comments(
            comments,
            &plan.unplaced_review_comments,
        );
        let review = forge_provider_api::forge::PendingPlanReview::new(
            forge_provider_api::forge::ReviewFeedback::new(None, comments),
            plan.manual_changes.clone(),
        );
        if review.is_some() {
            self.view.plan_file.record_sent_review(&plan)?;
        }
        Ok(review)
    }
}

impl SessionPlans<'_> {
    /// Build the next task and check any saved plan selected by its command.
    pub(crate) fn new_task(
        &self,
        request: &TaskCommand,
        goal_max_turns: u32,
        now_ms: i64,
    ) -> std::result::Result<(Task, Option<crate::session::command::PlanSourceGuard>), TaskCommandError> {
        let source = request.plan_source();
        if let Some(source) = &source {
            let store = crate::history::ReadStore::current(self.data_root)
                .map_err(|_| TaskCommandError::StateUnavailable)?;
            store.validate_plan_source(self.session_id, source)?;
        }
        let task = match request {
            TaskCommand::StartGoal(goal) => Self::new_goal(goal.objective(), goal_max_turns, now_ms),
            _ => self.task_from_plan_command(request, goal_max_turns, now_ms),
        };
        let task = task.map_err(|error| TaskCommandError::rejected_with_cause(&error))?;
        if task.status().terminal() {
            return Err(TaskCommandError::CommandUnavailable);
        }
        if !task.status().can_request_turn() || task.pending_entry().is_none() {
            let plan = task.plan_awaiting_decision().ok_or(TaskCommandError::CommandUnavailable)?;
            crate::session::command::PlanId::new(plan.id.clone())
                .map_err(|_| TaskCommandError::InvalidPlanSelection)?;
        }
        Ok((task, source))
    }

    /// Prepare a captured task mutation with its review evidence intact.
    pub(crate) fn prepare_plan_review(
        &self,
        request: &TaskCommand,
        current: Option<&Task>,
        now_ms: i64,
        providers: forge_provider_api::registry::ProviderCatalog,
    ) -> Result<ReviewedPlan> {
        let decision = match request {
            TaskCommand::RequestPlanChanges(request) => {
                ReviewDecision::Revise(request.normalized_request())
            }
            TaskCommand::CancelPlan(request) => {
                ReviewDecision::Cancel(request.normalized_request())
            }
            TaskCommand::StartGoal(_)
            | TaskCommand::StartPlan(_)
            | TaskCommand::AttachPlan(_)
            | TaskCommand::ForkPlan(_)
            | TaskCommand::Replan(_)
            | TaskCommand::ExecutePlan(_)
            | TaskCommand::EditPlan(_)
            | TaskCommand::Resume(_)
            | TaskCommand::Pause(_)
            | TaskCommand::Clear(_)
            | TaskCommand::SetAutoAccept(_) => {
                unreachable!("only plan revision and cancellation use blocking review")
            }
        };
        self.prepare_review_change(decision, current, now_ms, providers)
    }

    fn task_from_plan_command(
        &self,
        request: &TaskCommand,
        goal_max_turns: u32,
        now_ms: i64,
    ) -> Result<Task> {
        let mut task = match request {
            TaskCommand::StartPlan(plan) => {
                self.new_plan(plan.objective().to_owned(), now_ms)?
            }
            TaskCommand::AttachPlan(source) => {
                self.open_saved_plan(source.id().as_str(), now_ms)?
            }
            TaskCommand::ForkPlan(source) => self.prepare_fork(source.id().as_str(), now_ms)?,
            TaskCommand::Replan(selection) => self.prepare_replan(
                selection.source().id().as_str(),
                selection.revision(),
                now_ms,
            )?,
            TaskCommand::StartGoal(_)
            | TaskCommand::ExecutePlan(_)
            | TaskCommand::Resume(_)
            | TaskCommand::EditPlan(_)
            | TaskCommand::RequestPlanChanges(_)
            | TaskCommand::CancelPlan(_)
            | TaskCommand::Pause(_)
            | TaskCommand::Clear(_)
            | TaskCommand::SetAutoAccept(_) => {
                return Err(TaskCommandError::CommandUnavailable.into());
            }
        };
        task.edit(|draft| {
            let WorkflowSnapshot::Plan { plan } = &mut draft.workflow else {
                unreachable!("plan preparation produces a plan task")
            };
            plan.artifact.generation.budget =
                crate::task::TurnBudget::new(goal_max_turns, 5);
            Ok(())
        })?;
        Ok(task)
    }

    fn new_goal(objective: &str, goal_max_turns: u32, now_ms: i64) -> Result<Task> {
        let mut task = Task::goal(
            objective.to_owned(),
            crate::task::TurnBudget::new(goal_max_turns, 5),
            now_ms,
        );
        task.request_entry(
            crate::plan::task_step(forge_provider_api::forge::TaskStep::GoalStart),
            now_ms,
        )?;
        Ok(task)
    }

    fn new_plan(&self, objective: String, now_ms: i64) -> Result<Task> {
        let mut task = self.prepare_plan_task(objective, None, now_ms)?;
        // The provider thread still holds the abandoned plan's turns, so the first
        // planning turn says that plan is not to be continued.
        let store = crate::history::ReadStore::current(self.data_root)?;
        // Cancelling a plan in review deletes its plan record and keeps its lifecycle,
        // so the session's latest plan was cancelled when its record is gone or ended
        // cancelled.
        let starting = match &task.workflow {
            WorkflowSnapshot::Plan { plan } => Some(plan.artifact.id.clone()),
            _ => None,
        };
        let latest = store
            .list_plan_lifecycle(self.session_id)?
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
        Ok(task)
    }

    fn open_saved_plan(&self, plan_id: &str, now_ms: i64) -> Result<Task> {
        let store = crate::history::ReadStore::current(self.data_root)?;
        let record = store
            .load_plan(plan_id)?
            .context("selected plan is missing")?;
        crate::error::ensure!(
            record.session_id == self.session_id,
            "plan belongs to another conversation"
        );
        crate::error::ensure!(
            record.accepted_revision.is_none(),
            "accepted plan must be forked before editing"
        );
        let mut task = crate::task::TaskSnapshot::plan(record, now_ms);
        if let crate::task::WorkflowSnapshot::Plan { plan } = &mut task.workflow
            && !matches!(
                plan.artifact.state,
                PlanState::AwaitingInput | PlanState::AwaitingReview
            )
        {
            if plan.artifact.state == PlanState::Failed {
                PlanStateMachine::apply(&mut plan.artifact, PlanEvent::RetryRequested, now_ms)?;
                plan.artifact.generation.budget.reset();
            }
            let instruction = if plan.artifact.state == PlanState::ConfiguringChecks {
                PlanPrompt::checks_setup(&plan.artifact.request)
            } else {
                PlanPrompt::draft(&plan.artifact.request)
            };
            task.request_entry(instruction, now_ms)?;
        }
        Task::try_from(task)
    }

    fn prepare_fork(&self, plan_id: &str, now_ms: i64) -> Result<Task> {
        let store = crate::history::ReadStore::current(self.data_root)?;
        let source = store
            .load_plan(plan_id)?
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
                    .authoring_has_draft(self.session_id, plan_id)?,
            "the cancelled plan has no saved draft or submitted revision"
        );
        let mut document = self
            .plan_file
            .read_working_document(self.session_id, plan_id)?;
        if self
            .plan_file
            .authoring_directory(self.session_id, plan_id)
            .try_exists()?
        {
            document = self
                .plan_file
                .authoring_import(self.session_id, &document)?;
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
        self.prepare_plan_task(objective, Some(document), now_ms)
    }

    fn prepare_replan(&self, plan_id: &str, revision: u32, now_ms: i64) -> Result<Task> {
        let store = crate::history::ReadStore::current(self.data_root)?;
        let source = store.load_plan(plan_id)?.context("source plan not found")?;
        let source_session = store
            .load_session(&source.session_id)?
            .context("source session not found")?;
        let session = store
            .load_session(self.session_id)?
            .context("session is missing")?;
        crate::error::ensure!(
            source_session.workspace == session.workspace,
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
        self.prepare_plan_task(request, Some(document), now_ms)
    }

    fn prepare_plan_task(
        &self,
        objective: String,
        document: Option<forge_plan::PlanDocument>,
        now_ms: i64,
    ) -> Result<Task> {
        let prepared =
            self.plan_file
                .prepare_entry(self.session_id, objective, document, now_ms)?;
        let mut task = crate::task::TaskSnapshot::plan(prepared.record, now_ms);
        task.request_entry(prepared.instruction, now_ms)?;
        Task::try_from(task)
    }
}
