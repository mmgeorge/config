//! Start tasks, apply review decisions and prepare execution from an approved plan.

pub(super) mod approval;
pub(super) mod implementation_review;

use super::*;
use crate::session::command::{TaskCommand, TaskCommandError};
use crate::session::tasks::ReviewedPlan;
use crate::task::{Task, WorkflowSnapshot};
use crate::history::session_cache::SessionCache;
use crate::plan::{WorkspaceDesign, removed_test_edits};
use crate::session::tasks::command::PlanReviewRequest;
use forge_provider_api::forge::PlanEdit;

/// Describe review edits one per line for plan lifecycle records.
fn edit_summary(edits: &[PlanEdit]) -> String {
    edits
        .iter()
        .map(ToString::to_string)
        .collect::<Vec<_>>()
        .join("\n")
}

fn prepare_overall_comment(
    workspace: &Path,
    comment: Option<&str>,
    attachments: Vec<crate::attachment::AttachmentSelection>,
) -> Result<Option<String>> {
    if comment.is_none() && attachments.is_empty() {
        return Ok(None);
    }
    crate::session::review_feedback::prepare_body(
        workspace,
        comment.unwrap_or_default(),
        attachments,
    )
    .map(Some)
}

/// Keep a checked execution request with the review it was checked against.
pub(crate) struct ValidatedPlanExecution {
    request: crate::task::ExecuteSelection,
    approval_modes: Vec<ApprovalMode>,
    capture: ExecutionCapture,
}

impl ValidatedPlanExecution {
    /// Get the captured request; absent approval mode still requires an explicit review decision.
    pub(crate) fn request(&self) -> &crate::task::ExecuteSelection {
        &self.request
    }
}

/// Separate a frozen executable request from a durable request for reviewer input.
pub(crate) enum PlanExecutionDecision {
    Ready(Box<ValidatedPlanExecution>),
    AwaitingInput {
        change: Box<crate::session::tasks::ReviewedPlan>,
        question_set: crate::session::command::PlanQuestionSetSelection,
    },
}

/// Select how to settle a captured plan review.
enum ReviewDecision {
    /// Return the plan for changes with reviewer feedback.
    Revise(PlanReviewRequest),
    /// Reject the proposed revision or cancel the draft.
    Cancel(PlanReviewRequest),
}

/// Plan, review source and session state selected for execution.
struct ExecutionCapture {
    session: crate::session::SessionInfo,
    plan: PlanRecord,
    reviewed: crate::plan::review_source::PlanReviewSource,
}

/// Execution settings and review feedback chosen by the request, the saved review and the session.
struct ExecutionChoices {
    execution: crate::task::ExecutionEntry,
    feedback: Option<ExecutionFeedback>,
}

struct ExecutionFeedback {
    annotations: Vec<crate::plan::PlanAnnotationInput>,
    comment: Option<String>,
    attachments: Vec<crate::attachment::AttachmentSelection>,
}

/// Borrow the files and identifiers required by plan operations.
pub(crate) struct SessionPlans<'session> {
    session_id: &'session str,
    data_root: &'session Path,
    plan_file: &'session PlanFileStore,
}

impl<'session> SessionPlans<'session> {
    /// Access a session's plan files and saved records.
    pub(super) fn new(
        session_id: &'session str,
        data_root: &'session Path,
        plan_file: &'session PlanFileStore,
    ) -> Self {
        Self {
            session_id,
            data_root,
            plan_file,
        }
    }

    /// Build the next task and check any saved plan selected by its command.
    pub(crate) fn new_task(
        &self,
        request: &TaskCommand,
        goal_max_turns: u32,
        now_ms: i64,
    ) -> std::result::Result<(Task, Option<crate::session::command::PlanSelection>), TaskCommandError>
    {
        let source = request.plan_source().cloned();
        if let Some(source) = &source {
            let store = crate::history::ReadStore::current(self.data_root)
                .map_err(|_| TaskCommandError::StateUnavailable)?;
            crate::history::plan::validate_plan_source(&store, self.session_id, source)?;
        }
        let task = match request {
            TaskCommand::StartGoal(goal) => {
                Self::new_goal(goal.objective(), goal_max_turns, now_ms)
            }
            _ => self.task_from_plan_command(request, goal_max_turns, now_ms),
        };
        let task = task.map_err(|error| TaskCommandError::rejected_with_cause(&error))?;
        if task.status().terminal() {
            return Err(TaskCommandError::CommandUnavailable);
        }
        if !task.status().can_request_turn() || task.pending_entry().is_none() {
            let plan = task
                .plan_awaiting_decision()
                .ok_or(TaskCommandError::CommandUnavailable)?;
            crate::session::command::PlanId::new(plan.id.clone())
                .map_err(|_| TaskCommandError::InvalidPlanSelection)?;
        }
        Ok((task, source))
    }

    fn task_from_plan_command(
        &self,
        request: &TaskCommand,
        goal_max_turns: u32,
        now_ms: i64,
    ) -> Result<Task> {
        let mut task = match request {
            TaskCommand::StartPlan(plan) => self.new_plan(plan.objective().to_owned(), now_ms)?,
            TaskCommand::AttachPlan(source) => {
                self.open_saved_plan(source.id().as_str(), now_ms)?
            }
            TaskCommand::ForkPlan(source) => self.prepare_fork(source.id().as_str(), now_ms)?,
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
            plan.artifact.generation.budget = crate::task::TurnBudget::new(goal_max_turns, 5);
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
            && !matches!(plan.artifact.state, PlanState::AwaitingReview)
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

    /// Capture the named review or report at the expected digest.
    pub(crate) fn capture_plan_review(
        &self,
        plan_id: &str,
        expected_digest: &str,
    ) -> Result<crate::plan::review_source::PlanReviewSource> {
        let store = crate::history::ReadStore::current(self.data_root)?;
        crate::error::ensure!(
            !plan_id.is_empty() && plan_id.len() <= 256,
            "invalid plan identity"
        );
        if let Some(exchange) = crate::plan::implementation_report::report_exchange(plan_id) {
            let report = store.execution_report(self.session_id, exchange)?;
            let source = self
                .plan_file
                .capture_report(&report, self.session_id, plan_id)?;
            crate::error::ensure!(
                source.saved_digest == expected_digest,
                "execution report changed"
            );
            return Ok(source);
        }
        let plan = store
            .load_plan(plan_id)?
            .context("plan review record is missing")?;
        crate::error::ensure!(
            plan.session_id == self.session_id,
            "plan belongs to another session"
        );
        crate::error::ensure!(
            plan.review_digest.as_deref() == Some(expected_digest),
            "plan review digest changed"
        );
        self.plan_file.capture_review_source(
            self.session_id,
            &plan.id,
            plan.reviewed_revision(),
            expected_digest,
        )
    }

    /// Load the review source for a saved plan revision.
    pub(crate) fn capture_plan_revision(
        &self,
        plan_id: &str,
        revision: u32,
    ) -> Result<crate::plan::review_source::PlanReviewSource> {
        let store = crate::history::ReadStore::current(self.data_root)?;
        let plan = store
            .load_plan(plan_id)?
            .context("plan artifact not found")?;
        crate::error::ensure!(
            plan.session_id == self.session_id,
            "plan belongs to another session"
        );
        crate::error::ensure!(
            revision > 0 && revision <= plan.model_revision,
            "plan revision is unavailable"
        );
        self.plan_file
            .capture_revision_source(self.session_id, &plan.id, revision)
    }

    /// Apply one captured plan-document edit and return guarded finite domain records.
    ///
    pub(crate) async fn prepare_plan_edit(
        &self,
        edit: &crate::session::command::PlanEdit,
        current: Option<&crate::task::Task>,
        now_ms: i64,
    ) -> std::result::Result<
        crate::session::tasks::ReviewedPlan,
        crate::session::command::TaskCommandError,
    > {
        use crate::session::command::PlanEditChange;
        edit.validate_target(current)?;
        let store = crate::history::ReadStore::current(self.data_root)
            .map_err(|_| TaskCommandError::StateUnavailable)?;
        let mut plan = store
            .load_plan(edit.source().id().as_str())
            .map_err(|_| TaskCommandError::StateUnavailable)?
            .ok_or(TaskCommandError::PlanMissing)?;
        edit.source().validate(&plan)?;
        if plan.session_id != self.session_id {
            return Err(TaskCommandError::PlanChanged);
        }
        let digest = plan
            .review_digest
            .clone()
            .ok_or(TaskCommandError::PlanChanged)?;
        let document = self
            .plan_file
            .read_working_document(self.session_id, &plan.id)
            .map_err(|error| TaskCommandError::rejected_with_cause(&error))?;
        let current_digest = forge_plan::digest_serialized(&document)
            .map_err(|error| TaskCommandError::rejected_with_cause(&error.into()))?;
        if document.version != plan.document_version || current_digest != digest {
            return Err(TaskCommandError::PlanChanged);
        }
        let changed: Result<_> = async {
            match &edit.request().change {
                PlanEditChange::RenameSymbol { symbol, name } => {
                    let (previous, edited) =
                        self.plan_file
                            .rename_symbol(self.session_id, &document, symbol, name)?;
                    Ok((
                        edited,
                        vec![PlanEdit::Rename {
                            from: previous.to_string(),
                            to: name.clone(),
                        }],
                    ))
                }
                PlanEditChange::DeleteTests { tests } => {
                    let edited = self
                        .plan_file
                        .remove_tests(
                            self.session_id,
                            &plan.id,
                            plan.document_version,
                            &digest,
                            tests,
                        )
                        .await?;
                    Ok((edited, removed_test_edits(tests)))
                }
                PlanEditChange::UpdateChecks { invocations, tests } => {
                    let edited = self
                        .plan_file
                        .update_checks(
                            self.session_id,
                            &plan.id,
                            plan.document_version,
                            &digest,
                            crate::plan::PlanCheckSelection {
                                invocations: invocations.as_deref(),
                                removed_tests: tests,
                            },
                        )
                        .await?;
                    let mut edits = Vec::new();
                    if let Some(requests) = invocations {
                        edits.push(PlanEdit::SetCheckInvocations {
                            invocations: requests.clone(),
                        });
                    }
                    edits.extend(removed_test_edits(tests));
                    Ok((edited, edits))
                }
            }
        }
        .await;
        let (edited, edits) =
            changed.map_err(|error| TaskCommandError::rejected_with_cause(&error))?;
        plan.document_version = edited.document.version;
        plan.title = edited.document.title;
        plan.review_digest = Some(edited.digest);
        plan.review = None;
        plan.manual_changes.extend(edits);
        plan.updated_at_ms = now_ms;
        let records = crate::history::TaskRecords {
            plan: vec![plan.clone()],
            plan_files: Some(edited.files),
            ..Default::default()
        };
        let change = if let Some(task) = current.filter(|task| {
            matches!(&task.workflow,
            crate::task::WorkflowSnapshot::Plan { plan: active } if active.artifact.id == plan.id)
        }) {
            let mut draft = task.draft();
            if let crate::task::WorkflowSnapshot::Plan { plan: active } = &mut draft.workflow {
                active.artifact = plan;
            }
            crate::session::tasks::ReviewTask::Revise(
                crate::task::Task::try_from(draft)
                    .map_err(|error| TaskCommandError::rejected_with_cause(&error))?,
            )
        } else {
            crate::session::tasks::ReviewTask::KeepCurrent
        };
        Ok(crate::session::tasks::ReviewedPlan {
            task: change,
            records,
        })
    }

    /// Prepare a captured task mutation with its review evidence intact.
    pub(crate) fn prepare_plan_review(
        &self,
        request: &TaskCommand,
        current: Option<&Task>,
        now_ms: i64,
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
            | TaskCommand::ExecutePlan(_)
            | TaskCommand::EditPlan(_)
            | TaskCommand::Resume(_)
            | TaskCommand::Pause(_)
            | TaskCommand::Clear(_)
            | TaskCommand::SetAutoAccept(_) => {
                unreachable!("only plan revision and cancellation use blocking review")
            }
        };
        self.prepare_review_change(decision, current, now_ms)
    }

    /// Prepare the task and history changes for a review decision.
    fn prepare_review_change(
        &self,
        decision: ReviewDecision,
        current: Option<&crate::task::Task>,
        now_ms: i64,
    ) -> Result<crate::session::tasks::ReviewedPlan> {
        use crate::session::tasks::ReviewTask;
        let review = match &decision {
            ReviewDecision::Revise(review) | ReviewDecision::Cancel(review) => review,
        };
        let store = crate::history::ReadStore::current(self.data_root)?;
        let plan_id = review
            .plan_id
            .as_deref()
            .or_else(|| current.and_then(|task| task.plan_id()))
            .context("plan_id is required")?;
        let mut plan = store
            .load_plan(plan_id)?
            .context("plan record is missing")?;
        if matches!(decision, ReviewDecision::Cancel(_)) {
            crate::error::ensure!(
                plan.session_id == self.session_id,
                "plan belongs to another session"
            );
            crate::error::ensure!(
                review.digest.as_ref().is_none_or(|digest| plan.review_digest.as_ref() == Some(digest)),
                "plan changed after the review action began"
            );
        }

        let mut records = crate::history::TaskRecords::default();
        let latest = store.latest_exchange(self.session_id)?;
        let anchor = latest.as_ref().map(crate::plan::ExchangeAnchor::capture);
        let implementation = current.filter(|task| {
            matches!(&task.workflow, WorkflowSnapshot::Implement { execution }
                if execution.record.reviewing_amendment(&plan.id))
        });
        let proposed = if matches!(decision, ReviewDecision::Cancel(_)) {
            if let Some(implementation) = implementation {
                drop(latest);
                let mut task = implementation.draft();
                let WorkflowSnapshot::Implement { execution } = &mut task.workflow else {
                    unreachable!()
                };
                let digest = plan
                    .review_digest
                    .as_deref()
                    .context("review digest is missing")?;
                let source = self.capture_plan_review(&plan.id, digest)?;
                if let Some(expected) = &review.saved_source_digest {
                    crate::error::ensure!(
                        expected == &source.saved_digest,
                        "saved plan source changed before rejection"
                    );
                }
                let accepted = self.plan_file.read_submitted_document(
                    self.session_id,
                    &plan.id,
                    execution.record.revision,
                )?;
                plan.restore_accepted(accepted);
                records.plan_files = Some(self.plan_file.restore_revision(
                    self.session_id,
                    execution.record.revision,
                    &source,
                )?);
                let resume = execution.record.reject_amendment(plan.model_revision, now_ms)?;
                if let Some(anchor) = anchor {
                    execution.record.append_lifecycle(
                        anchor,
                        now_ms,
                        PlanExecutionLifecycleEvent::Review {
                            title: "Plan revision rejected".into(),
                            revision: execution.record.revision,
                            state: execution.record.state,
                        },
                    );
                }
                if resume {
                    let instruction = crate::plan::task_step(forge_provider_api::forge::TaskStep::ExecuteContinue);
                    task.request_resume_entry(instruction, now_ms)?;
                }
                task
            } else {
                PlanStateMachine::apply(&mut plan, PlanEvent::Cancelled, now_ms)?;
                plan.review = None;
                records.lifecycle.push(self.review_lifecycle(
                    &plan,
                    anchor,
                    PlanLifecycleKind::Cancelled,
                    None,
                    Vec::new(),
                    now_ms,
                ));
                records.plan.push(plan.clone());
                let clearing = current.is_some_and(|task| {
                    matches!(&task.workflow, WorkflowSnapshot::Plan { plan: active }
                        if active.artifact.id == plan.id)
                });
                if clearing
                    && let Some(mut exchange) = latest
                    && exchange.is_waiting()
                {
                    exchange.finish(crate::session::ExchangeOutcome::Cancelled, now_ms)?;
                    records.exchange = Some(std::borrow::Cow::Owned(exchange));
                }
                let change = if clearing {
                    ReviewTask::CancelPlan
                } else {
                    ReviewTask::KeepCurrent
                };
                return Ok(crate::session::tasks::ReviewedPlan {
                    task: change,
                    records,
                });
            }
        } else {
            drop(latest);
            let digest = plan.require_review(
                self.session_id,
                review.digest.as_deref(),
                "plan changed after the review action began",
            )?;
            let reviewed = self.capture_plan_review(&plan.id, digest)?;
            if let Some(expected) = &review.saved_source_digest {
                crate::error::ensure!(
                    expected == &reviewed.saved_digest,
                    "saved plan source changed after the review action"
                );
            }
            let session = store
                .load_session(self.session_id)?
                .context("session is missing")?;
            let stale_paths =
                Self::design_baseline_drift(&store, &session, &plan.id, &reviewed.document.design)?
                    .paths();
            let annotation = crate::session::review_feedback::prepare_annotations(
                session.workspace.as_ref(),
                &reviewed.rendered,
                review.annotations.clone(),
            )?;
            let comment = prepare_overall_comment(
                session.workspace.as_ref(),
                review.comment.as_deref(),
                review.attachments.clone(),
            )?;
            let mut feedback =
                forge_plan_review::feedback::render(&reviewed.document, &annotation)?;
            self.stage_review_revision(&mut plan, &reviewed, anchor, &mut records, now_ms)?;
            plan.user_revision += 1;
            if !stale_paths.is_empty() {
                if !feedback.trim().is_empty() {
                    feedback.push_str("\n\n");
                }
                feedback.push_str(
                    "Workspace changes since submission affect these plan paths. \
                     Review them, reconcile affected proposals, and resubmit the plan.\n",
                );
                for path in stale_paths {
                    feedback.push_str("- ");
                    feedback.push_str(&path);
                    feedback.push('\n');
                }
            }
            let instruction = PlanPrompt::revision(
                feedback.clone(),
                comment.as_deref(),
                plan.manual_changes.clone(),
                &plan.unplaced_review_comments,
            );
            plan.review = None;
            let mut revised = if let Some(implementation) = implementation {
                let mut revised = implementation.draft();
                let WorkflowSnapshot::Implement { execution } = &mut revised.workflow else {
                    unreachable!()
                };
                execution.record.revise_amendment(comment.as_deref(), &feedback);
                plan.state = PlanState::Revising;
                revised
            } else {
                PlanStateMachine::apply(&mut plan, PlanEvent::ChangesRequested, now_ms)?;
                // A review decision starts a fresh revision budget.
                plan.generation.budget.reset();
                match current.filter(|task| {
                    matches!(&task.workflow, WorkflowSnapshot::Plan { plan: active }
                        if active.artifact.id == plan.id)
                }) {
                    Some(task) => {
                        let mut revised = task.draft();
                        let WorkflowSnapshot::Plan { plan: active } = &mut revised.workflow else {
                            unreachable!("selected planning task")
                        };
                        active.artifact = plan.clone();
                        active.paused = false;
                        revised
                    }
                    None => crate::task::TaskSnapshot::plan(plan.clone(), now_ms),
                }
            };
            revised.request_resume_entry(instruction, now_ms)?;
            records.lifecycle.push(self.review_lifecycle(
                &plan,
                None,
                PlanLifecycleKind::ChangesRequested,
                review.comment.clone(),
                annotation,
                now_ms,
            ));
            revised
        };
        records.plan.push(plan);
        let change = ReviewTask::from_plan(current, Task::try_from(proposed)?);
        Ok(crate::session::tasks::ReviewedPlan {
            task: change,
            records,
        })
    }

    /// Stage changed work and get the digest of the frozen implementation contract.
    fn stage_review_revision(
        &self,
        plan: &mut PlanRecord,
        reviewed: &crate::plan::review_source::PlanReviewSource,
        anchor: Option<crate::plan::ExchangeAnchor>,
        records: &mut crate::history::TaskRecords,
        now_ms: i64,
    ) -> Result<String> {
        let previous = if plan.model_revision != 0 && plan.submitted_version != Some(reviewed.document.version) {
            Some(self.plan_file.read_submitted_document(
                self.session_id,
                &plan.id,
                plan.model_revision,
            )?)
        } else {
            None
        };
        if let Some(digest) = plan.freeze_review(&reviewed.document, previous.as_ref())? {
            return Ok(digest);
        }
        records.plan_files = Some(self.plan_file.submit_reviewed_revision(
            self.session_id,
            plan.model_revision,
            reviewed,
        )?);
        plan.updated_at_ms = now_ms;
        records.lifecycle.push(self.review_lifecycle(
            plan,
            anchor,
            PlanLifecycleKind::RevisionCreated,
            Some(edit_summary(&plan.manual_changes)),
            Vec::new(),
            now_ms,
        ));
        plan.review_digest.clone().context("submitted plan digest is missing")
    }

    fn review_lifecycle(
        &self,
        plan: &PlanRecord,
        anchor: Option<crate::plan::ExchangeAnchor>,
        kind: PlanLifecycleKind,
        comment: Option<String>,
        annotation: Vec<crate::plan::PlanAnnotation>,
        now_ms: i64,
    ) -> PlanLifecycleRecord {
        PlanLifecycleRecord {
            title: plan.title.clone(),
            anchor,
            id: Uuid::new_v4().to_string(),
            session_id: self.session_id.to_owned(),
            plan_id: plan.id.clone(),
            kind,
            model_revision: plan.model_revision,
            user_revision: plan.user_revision,
            overall_comment: comment,
            annotation,
            created_at_ms: now_ms,
        }
    }

    /// Inspect a specific working review against the sources its design applies to.
    pub(crate) fn plan_review_stale_paths(
        &self,
        plan_id: &str,
        digest: &str,
    ) -> Result<Vec<String>> {
        let reviewed = self.capture_plan_review(plan_id, digest)?;
        let design = &reviewed.document.design;
        let store = crate::history::ReadStore::current(self.data_root)?;
        let session = store
            .load_session(self.session_id)?
            .context("session is missing")?;
        Ok(Self::design_baseline_drift(&store, &session, plan_id, design)?.paths())
    }

    /// Compare the reviewed design's baselines with the sources the plan applies to.
    ///
    /// A plan reviewed before execution applies to the live workspace. A revision submitted
    /// during Execute applies to the sources the execution started from, because Implement has
    /// already edited the workspace; its baselines are checked against the execution checkpoint.
    fn design_baseline_drift(
        store: &crate::history::HistoryStore,
        session: &crate::session::SessionInfo,
        plan_id: &str,
        design: &crate::plan::DeclarationDesign,
    ) -> Result<crate::plan::PlanSourceDrift> {
        let checkpoint = match session
            .active_task
            .as_ref()
            .and_then(|task| match &task.workflow {
                crate::task::WorkflowSnapshot::Implement { execution } => execution.record.review_checkpoint(plan_id),
                _ => None,
            }) {
            Some(id) => Some(
                store
                    .load_checkpoint(id)?
                    .context("the execution checkpoint is missing")?,
            ),
            None => None,
        };
        source_drift(
            design,
            checkpoint.as_ref(),
            &store.objects,
            &session.workspace,
        )
    }

    /// Validate immutable execution input and freeze its normalized configuration without writing artifacts.
    pub(crate) fn validate_plan_execution(
        &self,
        selection: &crate::session::command::PlanExecutionSelection,
        cache: &SessionCache,
        approval_modes: Vec<ApprovalMode>,
    ) -> std::result::Result<ValidatedPlanExecution, crate::session::command::TaskCommandError>
    {
        let request = selection.normalized_request();
        let (capture, choices) = self
            .capture_execution(&request, cache)
            .and_then(|capture| {
                let choices = self.execution_choices(&capture, &request, &approval_modes)?;
                Ok((capture, choices))
            })
            .map_err(|error| {
                crate::session::command::TaskCommandError::rejected_with_cause(&error)
            })?;
        selection.source().validate(&capture.plan)?;
        let store = crate::history::ReadStore::current(self.data_root)
            .map_err(|_| crate::session::command::TaskCommandError::StateUnavailable)?;
        crate::history::plan::validate_plan_source(&store, self.session_id, selection.source())?;
        let mut request = request;
        request.saved_source_digest = Some(capture.reviewed.saved_digest.clone());
        request.plan_executor = Some(choices.execution.executor);
        Ok(ValidatedPlanExecution {
            request,
            approval_modes,
            capture,
        })
    }

    /// Resolve whether a plan can run now or needs its review recorded first.
    pub(crate) fn resolve_plan_execution(
        &self,
        selection: &crate::session::command::PlanExecutionSelection,
        now_ms: i64,
        cache: &SessionCache,
        approval_modes: Vec<ApprovalMode>,
    ) -> std::result::Result<PlanExecutionDecision, crate::session::command::TaskCommandError> {
        let mut validated = self.validate_plan_execution(selection, cache, approval_modes)?;
        let mut plan = validated.capture.plan.clone();
        let runtime = cache
            .runtime()
            .map_err(|_| TaskCommandError::StateUnavailable)?;
        let current = runtime.active_task.as_ref();
        selection.validate_target(current)?;
        let matching_review = plan.review.as_ref().filter(|review| {
            Some(&review.review_digest) == validated.request.digest.as_ref()
                && review.saved_source_digest == validated.request.saved_source_digest
                && review.approval_mode_list == validated.approval_modes
        });
        if let Some(review) = matching_review {
            if let Some(frozen) = &review.execution_request {
                validated.request.plan_executor = frozen.plan_executor.clone();
            }
            if validated.request.comment.is_none() {
                validated.request.comment = review.overall_comment.clone();
                if let Some(frozen) = &review.execution_request {
                    validated
                        .request
                        .attachments
                        .clone_from(&frozen.attachments);
                }
            }
            if validated.request.annotations.is_empty() {
                validated.request.annotations = review.annotations.clone();
            }
            if validated.request.approval_mode.is_none()
                && !review.elicitation.has_pending_decisions()
            {
                validated.request.approval_mode = Some(
                    review
                        .approval_mode()
                        .map_err(|error| TaskCommandError::rejected_with_cause(&error))?,
                );
            }
        }
        // A revision accepted during execution keeps the execution choices the user made
        // when the plan first entered execution; only entering execution asks for them. The
        // task holds them for the whole execution, across pauses and resumed entries.
        if validated.request.approval_mode.is_none()
            && let Some(recorded) = current.and_then(|task| match &task.workflow {
                crate::task::WorkflowSnapshot::Implement { execution }
                    if execution.record.reviewing_amendment(&plan.id) =>
                {
                    task.plan_execution.as_ref().map(|choice| &choice.execution)
                }
                _ => None,
            })
        {
            validated.request.approval_mode = Some(recorded.approval_mode);
            validated.request.plan_executor = Some(recorded.executor.clone());
        }
        // An explicit pause holds through a review decision: the decision is recorded, and
        // `/task resume` carries it out.
        let paused = current.is_some_and(|task| {
            matches!(&task.workflow, crate::task::WorkflowSnapshot::Plan { plan: active }
                if active.artifact.id == plan.id && active.paused)
        });
        if validated.request.approval_mode.is_some() && !paused {
            return Ok(PlanExecutionDecision::Ready(Box::new(validated)));
        }
        let mut review = match matching_review {
            Some(review) => review.clone(),
            None => PlanReview::new(
                validated
                    .request
                    .digest
                    .clone()
                    .ok_or(TaskCommandError::PlanChanged)?,
                &validated.approval_modes,
            )
            .map_err(|error| TaskCommandError::rejected_with_cause(&error))?,
        };
        review.saved_source_digest = validated.request.saved_source_digest.clone();
        review.overall_comment = validated.request.comment.clone();
        review.annotations = validated.request.annotations.clone();
        review.execution_request = Some(validated.request);
        let question_set =
            crate::session::command::PlanQuestionSetSelection::capture(&review.elicitation)?;
        plan.review = Some(review);
        plan.updated_at_ms = now_ms;
        let mut records = crate::history::TaskRecords::default();
        records.plan.push(plan.clone());
        let change = match current {
            Some(task) if matches!(&task.workflow, crate::task::WorkflowSnapshot::Plan { plan: active } if active.artifact.id == plan.id) =>
            {
                let mut draft = task.draft();
                if let crate::task::WorkflowSnapshot::Plan { plan: active } = &mut draft.workflow {
                    active.artifact = plan;
                }
                crate::session::tasks::ReviewTask::Revise(
                    crate::task::Task::try_from(draft)
                        .map_err(|error| TaskCommandError::rejected_with_cause(&error))?,
                )
            }
            None | Some(_) => crate::session::tasks::ReviewTask::KeepCurrent,
        };
        Ok(PlanExecutionDecision::AwaitingInput {
            change: Box::new(crate::session::tasks::ReviewedPlan {
                task: change,
                records,
            }),
            question_set,
        })
    }

    /// Read the selected review and require that its sources and checks still match the project.
    fn capture_execution(
        &self,
        selection: &crate::task::ExecuteSelection,
        cache: &SessionCache,
    ) -> Result<ExecutionCapture> {
        let store = crate::history::ReadStore::current(self.data_root)?;
        let mut session = store
            .load_session(self.session_id)?
            .context("session is missing")?;
        session
            .active_task
            .clone_from(&cache.runtime()?.active_task);
        let plan = match selection.plan_id.as_deref() {
            Some(id) => store.load_plan(id)?,
            None => store
                .list_plan(&session.id)?
                .into_iter()
                .rev()
                .find(|plan| plan.model_revision > 0),
        }
        .context("plan is missing")?;
        let digest = plan.require_review(
            &session.id,
            selection.digest.as_deref(),
            "plan changed after the accept action began",
        )?;
        let reviewed = self.capture_plan_review(&plan.id, digest)?;
        if let Some(expected) = selection.saved_source_digest.as_deref() {
            crate::error::ensure!(
                expected == reviewed.saved_digest,
                "saved plan source changed during acceptance"
            );
        }
        let design = &reviewed.document.design;
        let drift = Self::design_baseline_drift(&store, &session, &plan.id, design)?;
        let stale_paths = drift.paths();
        drift.require_fresh().map_err(|error| {
            crate::session::command::TaskCommandError::stale_plan(stale_paths, error.to_string())
        })?;
        // Review shows project defaults. Task preferences apply when the plan starts.
        let checks =
            crate::session::checks::load_effective(Path::new(&session.workspace), self.data_root)?;
        crate::error::ensure!(
            design.check_configuration.as_ref() == Some(&checks),
            "Configured checks changed. Reopen /plan to review them before acceptance."
        );
        Ok(ExecutionCapture {
            session,
            plan,
            reviewed,
        })
    }

    /// Check the requested execution settings and select the feedback sent with the decision.
    fn execution_choices(
        &self,
        capture: &ExecutionCapture,
        selection: &crate::task::ExecuteSelection,
        approval_modes: &[ApprovalMode],
    ) -> Result<ExecutionChoices> {
        crate::error::ensure!(
            !approval_modes.is_empty(),
            "execution has no available approval mode"
        );
        if let Some(mode) = selection.approval_mode {
            crate::error::ensure!(
                approval_modes.contains(&mode),
                "requested execution approval mode is unavailable"
            );
        }
        let session = &capture.session;
        let executor = selection
            .plan_executor
            .as_ref()
            .unwrap_or(&session.plan_executor);
        if executor.enabled {
            crate::error::ensure!(
                executor.model.is_some() && executor.effort.is_some(),
                "plan executor model and thinking must be configured"
            );
        }
        Ok(ExecutionChoices {
            execution: crate::task::ExecutionEntry {
                approval_mode: selection.approval_mode.unwrap_or(session.approval_mode),
                executor: executor.clone(),
            },
            feedback: self.execution_feedback(capture, selection)?,
        })
    }

    /// Select feedback from the request, the saved review decision, or saved review comments.
    fn execution_feedback(
        &self,
        capture: &ExecutionCapture,
        selection: &crate::task::ExecuteSelection,
    ) -> Result<Option<ExecutionFeedback>> {
        let ExecutionCapture { plan, reviewed, .. } = capture;
        let feedback = if !selection.annotations.is_empty() {
            Some(ExecutionFeedback {
                annotations: selection.annotations.clone(),
                comment: selection.comment.clone(),
                attachments: selection.attachments.clone(),
            })
        } else if let Some(acceptance) = plan
            .review
            .as_ref()
            .filter(|acceptance| !acceptance.annotations.is_empty())
        {
            crate::error::ensure!(
                Some(&acceptance.review_digest) == plan.review_digest.as_ref()
                    && acceptance.saved_source_digest.as_deref()
                        == Some(reviewed.saved_digest.as_str()),
                "accepted feedback no longer matches the reviewed plan"
            );
            Some(ExecutionFeedback {
                annotations: acceptance.annotations.clone(),
                comment: acceptance.overall_comment.clone(),
                attachments: acceptance
                    .execution_request
                    .as_ref()
                    .map(|request| request.attachments.clone())
                    .unwrap_or_default(),
            })
        } else {
            // Comments saved in the review reach acceptance through no request field: the
            // editor saves them beside the working document before it submits the decision.
            let saved = crate::plan::saved_review_comments(reviewed)?;
            (!saved.is_empty()).then(|| ExecutionFeedback {
                annotations: saved,
                comment: selection.comment.clone(),
                attachments: selection.attachments.clone(),
            })
        };
        if let Some(feedback) = &feedback {
            crate::plan::resolve_annotations(&reviewed.rendered, feedback.annotations.clone())?;
        }
        Ok(feedback)
    }

    /// Build the next task and plan records from a validated acceptance.
    ///
    /// The task commit rechecks the plan, so a plan that changed since validation is refused there.
    pub(crate) fn prepare_execution(
        &self,
        validated: &ValidatedPlanExecution,
        goal_max_turns: u32,
        now_ms: i64,
    ) -> Result<(crate::task::Task, crate::history::TaskRecords<'static>)> {
        let selection = &validated.request;
        let ExecutionCapture {
            session,
            plan,
            reviewed,
        } = &validated.capture;
        let mut plan = plan.clone();
        let ExecutionChoices {
            execution,
            feedback,
        } = self.execution_choices(&validated.capture, selection, &validated.approval_modes)?;
        crate::error::ensure!(
            validated.approval_modes.contains(&execution.approval_mode),
            "execution requires an available approval decision"
        );
        crate::error::ensure!(
            !session
                .active_task
                .as_ref()
                .is_some_and(|task| matches!(&task.workflow,
                crate::task::WorkflowSnapshot::Plan { plan: active }
                    if active.artifact.id == plan.id && active.paused)),
            "the plan task is paused; run /task resume to carry out the recorded acceptance"
        );
        let store = crate::history::ReadStore::current(self.data_root)?;
        let digest = plan
            .review_digest
            .clone()
            .context("submitted plan digest is missing")?;
        let prepared_comment = prepare_overall_comment(
            session.workspace.as_ref(),
            feedback
                .as_ref()
                .map_or(selection.comment.as_deref(), |feedback| {
                    feedback.comment.as_deref()
                }),
            feedback.as_ref().map_or_else(
                || selection.attachments.clone(),
                |feedback| feedback.attachments.clone(),
            ),
        )?;
        // Preserve the execution identity when a manual approval resumes implementation.
        if feedback.is_none()
            && let Some(current) = session.active_task.as_ref()
            && matches!(&current.workflow, crate::task::WorkflowSnapshot::Implement { execution }
                if execution.record.reviewing_amendment(&plan.id))
        {
            let mut records = crate::history::TaskRecords::default();
            let anchor = store
                .latest_exchange(&session.id)?
                .as_ref()
                .map(crate::plan::ExchangeAnchor::capture);
            let digest = self.stage_review_revision(
                &mut plan,
                reviewed,
                anchor.clone(),
                &mut records,
                now_ms,
            )?;
            let mut task = current.draft();
            let manual_verification = reviewed.document.design.document.manual_checks();
            task.accept_execution_revision(
                &mut plan,
                digest,
                manual_verification,
                crate::session::tasks::ExecutionRevisionApproval::Manual {
                    comment: prepared_comment.clone(),
                },
                anchor.clone(),
                now_ms,
            )?;
            records.lifecycle.push(self.review_lifecycle(
                &plan,
                anchor,
                PlanLifecycleKind::Accepted,
                prepared_comment,
                Vec::new(),
                now_ms,
            ));
            records.plan.push(plan);
            return Ok((crate::task::Task::try_from(task)?, records));
        }
        // Prepare captured feedback before admitting implementation work.
        if let Some(ExecutionFeedback {
            annotations,
            comment,
            attachments,
        }) = feedback
        {
            let prepared = self.prepare_review_change(
                ReviewDecision::Revise(PlanReviewRequest {
                    plan_id: Some(plan.id.clone()),
                    digest: Some(digest),
                    saved_source_digest: Some(reviewed.saved_digest.clone()),
                    comment: comment.clone(),
                    attachments,
                    annotations,
                    ..Default::default()
                }),
                session.active_task.as_ref(),
                now_ms,
            )?;
            let mut task = match prepared.task {
                crate::session::tasks::ReviewTask::Revise(task)
                | crate::session::tasks::ReviewTask::Start(task) => task.draft(),
                _ => crate::error::bail!("accepted feedback did not produce a revision task"),
            };
            task.plan_execution = Some(crate::task::PlanExecutionChoice {
                execution,
                comment: prepared_comment,
            });
            return Ok((crate::task::Task::try_from(task)?, prepared.records));
        }
        let anchor = store
            .latest_exchange(&session.id)?
            .as_ref()
            .map(crate::plan::ExchangeAnchor::capture);
        let mut records = crate::history::TaskRecords::default();
        plan.user_revision += 1;
        let digest =
            self.stage_review_revision(&mut plan, reviewed, anchor.clone(), &mut records, now_ms)?;
        plan.accept(digest, now_ms)?;
        let comment = prepared_comment
            .as_deref()
            .map(str::trim)
            .filter(|comment| !comment.is_empty())
            .map(str::to_owned);
        records.lifecycle.push(self.review_lifecycle(
            &plan,
            anchor,
            PlanLifecycleKind::Accepted,
            comment.clone(),
            Vec::new(),
            now_ms,
        ));
        let task = Self::implementation_task_prepare(
            session,
            &plan,
            &reviewed.document,
            execution,
            comment,
            goal_max_turns,
            now_ms,
        )?;
        records.plan.push(plan);
        Ok((task, records))
    }

    /// Prepare the next task from an accepted plan without reading session history.
    fn implementation_task_prepare(
        session: &crate::session::SessionInfo,
        plan: &PlanRecord,
        document: &crate::plan::PlanDocument,
        execution_choice: crate::task::ExecutionEntry,
        comment: Option<String>,
        goal_max_turns: u32,
        now_ms: i64,
    ) -> Result<crate::task::Task> {
        let execution = PlanExecutionRecord::start(
            Uuid::new_v4().to_string(),
            session.id.clone(),
            plan.model_revision,
            document,
            comment,
            now_ms,
        );
        // Accepting the plan is the review decision that reports the user's edits.
        let instruction = PlanPrompt::accepted(plan.model_revision, plan.manual_changes.clone());
        let mut task = crate::task::TaskSnapshot::execute(
            plan.title.clone(),
            execution,
            crate::task::TurnBudget::new(goal_max_turns, 5),
            now_ms,
        );
        let planning_task = session.active_task.as_ref().filter(|task| {
            matches!(&task.workflow, crate::task::WorkflowSnapshot::Plan { plan: active }
                if active.artifact.id == plan.id)
        });
        if let Some(planning_task) = planning_task {
            task.id = planning_task.id.clone();
            task.created_at_ms = planning_task.created_at_ms;
            task.last_recorded_turn = planning_task.last_recorded_turn.clone();
            if let crate::task::WorkflowSnapshot::Plan { plan: active } = &planning_task.workflow
                && let crate::task::WorkflowSnapshot::Implement { execution } = &mut task.workflow
            {
                execution.budget = active.artifact.generation.budget.clone();
                if execution.budget.exhausted() {
                    execution.record.state = PlanExecutionState::Stalled;
                }
            }
        }
        task.auto_accept_plan = planning_task.is_some_and(|task| task.auto_accept_plan);
        // The task keeps the choices for the whole execution: its entry is replaced when the
        // execution resumes, and a revision accepted later reuses these instead of asking again.
        task.plan_execution = Some(crate::task::PlanExecutionChoice {
            execution: execution_choice.clone(),
            comment: planning_task
                .and_then(|task| task.plan_execution.as_ref())
                .and_then(|choice| choice.comment.clone()),
        });
        task.request_entry(instruction, now_ms)?;
        task.entry
            .as_mut()
            .context("execution entry is missing")?
            .execution = Some(execution_choice);
        crate::task::Task::try_from(task)
    }
}

/// Compare a design's baselines with the checkpoint an execution started from, or with the live
/// workspace when there is none.
fn source_drift(
    design: &crate::plan::DeclarationDesign,
    checkpoint: Option<&crate::session::checkpoints::CheckpointRecord>,
    objects: &crate::history::objects::ObjectStore,
    workspace: &str,
) -> Result<crate::plan::PlanSourceDrift> {
    let Some(checkpoint) = checkpoint else {
        return design.workspace_drift(Path::new(workspace));
    };
    design.baseline_drift("execution checkpoint", |path| {
        Ok(checkpoint.read(objects, path)?)
    })
}

#[cfg(test)]
mod tests;
