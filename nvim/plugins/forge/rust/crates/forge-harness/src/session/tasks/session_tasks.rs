use std::sync::Arc;

use crate::error::{Context, Result, ensure};
use crate::session::{
    command::{
        CommandId, PlanExecutionSelection, PlanQuestionSetSelection, PlanSelection, TaskCommand,
        TaskCommandCheckpoint, TaskCommandError, TaskCommandOutcome, TaskResumeRequest,
    },
    command_records::{CommandRecordError, CommandRecords},
};
use crate::task::TaskTurnEvidence;
use crate::task::{TaskSnapshot, suspension_reason};

use crate::{
    history::{
        HistoryStore, TaskFence, TaskRecords,
        session_cache::{RuntimeSnapshot, SessionCache},
    },
    plan::PlanExecutionState,
    session::timeline::TimelinePlacement,
};

use super::{ExecutionAmendment, ReviewTask, ReviewedPlan};
use crate::plan::{ExchangeAnchor, PlanExecutionLifecycleEvent, PlanExecutionRecord};
use crate::task::validate_execution_update;
use crate::task::{
    Task, TaskFollowUp, TaskInputId, TaskInputKind, TaskKind, TaskPermit, TaskRevision, TaskStatus,
    WorkflowSnapshot,
};

/// Command and task revision written together in one transaction.
#[derive(Clone, Copy)]
pub(crate) struct TaskCommitContext<'command> {
    pub(crate) id: &'command CommandId,
    pub(crate) permit: Option<&'command TaskPermit>,
    pub(crate) now_ms: i64,
    pub(crate) notice_placement: Option<&'command TimelinePlacement>,
}

/// Apply task mutations against the session's committed task state.
pub(crate) struct SessionTasks {
    session_cache: Arc<SessionCache>,
    /// Command records created with this session.
    pub(crate) commands: CommandRecords,
}

impl SessionTasks {
    /// Commit a typed observation under the task revision that admitted its operation.
    pub(crate) fn apply(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        event: crate::task::TaskEvent,
        now_ms: i64,
    ) -> Result<()> {
        self.apply_with_records(store, permit, event, Default::default(), now_ms)
    }

    /// Commit a typed observation and dependent artifacts in one transaction.
    pub(crate) fn apply_with_records(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        event: crate::task::TaskEvent,
        records: crate::history::TaskRecords<'_>,
        now_ms: i64,
    ) -> Result<()> {
        self.update_with_records(store, permit, now_ms, |task| {
            task.apply_event(event, now_ms)?;
            Ok(((), records))
        })
    }

    /// Use the session's task state and live command records.
    pub(crate) fn new(session_cache: Arc<SessionCache>, commands: CommandRecords) -> Result<Self> {
        // Fail during opening if the latest history write could not refresh the task.
        session_cache.runtime()?;
        Ok(Self {
            session_cache,
            commands,
        })
    }

    pub(crate) fn current(&self) -> Result<Option<Task>> {
        Ok(self.session_cache.runtime()?.active_task.clone())
    }

    /// Capture a coherent task, plan and callback generation.
    pub(crate) fn callback_snapshot(&self) -> Result<(u64, Arc<RuntimeSnapshot>)> {
        self.session_cache.callback_snapshot()
    }

    pub(super) fn with_task_callback<T>(
        &self,
        generation: u64,
        permit: Option<&TaskPermit>,
        commit: impl FnOnce() -> Result<T>,
    ) -> Result<T> {
        self.session_cache
            .with_task_callback(generation, permit, commit)
    }

    /// Apply a synchronous dependent restore against one current task snapshot.
    ///
    /// The closure must not mutate task state or await. Task replacement, recovery, and
    /// revocation remain excluded until the dependent restore and its publication finish.
    pub(crate) fn with_task_snapshot<Output>(
        &self,
        restore: impl FnOnce(Option<Task>) -> Result<Output>,
    ) -> Result<Output> {
        self.session_cache
            .with_task_mutation(|| restore(self.current()?))
    }

    /// Replace rollback history and settle the task in one durable transaction.
    ///
    /// `history` is the session's exchange history before the rollback, and `roots` the
    /// exchanges it removes. A task that began before the retained history ends keeps its
    /// identity; it is paused only when it would otherwise continue by itself, so nothing resumes
    /// it on the user's behalf, while a task waiting for the user, such as a plan in review,
    /// stays exactly as it was. A task whose start the rollback removes is cleared without a
    /// finish row: its lifecycle leaves the timeline together with the rolled-back interactions.
    /// Every plan whose start the rollback removes leaves the session's artifacts as cancelled,
    /// whatever phase it reached, including an accepted plan whose execution is the current task.
    pub(crate) fn commit_rollback(
        &self,
        store: &mut HistoryStore,
        expected: Option<&TaskRevision>,
        replacement: &crate::session::SessionInfo,
        history: &[crate::session::Exchange],
        roots: &[String],
        now_ms: i64,
    ) -> Result<()> {
        ensure!(
            replacement.id == self.session_cache.session_id(),
            "rollback belongs to another session"
        );
        let keeps = |created_at_ms| {
            crate::session::rollback::rollback_keeps_task(history, roots, created_at_ms)
        };
        let removed_plan_list = store
            .list_plan(self.session_cache.session_id())?
            .into_iter()
            .filter(|plan| {
                plan.state != crate::plan::PlanState::Cancelled && !keeps(plan.created_at_ms)
            })
            .collect::<Vec<_>>();
        let rollback = crate::history::rollback::prepare(&store, replacement, roots)?;
        store.commit_task(
            self.session_cache.session_id(),
            TaskFence::Revision(expected),
            now_ms,
            |active| {
                let kept_status = active
                    .as_ref()
                    .filter(|task| !task.status().terminal() && keeps(task.created_at_ms))
                    .map(Task::status);
                let mut records = if let Some(status) = kept_status {
                    if status == TaskStatus::Running {
                        active
                            .as_mut()
                            .context("session has no active task")?
                            .pause(now_ms)?;
                    }
                    crate::history::TaskRecords::default()
                } else {
                    let mut records = cancelled_task_records(
                        self.session_cache.session_id(),
                        active.as_ref(),
                        None,
                        now_ms,
                        None,
                    );
                    records.event.clear();
                    *active = None;
                    records
                };
                for mut plan in removed_plan_list {
                    if records.plan.iter().any(|written| written.id == plan.id) {
                        continue;
                    }
                    plan.state = crate::plan::PlanState::Cancelled;
                    plan.updated_at_ms = now_ms;
                    records.plan.push(plan);
                }
                records.rollback = Some(Box::new(rollback));
                Ok(((), records))
            },
        )
    }

    /// Withdraw the recorded acceptance of `plan_id` after execution refused it, so the review
    /// neither replays the refused decision nor keeps its acceptance questions pending.
    ///
    /// Returns whether a recorded acceptance was withdrawn; a task without one is unchanged.
    pub(crate) fn withdraw_refused_acceptance(
        &self,
        store: &mut HistoryStore,
        plan_id: &str,
        now_ms: i64,
    ) -> Result<bool> {
        let Some(task) = self.current()? else {
            return Ok(false);
        };
        let recorded = matches!(&task.workflow, WorkflowSnapshot::Plan { plan }
            if plan.artifact.id == plan_id
                && plan.artifact.review.as_ref().is_some_and(|review| review.execution_request.is_some()));
        if !recorded {
            return Ok(false);
        }
        self.mutate(store, &task.permit(), now_ms, |draft| {
            // The review returns to plain review at the same revision, as when automatic
            // acceptance is turned off; inline comments stay saved beside the working document.
            if let WorkflowSnapshot::Plan { plan } = &mut draft.workflow {
                plan.artifact.review = None;
                plan.artifact.updated_at_ms = now_ms;
            }
            Ok(true)
        })
    }

    /// Reserve the next input once for the completed turn.
    pub(crate) fn reserve_follow_up(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        completed_turn: crate::task::TaskTurnId,
        instruction: forge_provider_api::forge::TurnInput,
        reason: String,
        now_ms: i64,
    ) -> Result<bool> {
        ensure!(
            !instruction.label().trim().is_empty(),
            "a follow-up instruction is required"
        );
        self.mutate(store, permit, now_ms, |task| {
            ensure!(
                task.entry_accepted(),
                "task entry has not been acknowledged"
            );
            ensure!(
                task.status() == TaskStatus::Running,
                "task cannot continue in its current state"
            );
            if task.turn.as_ref().is_some_and(|turn| {
                turn.id > completed_turn || turn.id == completed_turn && turn.follow_up.is_some()
            }) {
                return Ok(false);
            }
            task.turn = Some(crate::task::TaskTurn {
                id: completed_turn,
                follow_up: Some(TaskFollowUp::pending(reason, instruction)),
            });
            Ok(true)
        })
    }

    /// Attach timeout feedback to the pending input without changing its identity.
    pub(crate) fn add_timeout_to_follow_up(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        source: &crate::task::TaskTurnId,
        feedback: String,
        display: String,
        now_ms: i64,
    ) -> Result<bool> {
        self.mutate(store, permit, now_ms, |task| {
            let Some(follow_up) = task
                .turn
                .as_mut()
                .filter(|turn| &turn.id == source)
                .and_then(|turn| turn.follow_up.as_mut())
                .filter(|follow_up| follow_up.status == crate::task::TaskInputStatus::Pending)
            else {
                return Ok(false);
            };
            follow_up
                .instruction_mut()
                .push_notice(forge_provider_api::forge::Notice::PermissionTimeout { feedback });
            follow_up.display = Some(display);
            Ok(true)
        })
    }

    /// Record why the implementation could not finish while its exchange is active.
    pub(crate) fn phase_refusal_record(
        &self,
        permit: &TaskPermit,
        exchange_id: &str,
        reason: &str,
    ) -> Result<()> {
        if self.current()?.as_ref().is_some_and(|task| {
            task.kind() == TaskKind::Implement
                && permit.validate(Some(task)).is_ok()
                && task.owns_exchange_progress(exchange_id)
        }) {
            self.session_cache.update_active_task(permit, |task| {
                task.exchange_progress_mut(exchange_id).refusal = Some(reason.to_owned());
                Ok(())
            })?;
        }
        Ok(())
    }

    /// Commits dependent artifacts and task mutation under one revision fence.
    pub(super) fn update_with_records<'exchange, Output>(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        now_ms: i64,
        change: impl FnOnce(
            &mut TaskSnapshot,
        ) -> Result<(Output, crate::history::TaskRecords<'exchange>)>,
    ) -> Result<Output> {
        store.commit_task(
            self.session_cache.session_id(),
            TaskFence::Revision(Some(permit.revision())),
            now_ms,
            |active| {
                let task = active.as_mut().context("session has no active task")?;
                permit.validate(Some(task))?;
                task.update(now_ms, change)
            },
        )
    }

    /// Record an exact input receipt with its turn fence or original task revision.
    ///
    /// The same task may acknowledge a bound input after user control invalidates its turn.
    /// An unbound retry must still match its original revision and preserves the timestamp
    /// when it acknowledges an input the provider already accepted.
    pub(crate) fn acknowledge_input(
        &self,
        store: &mut HistoryStore,
        kind: TaskInputKind,
        revision: &TaskRevision,
        id: &TaskInputId,
        receipt: Option<&TaskPermit>,
        now_ms: i64,
    ) -> Result<bool> {
        let current = self.current()?;
        let fence = match receipt {
            None => TaskFence::Revision(Some(revision)),
            Some(receipt) => {
                let Some(task) = current.as_ref().filter(|task| receipt.is_for_task(task)) else {
                    return Ok(false);
                };
                if receipt.validate_turn(Some(task)).is_ok() {
                    TaskFence::Turn(receipt)
                } else {
                    TaskFence::Revision(Some(&task.revision))
                }
            }
        };
        match store.commit_task(self.session_cache.session_id(), fence, now_ms, |active| {
            let task = active.as_mut().context("session has no active task")?;
            let accepted =
                task.edit(|task| Ok(task.acknowledge_input(kind, id, now_ms, receipt.is_some())))?;
            Ok((accepted, TaskRecords::default()))
        }) {
            Err(error) if matches!(error.kind(), crate::HarnessError::StaleTaskError(_)) => {
                Ok(false)
            }
            result => result,
        }
    }

    /// Keep a finished turn's evidence in memory until its exchange closes.
    pub(crate) fn record_task_turn(
        &self,
        permit: &TaskPermit,
        exchange_id: &str,
        turn: crate::task::TaskTurnId,
        evidence: TaskTurnEvidence<'_>,
    ) -> Result<()> {
        self.session_cache.update_active_task(permit, |task| {
            ensure!(
                task.entry_accepted(),
                "task entry has not been acknowledged by the provider"
            );
            task.record_turn_evidence(exchange_id, turn, evidence)
        })
    }

    /// Save a pause, clear, or approval policy change with its command result.
    pub(crate) fn save_local_change(
        &self,
        store: &mut HistoryStore,
        context: TaskCommitContext<'_>,
        command: &TaskCommand,
    ) -> std::result::Result<TaskCommandCheckpoint, TaskCommandError> {
        self.commit_task_command(store, context, |active| {
            let current = active.as_ref().ok_or(TaskCommandError::MissingTask)?;
            let (previous, outcome) = match command {
                TaskCommand::Pause(_) if current.status().terminal() => (
                    None,
                    TaskCommandOutcome::Unchanged {
                        task: current.selection(),
                    },
                ),
                TaskCommand::Pause(_) => {
                    let task = active.as_mut().ok_or(TaskCommandError::MissingTask)?;
                    task.pause(context.now_ms)?;
                    (
                        None,
                        TaskCommandOutcome::Paused {
                            task: task.selection(),
                        },
                    )
                }
                TaskCommand::Clear(target) => (
                    active.take(),
                    TaskCommandOutcome::Cleared {
                        task: target.id.clone(),
                    },
                ),
                TaskCommand::SetAutoAccept(policy) => {
                    crate::task_selection::validate_id(&policy.target, Some(current))?;
                    if !matches!(current.kind(), TaskKind::Plan | TaskKind::Implement) {
                        return Err(TaskCommandError::InvalidPolicyTask.into());
                    }
                    let task = active.as_mut().ok_or(TaskCommandError::MissingTask)?;
                    task.set_auto_accept(policy.enabled, context.now_ms)?;
                    (
                        None,
                        TaskCommandOutcome::AutoAcceptChanged {
                            task: task.selection(),
                            enabled: policy.enabled,
                        },
                    )
                }
                TaskCommand::EditPlan(_)
                | TaskCommand::Resume(_)
                | TaskCommand::RequestPlanChanges(_)
                | TaskCommand::CancelPlan(_)
                | TaskCommand::ExecutePlan(_)
                | TaskCommand::StartGoal(_)
                | TaskCommand::StartPlan(_)
                | TaskCommand::AttachPlan(_)
                | TaskCommand::ForkPlan(_) => {
                    unreachable!("only pause, clear and automatic acceptance are local controls")
                }
            };
            let records = cancelled_task_records(
                self.session_cache.session_id(),
                previous.as_ref(),
                active.as_ref(),
                context.now_ms,
                context.notice_placement,
            );
            Ok((TaskCommandCheckpoint::finished(outcome), records))
        })
    }

    /// Confirm the requested plan is already open without changing its task or questions.
    pub(crate) fn confirm_open_plan(
        &self,
        store: &mut HistoryStore,
        context: TaskCommitContext<'_>,
        source: PlanSelection,
    ) -> std::result::Result<TaskCommandCheckpoint, TaskCommandError> {
        source.validate_attachment()?;
        self.commit_task_command(store, context, |active| {
            let task = active.as_ref().ok_or(TaskCommandError::MissingTask)?;
            let WorkflowSnapshot::Plan { plan } = &task.workflow else {
                return Err(TaskCommandError::Changed.into());
            };
            source.validate(&plan.artifact)?;
            let outcome = TaskCommandOutcome::Attached {
                task: task.selection(),
                plan: source.id().clone(),
            };
            let records = TaskRecords {
                source_plan: Some(source),
                ..Default::default()
            };
            Ok((TaskCommandCheckpoint::finished(outcome), records))
        })
    }

    /// Start the task and record its first input, or open its plan while it waits for a decision.
    pub(crate) fn start_task(
        &self,
        store: &mut HistoryStore,
        context: TaskCommitContext<'_>,
        task: Task,
        source: Option<PlanSelection>,
    ) -> std::result::Result<TaskCommandCheckpoint, TaskCommandError> {
        self.commit_task_command(store, context, |active| {
            let mut records = TaskRecords {
                source_plan: source,
                ..Default::default()
            };
            let task = self.replace_task(
                active,
                task,
                context.now_ms,
                context.notice_placement,
                &mut records,
            )?;
            if let Some(checkpoint) = entry_checkpoint(task) {
                return Ok((checkpoint, records));
            }
            let source = records
                .source_plan
                .as_ref()
                .filter(|source| {
                    task.plan_awaiting_decision()
                        .is_some_and(|plan| plan.id == source.id().as_str())
                })
                .ok_or(TaskCommandError::CommandUnavailable)?;
            let outcome = TaskCommandOutcome::Attached {
                task: task.selection(),
                plan: source.id().clone(),
            };
            Ok((TaskCommandCheckpoint::finished(outcome), records))
        })
    }

    /// Commit captured execution records and their finite result or input checkpoint atomically.
    pub(crate) fn commit_plan_execution(
        &self,
        store: &mut HistoryStore,
        context: TaskCommitContext<'_>,
        selection: &PlanExecutionSelection,
        prepared: ReviewedPlan,
        question_set: Option<PlanQuestionSetSelection>,
    ) -> std::result::Result<TaskCommandCheckpoint, TaskCommandError> {
        let ReviewedPlan { task, mut records } = prepared;
        let source = selection.source().clone();
        records.source_plan = Some(source.clone());
        records.answered_questions = selection.questions().cloned();
        self.commit_task_command(store, context, |active| {
            self.apply_review(
                active,
                task,
                context.now_ms,
                context.notice_placement,
                &mut records,
            )?;
            if let Some(question_set) = question_set {
                let outcome = TaskCommandOutcome::AwaitingInput {
                    task: active
                        .as_ref()
                        .filter(|task| task.plan_id() == Some(source.id().as_str()))
                        .map(Task::selection),
                    source,
                    question_set,
                };
                return Ok((TaskCommandCheckpoint::finished(outcome), records));
            }
            let task = active.as_ref().ok_or(TaskCommandError::MissingTask)?;
            let checkpoint = entry_checkpoint(task).unwrap_or_else(|| {
                TaskCommandCheckpoint::finished(TaskCommandOutcome::ExecutionUpdated {
                    task: task.selection(),
                    source,
                })
            });
            Ok((checkpoint, records))
        })
    }

    /// Commit a plan review with its task checkpoint and captured source guard.
    pub(crate) fn commit_plan_review(
        &self,
        store: &mut HistoryStore,
        context: TaskCommitContext<'_>,
        command: &TaskCommand,
        prepared: ReviewedPlan,
    ) -> std::result::Result<TaskCommandCheckpoint, TaskCommandError> {
        let ReviewedPlan { task, mut records } = prepared;
        records.source_plan = command.plan_source().cloned();
        self.commit_task_command(store, context, |active| {
            let keeps_current = matches!(task, ReviewTask::KeepCurrent);
            self.apply_review(
                active,
                task,
                context.now_ms,
                context.notice_placement,
                &mut records,
            )?;
            let task = active.as_ref();
            let outcome = match command {
                TaskCommand::EditPlan(request) => {
                    let plan = records
                        .plan
                        .iter()
                        .find(|plan| plan.id == request.source().id().as_str())
                        .cloned()
                        .ok_or(TaskCommandError::StateUnavailable)?;
                    TaskCommandOutcome::PlanEdited {
                        source: PlanSelection::capture(&plan)?,
                        plan: Box::new(plan),
                        task: task
                            .filter(|task| task.plan_id() == Some(request.source().id().as_str()))
                            .map(Task::selection),
                    }
                }
                TaskCommand::RequestPlanChanges(request) => {
                    let pending = task.and_then(|task| {
                        entry_checkpoint(task)
                            .or_else(|| input_checkpoint(task, &task.pending_follow_up()?.1.id))
                    });
                    if let Some(checkpoint) = pending {
                        return Ok((checkpoint, records));
                    }
                    TaskCommandOutcome::PlanChangesRequested {
                        source: request.source().clone(),
                        task: task.map(Task::selection),
                    }
                }
                TaskCommand::CancelPlan(request) => TaskCommandOutcome::PlanCancelled {
                    source: request.source().clone(),
                    // Cancelling a plan outside the current task leaves that task out of the result.
                    task: task.filter(|_| !keeps_current).map(Task::selection),
                },
                _ => return Err(TaskCommandError::IdentityConflict.into()),
            };
            Ok((TaskCommandCheckpoint::finished(outcome), records))
        })
    }

    /// Resume the selected task and reserve its next input when ready to run.
    pub(crate) fn resume(
        &self,
        store: &mut HistoryStore,
        context: TaskCommitContext<'_>,
        request: &TaskResumeRequest,
    ) -> std::result::Result<TaskCommandCheckpoint, TaskCommandError> {
        self.commit_task_command(store, context, |active| {
            let task = active.as_mut().ok_or(TaskCommandError::MissingTask)?;
            if !task.status().can_resume()
                && let WorkflowSnapshot::Plan { plan } = &task.workflow
                && let Some(questions) = plan
                    .artifact
                    .review_questions()
                    .filter(|questions| questions.has_pending_decisions())
            {
                return Err(TaskCommandError::AwaitingAnswer {
                    question_set: questions.question_set.id.clone(),
                }
                .into());
            }
            let input = task.resume_input(request.message.as_deref());
            task.resume(input, context.now_ms)?;
            let checkpoint = entry_checkpoint(task).unwrap_or_else(|| {
                TaskCommandCheckpoint::finished(TaskCommandOutcome::Resumed {
                    task: task.selection(),
                })
            });
            Ok((checkpoint, TaskRecords::default()))
        })
    }

    /// Apply a turn failure while its task revision is still current.
    pub(crate) fn record_exchange_failure(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        now_ms: i64,
    ) -> Result<Option<(TaskRevision, Task)>> {
        let committed = store.commit_task(
            self.session_cache.session_id(),
            TaskFence::Turn(permit),
            now_ms,
            |active| {
                let task = active.as_mut().context("session has no active task")?;
                let previous_revision = task.revision.clone();
                let paused = match task.kind() {
                    TaskKind::Plan => {
                        task.update(now_ms, |draft| {
                            draft.apply_event(crate::task::TaskEvent::PlanGenerationFailed, now_ms)
                        })?;
                        None
                    }
                    TaskKind::Implement | TaskKind::Goal
                        if task.status() == TaskStatus::Running =>
                    {
                        task.pause(now_ms)?;
                        Some((previous_revision, task.clone()))
                    }
                    TaskKind::Implement | TaskKind::Goal => None,
                };
                Ok((paused, crate::history::TaskRecords::default()))
            },
        );
        match committed {
            Err(error) if matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_)) => {
                Ok(None)
            }
            result => result,
        }
    }

    /// Pause while the selected revision remains current.
    pub(crate) fn pause(
        &self,
        store: &mut HistoryStore,
        expected: &TaskRevision,
        now_ms: i64,
    ) -> Result<Task> {
        store.commit_task_change(
            self.session_cache.session_id(),
            Some(expected),
            now_ms,
            |active| {
                let task = active.as_mut().context("session has no active task")?;
                task.pause(now_ms)?;
                Ok(task.clone())
            },
        )
    }

    /// Submit a revision under the current task's acceptance policy.
    pub(crate) fn submit_execution_amendment(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        amendment: ExecutionAmendment<'_>,
        now_ms: i64,
    ) -> Result<(PlanExecutionRecord, bool)> {
        let ExecutionAmendment {
            mut record,
            plan,
            plan_files,
            exchange,
            scope,
            artifact,
            approval,
        } = amendment;
        self.update_with_records(store, permit, now_ms, |task| {
            let WorkflowSnapshot::Implement { execution } = &mut task.workflow else {
                crate::error::bail!("execution amendment requires the current execution task");
            };
            validate_execution_update(&execution.record, &record)?;
            let automatic = task.auto_accept_plan;
            task.submitted_approval = approval.filter(|_| automatic);
            record.append_lifecycle(
                ExchangeAnchor::capture(exchange),
                now_ms,
                PlanExecutionLifecycleEvent::Review {
                    title: "Plan revision awaiting review".into(),
                    revision: plan.model_revision,
                    state: record.state,
                },
            );
            execution.record = record.clone();
            let records = crate::history::TaskRecords {
                plan: vec![plan],
                plan_files: Some(plan_files),
                plan_amendment: Some(crate::history::PlanAmendmentHistory {
                    turn_id: scope.turn_id.as_str(),
                    artifact,
                    execution_id: record.id.clone(),
                    lifecycle: record
                        .lifecycle
                        .last()
                        .cloned()
                        .expect("appended review lifecycle"),
                }),
                exchange: Some(std::borrow::Cow::Borrowed(exchange)),
                ..Default::default()
            };
            Ok(((record, task.submitted_approval.is_some()), records))
        })
    }

    /// Create an isolated task store with a running goal.
    #[cfg(test)]
    pub(crate) fn test_goal() -> (tempfile::TempDir, HistoryStore, Arc<Self>) {
        let root = tempfile::tempdir().unwrap();
        let mut store = HistoryStore::open(root.path()).unwrap();
        let session = crate::session::SessionInfo {
            name: "Test".into(),
            provider: "mock".into(),
            provider_label: String::new(),
            model: "mock".into(),
            effort: String::new(),
            created_at_ms: 0,
            updated_at_ms: 0,
            ..crate::history::test::session("session", "workspace")
        };
        store.save_session(&session).unwrap();
        let tasks = Arc::new(
            Self::new(
                store.session_cache(&session.id).unwrap(),
                Default::default(),
            )
            .unwrap(),
        );
        tasks
            .start_test_task(
                &mut store,
                Task::goal("Finish".into(), Default::default(), 1),
                1,
            )
            .unwrap();
        (root, store, tasks)
    }

    /// Replace the fixture task under its current revision.
    #[cfg(test)]
    pub(crate) fn start_test_task(
        &self,
        store: &mut HistoryStore,
        next: Task,
        now_ms: i64,
    ) -> Result<Task> {
        let current = self.current()?;
        let fence = TaskFence::Revision(current.as_ref().map(|task| &task.revision));
        store.commit_task(self.session_cache.session_id(), fence, now_ms, |active| {
            let mut records = TaskRecords::default();
            let task = self.replace_task(active, next, now_ms, None, &mut records)?;
            Ok((task.clone(), records))
        })
    }

    /// Applies a task-specific mutation atomically against its admitted contract.
    fn mutate<Output>(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        now_ms: i64,
        change: impl FnOnce(&mut TaskSnapshot) -> Result<Output>,
    ) -> Result<Output> {
        self.update_with_records(store, permit, now_ms, |task| {
            Ok((change(task)?, TaskRecords::default()))
        })
    }

    /// Commit the task change, then publish its checkpoint as the command's state.
    fn commit_task_command<'exchange>(
        &self,
        store: &mut HistoryStore,
        context: TaskCommitContext<'_>,
        change: impl FnOnce(
            &mut Option<Task>,
        ) -> Result<(TaskCommandCheckpoint, TaskRecords<'exchange>)>,
    ) -> std::result::Result<TaskCommandCheckpoint, TaskCommandError> {
        store
            .commit_task_and_publish(
                self.session_cache.session_id(),
                context.permit.into(),
                context.now_ms,
                |active| {
                    let (checkpoint, records) = change(active)?;
                    let command = self.commands.stage_checkpoint(context.id, &checkpoint)?;
                    Ok(((checkpoint, command), records))
                },
                |(checkpoint, command)| {
                    command.publish();
                    checkpoint
                },
            )
            .map_err(task_commit_failure)
    }

    /// Start the next task and save the displaced task's outcome with it.
    fn replace_task<'task>(
        &self,
        active: &'task mut Option<Task>,
        next: Task,
        now_ms: i64,
        placement: Option<&TimelinePlacement>,
        records: &mut TaskRecords<'_>,
    ) -> Result<&'task Task> {
        let next = next.start(active.as_ref(), now_ms)?;
        let cancelled = cancelled_task_records(
            self.session_cache.session_id(),
            active.as_ref(),
            Some(&next),
            now_ms,
            placement,
        );
        records.event.extend(cancelled.event);
        records.plan.extend(cancelled.plan);
        records.execution.extend(cancelled.execution);
        Ok(active.insert(next))
    }

    fn apply_review(
        &self,
        active: &mut Option<Task>,
        task: ReviewTask,
        now_ms: i64,
        placement: Option<&TimelinePlacement>,
        records: &mut TaskRecords<'_>,
    ) -> Result<()> {
        match task {
            ReviewTask::KeepCurrent => {}
            ReviewTask::CancelPlan => {
                active.take().context("session has no active task")?;
            }
            ReviewTask::Revise(next) => {
                let current = active.as_ref().context("session has no active task")?;
                *active = Some(current.revise(next, now_ms)?);
            }
            ReviewTask::Start(next) => {
                self.replace_task(active, next, now_ms, placement, records)?;
            }
        }
        Ok(())
    }
}

/// Report whether an exchange's latest turn completed normally, the only outcome that may advance
/// planning or check setup. Running turns and other outcomes leave the plan where it stands.
pub(crate) fn latest_turn_completed_normally(exchange: &crate::session::Exchange) -> bool {
    exchange.turn.last().is_some_and(turn_completed_normally)
}

/// Check the outcome of the exact turn that supplied a task request.
pub(crate) fn turn_completed_normally(response: &forge_exchange::turn::Turn) -> bool {
    use forge_exchange::turn::{TurnOutcome, TurnState};

    match response.state() {
        TurnState::Finished {
            outcome:
                TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
                },
        } => true,
        TurnState::Running
        | TurnState::Finished {
            outcome:
                TurnOutcome::Interrupted
                | TurnOutcome::Unknown
                | TurnOutcome::Failed { .. }
                | TurnOutcome::Completed {
                    stop_reason:
                        forge_provider_api::turn::TurnEndReason::TokenLimit
                        | forge_provider_api::turn::TurnEndReason::RequestLimit
                        | forge_provider_api::turn::TurnEndReason::Refusal,
                },
        } => false,
    }
}

/// Keep the opening input of a runnable task as the command's checkpoint.
fn entry_checkpoint(task: &Task) -> Option<TaskCommandCheckpoint> {
    input_checkpoint(task, &task.pending_entry()?.id)
}

fn input_checkpoint(task: &Task, input: &TaskInputId) -> Option<TaskCommandCheckpoint> {
    task.status()
        .can_request_turn()
        .then(|| TaskCommandCheckpoint::InputPending {
            task: task.selection(),
            input: input.clone(),
        })
}

fn task_commit_failure(error: crate::HarnessError) -> TaskCommandError {
    if matches!(error.kind(), crate::HarnessError::StaleTaskError(_)) {
        return TaskCommandError::Changed;
    }
    task_write_error(error)
}

/// Preserve typed failures and distinguish an uncertified write from a rejected command.
fn task_write_error(error: crate::HarnessError) -> TaskCommandError {
    match error.into_kind() {
        crate::HarnessError::TaskCommandError(failure) => *failure,
        error
            if error.chain().any(|cause| {
                forge_history::is_storage_error(cause)
                    || cause.is::<CommandRecordError>()
                    || matches!(
                        cause.downcast_ref::<TaskCommandError>(),
                        Some(TaskCommandError::StateUnavailable)
                    )
            }) =>
        {
            TaskCommandError::StateUnavailable
        }
        error => TaskCommandError::RejectedBecause {
            reason: format!("{error:#}"),
        },
    }
}

/// Archive displaced live task work without changing completed history or a same-task phase transition.
fn cancelled_task_records(
    session_id: &str,
    previous: Option<&Task>,
    active: Option<&Task>,
    now_ms: i64,
    notice_placement: Option<&TimelinePlacement>,
) -> crate::history::TaskRecords<'static> {
    if let Some(task) = previous.filter(|previous| {
        !previous.status().terminal() && active.is_none_or(|current| current.id != previous.id)
    }) {
        let outcome = crate::task::TaskOutcome {
            id: task.id.clone(),
            kind: task.kind(),
            title: task.title().into(),
            state: crate::task::TaskOutcomeState::Cancelled,
            summary: if active.is_some() {
                "Task replaced"
            } else {
                "Task cleared"
            }
            .into(),
        };
        let placement = notice_placement
            .cloned()
            .unwrap_or_else(|| TimelinePlacement::session(session_id));
        task_outcome_records(placement, task, outcome, now_ms)
    } else {
        crate::history::TaskRecords::default()
    }
}

pub(super) fn task_outcome_records(
    placement: TimelinePlacement,
    task: &TaskSnapshot,
    outcome: crate::task::TaskOutcome,
    now_ms: i64,
) -> crate::history::TaskRecords<'static> {
    let session_id = placement.session_id();
    let terminal = outcome.state;
    let mut records = crate::history::TaskRecords {
        event: vec![crate::session::timeline::SessionEventRecord {
            id: format!("{session_id}:task-finished:{}", task.revision.as_str()),
            session_id: session_id.into(),
            placement,
            created_at_ms: now_ms,
            detail: crate::session::timeline::SessionEventKind::TaskFinished { outcome },
        }],
        ..Default::default()
    };
    match &task.workflow {
        WorkflowSnapshot::Plan { plan } => {
            let mut artifact = plan.artifact.clone();
            artifact.state = match terminal {
                crate::task::TaskOutcomeState::Complete => crate::plan::PlanState::Accepted,
                crate::task::TaskOutcomeState::Cancelled => crate::plan::PlanState::Cancelled,
            };
            artifact.updated_at_ms = now_ms;
            records.plan.push(artifact);
        }
        WorkflowSnapshot::Implement { execution } => {
            let mut record = execution.record.clone();
            record.state = match terminal {
                crate::task::TaskOutcomeState::Complete => PlanExecutionState::Complete,
                crate::task::TaskOutcomeState::Cancelled => PlanExecutionState::Cancelled,
            };
            record.completed_at_ms = Some(now_ms);
            records.execution.push(record);
        }
        WorkflowSnapshot::Goal { .. } => {}
    }
    records
}

/// Explain why a Goal or Execute task stopped continuing and what the user can do next.
///
/// The winbar only reads `blocked`, so the transcript row carries the cause: the model's own
/// report, the exchange allowance, or successive exchanges without workspace progress. Either
/// stop is recoverable: `/task resume` starts a new allowance and `/task clear` ends the task.
/// The status row names the same cause through [`crate::task::Task::blocked_cause`].
pub(super) fn blocked_notice(task: &TaskSnapshot, reported: Option<&str>) -> Option<String> {
    let label = match &task.workflow {
        WorkflowSnapshot::Goal { .. } => "Goal",
        WorkflowSnapshot::Implement { .. } => "Execution",
        WorkflowSnapshot::Plan { .. } => return None,
    };
    if task.status() != TaskStatus::Blocked {
        return None;
    }
    let cause = suspension_reason(&task.workflow, TaskStatus::Blocked).blocked_cause(reported)?;
    Some(format!(
        "{label} blocked: {cause}. Run /task resume to continue with a new allowance, or /task clear to end it."
    ))
}

#[cfg(test)]
mod tests;
