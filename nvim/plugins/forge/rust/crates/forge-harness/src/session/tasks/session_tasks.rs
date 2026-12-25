use std::sync::Arc;

use crate::error::{Context, Result, ensure};
use crate::task::progress::{exchange_progress_record, goal_request_record, question_gate_record};
use crate::task::{TaskSnapshot, suspension_reason};
use crate::session::{
    command::TaskCommandError,
    command_records::{CommandRecordError, CommandRecords, PendingCommandState},
};

use crate::{
    history::{
        HistoryStore, TaskFence, TaskRecords,
        session_cache::{RuntimeSnapshot, SessionCache},
    },
    session::goals::GoalState,
    plan::PlanExecutionState,
    session::timeline::TimelinePlacement,
};

use super::{ReviewTask, ReviewedPlan};
use crate::task::{
    Task, TaskFollowUp, TaskInputId, TaskKind, TaskPermit, TaskInputKind,
    TaskReceiptPermit, TaskRevision, TaskStatus, WorkflowSnapshot,
};

/// Command and task revision written together in one transaction.
pub(crate) struct TaskCommitContext<'command> {
    pub id: &'command crate::session::command::CommandId,
    pub permit: Option<&'command TaskPermit>,
    pub now_ms: i64,
    pub notice_placement: Option<&'command TimelinePlacement>,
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

    /// Commit a task observation and dependent artifacts while its working document stays fixed.
    pub(crate) fn apply_with_plan_document(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        document: crate::plan::WorkingDocumentGuard<'_>,
        event: crate::task::TaskEvent,
        records: crate::history::TaskRecords<'_>,
        now_ms: i64,
    ) -> Result<()> {
        store.commit_task_document(
            self.session_cache.session_id(),
            permit,
            now_ms,
            document,
            |active| {
                let task = active.as_mut().context("session has no active task")?;
                task.update(now_ms, |draft| {
                    draft.apply_event(event, now_ms)?;
                    Ok(((), records))
                })
            },
        )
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

    /// Write the plan file only while its task revision remains current.
    ///
    /// Perform rendering before this call. The closure may perform the short file CAS, but
    /// must not await or mutate task storage because task commits acquire the same gate.
    pub(crate) fn write_plan_if_current<Output>(
        &self,
        permit: &TaskPermit,
        write: impl FnOnce() -> Result<Output>,
    ) -> Result<Output> {
        self.session_cache.with_task_mutation(|| {
            permit.validate(self.session_cache.runtime()?.active_task.as_ref())?;
            write()
        })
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
                !matches!(
                    plan.state,
                    crate::plan::PlanState::Cancelled
                        | crate::plan::PlanState::Rejected
                ) && !keeps(plan.created_at_ms)
            })
            .collect::<Vec<_>>();
        let rollback = store.prepare_rollback(replacement, roots)?;
        store
            .commit_task(self.session_cache.session_id(), TaskFence::Revision(expected), now_ms, |active| {
                let kept_status = active
                    .as_ref()
                    .filter(|task| !task.status().terminal() && keeps(task.created_at_ms))
                    .map(Task::status);
                let mut records = if let Some(status) = kept_status {
                    if status == TaskStatus::Running {
                        active.as_mut().context("session has no active task")?.pause(now_ms)?;
                    }
                    crate::history::TaskRecords::default()
                } else {
                    let mut records =
                        cancelled_task_records(self.session_cache.session_id(), active.as_ref(), None, now_ms, None);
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

    #[cfg(test)]
    pub(crate) fn update<Output>(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        now_ms: i64,
        change: impl FnOnce(&mut crate::task::TaskSnapshot) -> Result<Output>,
    ) -> Result<Output> {
        self.mutate(store, permit, now_ms, change)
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

    /// Retain a required answer gate on the task that owns the exchange.
    pub(crate) fn question_gate_record(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        exchange_id: &str,
        now_ms: i64,
    ) -> Result<()> {
        self.mutate(store, permit, now_ms, |task| {
            question_gate_record(task, exchange_id);
            Ok(())
        })
    }

    /// Record why the implementation could not finish while its exchange is active.
    pub(crate) fn phase_refusal_record(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        exchange_id: &str,
        now_ms: i64,
        reason: &str,
    ) -> Result<()> {
        if self.current()?.as_ref().is_some_and(|task| {
            task.kind() == TaskKind::Implement
                && permit.validate(Some(task)).is_ok()
                && task.owns_exchange_progress(exchange_id)
        }) {
            self.mutate(store, permit, now_ms, |task| {
                exchange_progress_record(task, exchange_id, false, Some(reason));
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
        store
            .commit_task(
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

    /// Admit a task operation without a provider turn.
    #[cfg(test)]
    pub(crate) fn admit(&self, kind: TaskKind) -> Result<TaskPermit> {
        let task = self.current()?.context("session has no active task")?;
        ensure!(
            task.entry_accepted(),
            "task entry has not been acknowledged by the provider"
        );
        ensure!(
            task.kind() == kind,
            "operation does not belong to the active task"
        );
        ensure!(
            matches!(task.status(), TaskStatus::Running | TaskStatus::Waiting),
            "active task does not currently admit control operations"
        );
        Ok(task.permit())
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
        receipt: Option<&TaskReceiptPermit>,
        now_ms: i64,
    ) -> Result<bool> {
        let current = if let Some(receipt) = receipt {
            let Some(task) = self.current()?.filter(|task| receipt.is_for_task(task)) else {
                return Ok(false);
            };
            Some(task)
        } else {
            None
        };
        let permit = receipt
            .zip(current.as_ref())
            .and_then(|(receipt, task)| receipt.turn_permit(task));
        let revision = current.as_ref().map_or(revision, |task| &task.revision);
        let fence = permit
            .as_ref()
            .map_or(TaskFence::Revision(Some(revision)), TaskFence::Turn);
        match store.commit_task(self.session_cache.session_id(), fence, now_ms, |active| {
            let task = active.as_mut().context("session has no active task")?;
            let accepted = task.edit(|task| {
                Ok(task.acknowledge_input(kind, id, now_ms, receipt.is_some()))
            })?;
            Ok((accepted, TaskRecords::default()))
        }) {
            Err(error) if matches!(error.kind(), crate::HarnessError::StaleTaskError(_)) => Ok(false),
            result => result,
        }
    }

    /// Retain one turn's progress and any goal request until its exchange closes.
    #[expect(clippy::too_many_arguments, reason = "Commit turn evidence under one task fence.")]
    pub(crate) fn record_task_turn(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        exchange: &crate::session::Exchange,
        workspace_changed: bool,
        goal_request: Option<&crate::session::goals::GoalRequest>,
        workspace: Option<(&crate::session::checkpoints::CheckpointRecord, Option<&str>)>,
        now_ms: i64,
    ) -> Result<Option<crate::task::GoalSnapshot>> {
        let completed_turn = crate::task::TaskTurnId {
            exchange_ordinal: exchange.ordinal,
            turn_ordinal: exchange.turn.len(),
        };
        let checkpoint_identity = workspace
            .map(|(checkpoint, _)| store.checkpoint_identity(checkpoint))
            .transpose()?;
        store
            .commit_task(self.session_cache.session_id(), TaskFence::Turn(permit), now_ms, |active| {
                let current = active.as_ref().context("session has no active task")?;
                ensure!(
                    current.entry_accepted(),
                    "task entry has not been acknowledged by the provider"
                );
                if current
                    .last_recorded_turn
                    .as_ref()
                    .is_some_and(|last| last >= &completed_turn)
                {
                    return Ok((None, crate::history::TaskRecords::default()));
                }

                let kind = current.kind();
                let mut task = current.draft();
                if let Some((_, previous_id)) = workspace {
                    let WorkflowSnapshot::Goal { goal } = &mut task.workflow else {
                        crate::error::bail!("workspace evidence requires a Goal task");
                    };
                    ensure!(
                        goal.workspace_checkpoint.as_deref() == previous_id,
                        "goal workspace baseline changed during capture"
                    );
                    goal.workspace_checkpoint = checkpoint_identity;
                }
                exchange_progress_record(
                    &mut task,
                    &exchange.id,
                    workspace_changed,
                    goal_request.and_then(|goal_request| goal_request.refusal.as_deref()),
                );
                if let Some(goal_request) = goal_request {
                    goal_request_record(&mut task, &completed_turn, goal_request);
                }
                let goal = goal_view(&task)?;
                task.record_update(current, now_ms);
                task.last_recorded_turn = Some(completed_turn);

                let mut records = crate::history::TaskRecords::default();
                if task.status().terminal() {
                    let completed = task.status() == TaskStatus::Completed;
                    let outcome = crate::task::TaskOutcome {
                        id: task.id.clone(),
                        kind,
                        title: task.title().into(),
                        state: if completed {
                            crate::task::TaskOutcomeState::Complete
                        } else {
                            crate::task::TaskOutcomeState::Cancelled
                        },
                        summary: if completed {
                            "Task completed".into()
                        } else {
                            "Task cleared".into()
                        },
                    };
                    // Older saved workflows can still contain a terminal active task.
                    records =
                        task_outcome_records(TimelinePlacement::exchange(exchange), &task, outcome, now_ms);
                    *active = None;
                } else {
                    *active = Some(Task::try_from(task)?);
                }
                if let Some((checkpoint, _)) = workspace {
                    records.checkpoint.push(checkpoint.clone());
                }
                Ok((Some(goal), records))
            })
    }

    /// Retain planning progress until the exchange closes.
    pub(crate) fn retain_plan_progress(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        exchange: &crate::session::Exchange,
        progressed: bool,
        now_ms: i64,
    ) -> Result<()> {
        let completed = crate::task::TaskTurnId {
            exchange_ordinal: exchange.ordinal,
            turn_ordinal: exchange.turn.len(),
        };
        store.commit_task(self.session_cache.session_id(), TaskFence::Turn(permit), now_ms, |active| {
            let task = active.as_mut().context("session has no active task")?;
            if task.kind() == TaskKind::Plan
                && task.entry_accepted()
                && task
                    .last_recorded_turn
                    .as_ref()
                    .is_none_or(|last| last < &completed)
            {
                task.edit(|task| {
                    exchange_progress_record(task, &exchange.id, progressed, None);
                    task.last_recorded_turn = Some(completed);
                    task.updated_at_ms = now_ms;
                    Ok(())
                })?;
            }
            Ok(((), crate::history::TaskRecords::default()))
        })
    }

    /// Save a pause, clear, or approval policy change with its command result.
    pub(crate) fn save_local_change(
        &self,
        store: &mut HistoryStore,
        id: &crate::session::command::CommandId,
        command: &crate::session::command::TaskCommand,
        permit: &TaskPermit,
        now_ms: i64,
        notice_placement: Option<&TimelinePlacement>,
    ) -> std::result::Result<crate::session::command::TaskCommandOutcome, TaskCommandError> {
        use crate::session::command::{TaskCommand, TaskCommandOutcome};
        let committed = self.commit_task_command(store, TaskFence::Turn(permit), now_ms, |active| {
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
                    task.pause(now_ms)?;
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
                    task.set_auto_accept(policy.enabled, now_ms)?;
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
                | TaskCommand::ForkPlan(_)
                | TaskCommand::Replan(_) => {
                    unreachable!("only pause, clear and automatic acceptance are local controls")
                }
            };
            let records = cancelled_task_records(
                self.session_cache.session_id(),
                previous.as_ref(),
                active.as_ref(),
                now_ms,
                notice_placement,
            );
            let command = self.commands.stage_task_result(id, outcome.clone())?;
            Ok((outcome, records, command))
        });
        committed
            .map_err(task_commit_failure)
    }

    /// Confirm the requested plan is already open without changing its task or questions.
    pub(crate) fn confirm_open_plan(
        &self,
        store: &mut HistoryStore,
        id: &crate::session::command::CommandId,
        permit: &TaskPermit,
        source: &crate::session::command::PlanSelection,
        now_ms: i64,
    ) -> std::result::Result<crate::session::command::TaskCommandOutcome, TaskCommandError> {
        use crate::session::command::{PlanSourceGuard, TaskCommandOutcome};
        source.validate_attachment()?;
        self
            .commit_task_command(store, TaskFence::Turn(permit), now_ms, |active| {
                let task = active.as_ref().ok_or(TaskCommandError::MissingTask)?;
                let WorkflowSnapshot::Plan { plan } = &task.workflow else {
                    return Err(TaskCommandError::Changed.into());
                };
                source.validate(&plan.artifact)?;
                let selected = task.selection();
                let outcome = TaskCommandOutcome::Attached {
                    task: selected.clone(),
                    plan: source.id().clone(),
                };
                let records = crate::history::TaskRecords {
                    source_plan: Some(PlanSourceGuard::Working(source.clone())),
                    ..Default::default()
                };
                let command = self.commands.stage_attachment(id, selected, source)?;
                Ok((outcome, records, command))
            })
            .map_err(task_commit_failure_with_conflict)
    }

    /// Start the task and record its first input, or open its plan while it waits for a decision.
    pub(crate) fn start_task(
        &self,
        store: &mut HistoryStore,
        context: TaskCommitContext<'_>,
        task: Task,
        source: Option<crate::session::command::PlanSourceGuard>,
    ) -> std::result::Result<crate::session::command::TaskCommandCheckpoint, TaskCommandError> {
        let TaskCommitContext { id, permit, now_ms, notice_placement } = context;
        use crate::session::command::{
            PlanSourceGuard, TaskCommandCheckpoint, TaskCommandOutcome,
        };
        let commit = |active: &mut Option<Task>| -> Result<_> {
            let mut records = TaskRecords { source_plan: source, ..Default::default() };
            let task = self.replace_task(active, task, now_ms, notice_placement, &mut records)?;
            let selected = task.selection();
            if task.status().can_request_turn() && let Some(entry) = task.pending_entry() {
                let input = entry.id.clone();
                let command = self.commands.stage_task_input(
                    id, selected.clone(), input.clone(), task.kind(), records.source_plan.as_ref(),
                )?;
                return Ok((TaskCommandCheckpoint::InputPending { task: selected, input }, records, command));
            }
            let waiting = task.plan_awaiting_decision().ok_or(TaskCommandError::CommandUnavailable)?;
            let Some(PlanSourceGuard::Working(source)) = &records.source_plan else {
                return Err(TaskCommandError::IdentityConflict.into());
            };
            if source.id().as_str() != waiting.id {
                return Err(TaskCommandError::IdentityConflict.into());
            }
            let command = self.commands.stage_attachment(id, selected.clone(), source)?;
            let outcome = TaskCommandOutcome::Attached { task: selected, plan: source.id().clone() };
            Ok((TaskCommandCheckpoint::Finished { outcome: Box::new(outcome) }, records, command))
        };
        self.commit_task_command(store, permit.into(), now_ms, commit)
            .map_err(task_commit_failure_with_conflict)
    }

    /// Commit captured execution records and their finite result or input checkpoint atomically.
    pub(crate) fn commit_plan_execution(
        &self,
        store: &mut HistoryStore,
        context: TaskCommitContext<'_>,
        selection: &crate::session::command::PlanExecutionSelection,
        prepared: ReviewedPlan,
        question_set: Option<crate::session::command::PlanQuestionSetSelection>,
    ) -> std::result::Result<crate::session::command::TaskCommandCheckpoint, TaskCommandError> {
        let TaskCommitContext {
            id,
            permit,
            now_ms,
            notice_placement,
        } = context;
        use crate::session::command::{
            PlanSourceGuard, TaskCommandCheckpoint, TaskCommandOutcome,
        };
        let ReviewedPlan { task, mut records } = prepared;
        records.source_plan = Some(PlanSourceGuard::Working(selection.source().clone()));
        let commit = |active: &mut Option<Task>| -> crate::error::Result<_> {
            self.apply_review(active, task, now_ms, notice_placement, &mut records)?;
            let (checkpoint, command) = if let Some(question_set) = question_set {
                let selected = active
                    .as_ref()
                    .filter(|task| task.plan_id() == Some(selection.source().id().as_str()))
                    .map(Task::selection);
                let outcome = TaskCommandOutcome::AwaitingInput {
                    task: selected,
                    source: selection.source().clone(),
                    question_set,
                };
                let command = self.commands.stage_task_result(id, outcome.clone())?;
                (TaskCommandCheckpoint::Finished { outcome: Box::new(outcome) }, command)
            } else {
                let task = active.as_ref().ok_or(TaskCommandError::MissingTask)?;
                let selected = task.selection();
                if task.status().can_request_turn() && let Some(entry) = task.pending_entry() {
                    let input = entry.id.clone();
                    let command = self.commands.stage_task_input(
                        id, selected.clone(), input.clone(), task.kind(), records.source_plan.as_ref(),
                    )?;
                    (TaskCommandCheckpoint::InputPending { task: selected, input }, command)
                } else {
                    let outcome = TaskCommandOutcome::ExecutionUpdated {
                        task: selected,
                        source: selection.source().clone(),
                    };
                    let command = self.commands.stage_task_result(id, outcome.clone())?;
                    (TaskCommandCheckpoint::Finished { outcome: Box::new(outcome) }, command)
                }
            };
            Ok((checkpoint, records, command))
        };
        self.commit_task_command(store, permit.into(), now_ms, commit)
            .map_err(task_commit_failure_with_conflict)
    }

    /// Commit a plan review with its task checkpoint and captured source guard.
    pub(crate) fn commit_plan_review(
        &self,
        store: &mut HistoryStore,
        context: TaskCommitContext<'_>,
        intent: &crate::session::command::TaskCommand,
        prepared: ReviewedPlan,
    ) -> std::result::Result<crate::session::command::TaskCommandCheckpoint, TaskCommandError> {
        let TaskCommitContext {
            id,
            permit,
            now_ms,
            notice_placement,
        } = context;
        use crate::session::command::{
            TaskCommand, TaskCommandCheckpoint, TaskCommandOutcome,
        };
        let ReviewedPlan { task, mut records } = prepared;
        records.source_plan = intent.plan_source();
        let commit = |active: &mut Option<Task>| -> crate::error::Result<_> {
            let cancelled_other_plan =
                matches!((intent, &task), (TaskCommand::CancelPlan(_), ReviewTask::KeepCurrent));
            self.apply_review(active, task, now_ms, notice_placement, &mut records)?;
            let task = active.as_ref();
            if matches!(
                intent,
                TaskCommand::RequestPlanChanges(_)
            ) && let Some(task) = task
                && task.status().can_request_turn()
            {
                let input = task
                    .pending_entry()
                    .map(|entry| entry.id.clone())
                    .or_else(|| {
                        task.pending_follow_up()
                            .map(|(_, input)| input.id.clone())
                    });
                if let Some(input) = input {
                    let selected = task.selection();
                    let command = self.commands.stage_task_input(
                        id,
                        selected.clone(),
                        input.clone(),
                        task.kind(),
                        records.source_plan.as_ref(),
                    )?;
                    return Ok((
                        TaskCommandCheckpoint::InputPending {
                            task: selected,
                            input,
                        },
                        records,
                        command,
                    ));
                }
            }
            let outcome = match intent {
                TaskCommand::EditPlan(request) => {
                    let plan = records
                        .plan
                        .iter()
                        .find(|plan| plan.id == request.source().id().as_str())
                        .cloned()
                        .ok_or(TaskCommandError::StateUnavailable)?;
                    TaskCommandOutcome::PlanEdited {
                        source: crate::session::command::PlanSelection::capture(&plan)?,
                        plan: Box::new(plan),
                        task: task
                            .filter(|task| task.plan_id() == Some(request.source().id().as_str()))
                            .map(Task::selection),
                    }
                }
                TaskCommand::RequestPlanChanges(request) => {
                    TaskCommandOutcome::PlanChangesRequested {
                        source: request.source().clone(),
                        task: task.map(Task::selection),
                    }
                }
                TaskCommand::CancelPlan(request) => TaskCommandOutcome::PlanCancelled {
                    source: request.source().clone(),
                    task: if cancelled_other_plan {
                        None
                    } else {
                        task.map(Task::selection)
                    },
                },
                _ => return Err(TaskCommandError::IdentityConflict.into()),
            };
            let command = self.commands.stage_task_result(id, outcome.clone())?;
            Ok((
                TaskCommandCheckpoint::Finished {
                    outcome: Box::new(outcome),
                },
                records,
                command,
            ))
        };
        self.commit_task_command(store, permit.into(), now_ms, commit)
            .map_err(task_commit_failure)
    }

    /// Resume the selected task and reserve its next input when ready to run.
    pub(crate) fn resume(
        &self,
        store: &mut HistoryStore,
        id: &crate::session::command::CommandId,
        permit: &TaskPermit,
        request: &crate::session::command::TaskResumeRequest,
        now_ms: i64,
    ) -> std::result::Result<crate::session::command::TaskCommandCheckpoint, TaskCommandError> {
        use crate::session::command::{TaskCommandCheckpoint, TaskCommandOutcome};
        self
            .commit_task_command(store, TaskFence::Turn(permit), now_ms, |active| {
                let task = active.as_mut().ok_or(TaskCommandError::MissingTask)?;
                if !task.status().can_resume()
                    && let WorkflowSnapshot::Plan { plan } = &task.workflow
                    && let Some(questions) = plan.artifact.review_questions().filter(|questions| questions.has_pending_decisions())
                {
                    return Err(TaskCommandError::AwaitingAnswer {
                        question_set: questions.question_set.id.clone(),
                    }.into());
                }
                let input = task.resume_input(request.message.as_deref(), request.extra_message.as_deref());
                task.resume(input, now_ms)?;
                let selected = task.selection();
                let (checkpoint, command) =
                    if task.status().can_request_turn() && let Some(entry) = task.pending_entry() {
                        let input = entry.id.clone();
                        let command = self.commands.stage_task_input(
                            id, selected.clone(), input.clone(), task.kind(), None,
                        )?;
                        (TaskCommandCheckpoint::InputPending { task: selected, input }, command)
                    } else {
                        let outcome = TaskCommandOutcome::Resumed { task: selected };
                        let command = self.commands.stage_task_result(id, outcome.clone())?;
                        (TaskCommandCheckpoint::Finished { outcome: Box::new(outcome) }, command)
                    };
                Ok((checkpoint, TaskRecords::default(), command))
            })
            .map_err(task_commit_failure)
    }

    /// Save the selected workflow and reserve its next input together.
    pub(crate) fn reserve_workflow_input(
        &self,
        store: &mut HistoryStore,
        context: TaskCommitContext<'_>,
        request: &crate::session::command::ResumeWorkflowRequest,
        next_task: Option<Task>,
        mut records: TaskRecords<'static>,
        instruction: forge_provider_api::forge::TurnInput,
    ) -> std::result::Result<crate::session::command::TaskCommandCheckpoint, TaskCommandError> {
        let TaskCommitContext {
            id, permit, now_ms, ..
        } = context;
        use crate::session::command::{InputId, TaskCommandCheckpoint};
        records.workflow = Some(request.target.clone());
        records.clears_waiting_questions = request.target.question_exchange().is_some();
        let commit = |active: &mut Option<Task>| -> crate::error::Result<_> {
            if let Some(next) = next_task {
                let current = active.as_ref().ok_or(TaskCommandError::MissingTask)?;
                *active = Some(current.revise(next, now_ms)?);
            }
            let selected = active.as_ref().map(Task::selection);
            let (input, question) = match active.as_ref() {
                Some(task) => {
                    let (_, follow_up) = task
                        .pending_follow_up()
                        .ok_or(TaskCommandError::CommandUnavailable)?;
                    (InputId::from(&follow_up.id), None)
                }
                None => {
                    let exchange = request.target.question_exchange()
                        .ok_or(TaskCommandError::IdentityConflict)?;
                    let input = InputId::fresh();
                    use crate::session::input::{InputDraft, InputIntent, InputKind, InputMessage};
                    let question = InputMessage::queued(InputDraft {
                        id: input.clone(),
                        text: instruction.label(),
                        kind: InputKind::ResumeQuestions { exchange: exchange.clone() },
                        attachments: Vec::new(),
                        config: None,
                        intent: InputIntent::Auto,
                    }).with_turn(instruction);
                    (input, Some(question))
                }
            };
            let command = self.commands.stage_workflow_input(
                id,
                selected.clone(),
                input.clone(),
                question,
            )?;
            Ok((
                TaskCommandCheckpoint::WorkflowInputPending {
                    task: selected,
                    input,
                },
                records,
                command,
            ))
        };
        self.commit_task_command(store, permit.into(), now_ms, commit)
            .map_err(task_commit_failure)
    }

    /// Save the pending questions when the workflow still needs an answer.
    pub(crate) fn commit_question_wait(
        &self,
        store: &mut HistoryStore,
        id: &crate::session::command::CommandId,
        request: &crate::session::command::ResumeWorkflowRequest,
        permit: Option<&TaskPermit>,
        questions: crate::session::command::PlanQuestionSetSelection,
        now_ms: i64,
    ) -> std::result::Result<crate::session::command::TaskCommandOutcome, TaskCommandError> {
        use crate::session::command::{TaskCommandOutcome};
        let commit = |active: &mut Option<Task>| -> crate::error::Result<_> {
            let outcome = TaskCommandOutcome::WorkflowAwaitingInput {
                task: active.as_ref().map(Task::selection),
                question_set: questions,
            };
            Ok((
                outcome.clone(),
                crate::history::TaskRecords {
                    workflow: Some(request.target.clone()),
                    ..Default::default()
                },
                self.commands.stage_task_result(id, outcome)?,
            ))
        };
        self.commit_task_command(store, permit.into(), now_ms, commit)
            .map_err(task_write_error)
    }

    fn commit_task_command<'exchange, Output>(
        &self,
        store: &mut HistoryStore,
        fence: TaskFence<'_>,
        now_ms: i64,
        change: impl FnOnce(&mut Option<Task>) -> Result<(Output, TaskRecords<'exchange>, PendingCommandState)>,
    ) -> Result<Output> {
        store.commit_task_and_publish(
            self.session_cache.session_id(),
            fence,
            now_ms,
            |active| {
                let (output, records, command) = change(active)?;
                Ok(((output, command), records))
            },
            |(output, command)| {
                command.publish();
                output
            },
        )
    }

    /// Apply a turn failure while its task revision is still current.
    pub(crate) fn record_exchange_failure(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        now_ms: i64,
    ) -> Result<Option<(TaskRevision, Task)>> {
        let committed = store.commit_task(self.session_cache.session_id(), TaskFence::Turn(permit), now_ms, |active| {
            let task = active.as_mut().context("session has no active task")?;
            let previous_revision = task.revision.clone();
            let paused = match task.kind() {
                TaskKind::Plan => {
                    task.update(now_ms, |draft| {
                        draft.apply_event(crate::task::TaskEvent::PlanGenerationFailed, now_ms)
                    })?;
                    None
                }
                TaskKind::Implement | TaskKind::Goal if task.status() == TaskStatus::Running => {
                    task.pause(now_ms)?;
                    Some((previous_revision, task.clone()))
                }
                TaskKind::Implement | TaskKind::Goal => None,
            };
            Ok((paused, crate::history::TaskRecords::default()))
        });
        match committed {
            Err(error) if matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_)) => Ok(None),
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
        store.commit_task_change(self.session_cache.session_id(), Some(expected), now_ms, |active| {
            let task = active.as_mut().context("session has no active task")?;
            task.pause(now_ms)?;
            Ok(task.clone())
        })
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
        let cancelled =
            cancelled_task_records(self.session_cache.session_id(), active.as_ref(), Some(&next), now_ms, placement);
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
        error if error.chain().any(|cause| {
            forge_history::is_storage_error(cause)
                || cause.is::<CommandRecordError>()
                || matches!(
                    cause.downcast_ref::<TaskCommandError>(),
                    Some(TaskCommandError::StateUnavailable)
                )
        }) => TaskCommandError::StateUnavailable,
        error => TaskCommandError::RejectedBecause {
            reason: format!("{error:#}"),
        },
    }
}

fn task_commit_failure_with_conflict(error: crate::HarnessError) -> TaskCommandError {
    if matches!(
        error.kind(),
        crate::HarnessError::CommandRecordError(error)
            if matches!(error.as_ref(), CommandRecordError::IdentityConflict)
    ) {
        return TaskCommandError::IdentityConflict;
    }
    task_commit_failure(error)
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
                crate::task::TaskOutcomeState::Cancelled => {
                    crate::plan::PlanState::Cancelled
                }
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
pub(super) fn blocked_notice(
    task: &TaskSnapshot,
    decision: crate::session::goals::GoalDecision,
    goal_request: Option<&crate::session::goals::GoalRequest>,
) -> Option<String> {
    let label = match &task.workflow {
        WorkflowSnapshot::Goal { .. } => "Goal",
        WorkflowSnapshot::Implement { .. } => "Execution",
        WorkflowSnapshot::Plan { .. } => return None,
    };
    if !matches!(
        decision,
        crate::session::goals::GoalDecision::Blocked
            | crate::session::goals::GoalDecision::Stalled
    ) {
        return None;
    }
    let cause = suspension_reason(&task.workflow, TaskStatus::Blocked)
        .blocked_cause(goal_request.map(|goal_request| goal_request.message.as_str()))?;
    Some(format!(
        "{label} blocked: {cause}. Run /task resume to continue with a new allowance, or /task clear to end it."
    ))
}

pub(super) fn goal_view(task: &TaskSnapshot) -> Result<crate::task::GoalSnapshot> {
    Ok(match &task.workflow {
        WorkflowSnapshot::Goal { goal } => goal.clone(),
        WorkflowSnapshot::Implement { execution } => crate::task::GoalSnapshot {
            objective: execution.title.clone(),
            state: match execution.record.state {
                PlanExecutionState::Active => GoalState::Active,
                PlanExecutionState::Paused => GoalState::Paused,
                PlanExecutionState::Blocked => GoalState::Blocked,
                PlanExecutionState::Stalled => GoalState::Stalled,
                PlanExecutionState::Complete => GoalState::Complete,
                PlanExecutionState::Cancelled => GoalState::Cleared,
            },
            budget: execution.budget.clone(),
            workspace_checkpoint: execution.record.workspace_checkpoint.clone(),
            reported_status: None,
        },
        WorkflowSnapshot::Plan { .. } => {
            crate::error::bail!("goal evidence requires Goal or Execute")
        }
    })
}

#[cfg(test)]
mod tests;
