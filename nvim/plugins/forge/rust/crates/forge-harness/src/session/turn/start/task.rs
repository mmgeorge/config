//! Configure task entries and attach plan evidence to a turn.

use crate::error::{Context, Result};
use crate::session::{
    ExchangeAdmission, ExchangeOpening, Session, TurnTarget,
    command::ExecutionPolicyChange,
    input::InputKind,
    planning::{PlanPrompt, PlanState},
    provider::{PromptMode, ProviderInput, ProviderModel},
    tasks::{Task, TaskEvent, WorkflowSnapshot},
};
use crate::settings::ValidatedModelSelection;

use super::{StartStep, StagedTurn, TurnStart};
use super::super::{ForegroundAction, ForegroundJob, TurnPublication};

/// Preserve the task and document evidence used when a planning turn finishes.
pub(crate) struct PlanningContext {
    pub(crate) plan_id: String,
    pub(crate) permit: crate::session::tasks::TaskPermit,
    pub(crate) before_version: u64,
    pub(crate) discussion: bool,
    /// True when the turn configures project checks before planning can start.
    pub(crate) configures_checks: bool,
}

impl Session {
    /// Apply an execution entry's model and approval settings before staging its prompt.
    pub(super) fn prepare_task_entry(
        &mut self,
        start: &mut TurnStart,
    ) -> Result<Option<ForegroundAction>> {
        let Some(task) = self.tasks.current()? else {
            return Ok(None);
        };
        let record = start
            .input_submission
            .as_ref()
            .map(|submission| submission.record())
            .transpose()?;
        let input_id = record.as_ref().and_then(|record| record.input_message_id.as_deref());
        let Some(settings) = task
            .entry
            .as_ref()
            .filter(|entry| {
                input_id == Some(entry.id.as_str())
                    || matches!(&start.kind, InputKind::TaskEntry { id, .. } if id == &entry.id)
            })
            .and_then(|entry| entry.execution.as_ref())
        else {
            return Ok(None);
        };

        // Revalidate the exact entry after each catalog or permission job.
        let (permit, saved) = start
            .task_entry_settings
            .get_or_insert_with(|| (task.permit(), settings.clone()));
        permit.validate(Some(&task))?;
        crate::error::ensure!(&*saved == settings, "task entry settings changed");
        if settings.executor.enabled && start.task_model_selection.is_none() {
            crate::error::ensure!(
                self.capability.model_selection,
                "current provider does not support model selection"
            );
            let job = self.prepare_model_catalog()?;
            start.phase = StartStep::TaskCatalog;
            return Ok(Some(ForegroundAction::Run(ForegroundJob::QuestionCatalog(
                Box::new(job),
            ))));
        }
        // The review answer governs the whole task, including later turns and Verify.
        if self.info.approval_mode != settings.approval_mode {
            let captured = self.prepare_permission_configuration(ExecutionPolicyChange::SetApproval {
                mode: settings.approval_mode,
            })?;
            let updates = self.commit_permission_configuration(captured)?;
            start.phase = StartStep::PermissionPublishing;
            return Ok(Some(ForegroundAction::Run(
                ForegroundJob::Publish(TurnPublication::Permission, updates),
            )));
        }
        start.executor_model = if settings.executor.enabled {
            Some(
                start
                    .task_model_selection
                    .take()
                    .context("executor model selection is not prepared")?,
            )
        } else {
            None
        };
        self.tasks.apply(&mut self.store, permit, TaskEvent::EntryReady, self.clock.now_ms())?;
        start.task_entry_settings = None;
        Ok(None)
    }

    /// Validate the configured executor against the catalog of the current provider.
    pub(super) fn select_executor_model(
        &self,
        start: &mut TurnStart,
        models: Option<Vec<ProviderModel>>,
    ) -> Result<()> {
        let models = models.context("provider does not support model selection")?;
        let (permit, settings) = start
            .task_entry_settings
            .as_ref()
            .context("task entry settings are missing")?;
        permit.validate(self.tasks.current()?.as_ref())?;
        start.task_model_selection = Some(ValidatedModelSelection::executor(
            &settings.executor,
            self.info.service_tier,
            &self.capability,
            &models,
        )?);
        Ok(())
    }

    /// Open a task entry or continuation only while its queued revision is current.
    pub(super) fn stage_task_input(
        &mut self,
        start: &mut TurnStart,
    ) -> Result<Option<StagedTurn>> {
        let (revision, mut opening, is_entry) = match &start.kind {
            InputKind::TaskEntry { revision, start, .. } => (
                revision,
                start.as_ref().map_or_else(
                    || ExchangeOpening::task_continuation("The task was resumed"),
                    |start| ExchangeOpening::TaskStarted { start: start.clone() },
                ),
                true,
            ),
            InputKind::TaskContinuation { revision, reason, .. } => (
                revision,
                ExchangeOpening::task_continuation(reason.clone()),
                false,
            ),
            _ => return Ok(None),
        };
        let task = self.tasks.current()?.context("task input was cleared before dispatch")?;
        crate::error::ensure!(
            &task.revision == revision,
            "task input was replaced before dispatch"
        );
        let entry = task.entry.as_ref().filter(|_| is_entry);
        // Name an explicit review decision in the transcript.
        if let Some(entry) = entry
            && matches!(&opening, ExchangeOpening::TaskContinuation { .. })
            && PlanPrompt::is_review_decision(&entry.instruction)
        {
            opening = ExchangeOpening::task_continuation(entry.instruction.label());
        }
        let text = start.text.clone();
        let mut exchange = ExchangeAdmission::chat(text.clone());
        exchange.opening = opening;
        if entry.is_some_and(|entry| PlanPrompt::is_revision_request(&entry.instruction)) {
            let plan_id = match &task.workflow {
                WorkflowSnapshot::Plan { plan } => &plan.artifact.id,
                WorkflowSnapshot::Implement { execution } => &execution.record.plan_id,
                WorkflowSnapshot::Goal { .. } => crate::error::bail!("revision entry requires a plan"),
            };
            exchange.plan_event_id = self
                .store
                .unanchored_revision_request(&self.info.id, plan_id)?;
        }
        let mode = self.task_input_mode(&task, start);
        start.planning = self.planning_context(&task, mode)?;
        // The queue text is only a label. Use the exact typed input captured for this task.
        let typed = start.turn.clone().or_else(|| {
            if is_entry {
                entry.map(|entry| entry.instruction.clone())
            } else {
                task.turn
                    .as_ref()
                    .and_then(|turn| turn.continuation.as_ref())
                    .map(|continuation| continuation.instruction().clone())
            }
        });
        let input = typed.map_or_else(|| ProviderInput::from_user_text(text.clone()), ProviderInput::new);
        self.stage_turn(
            &text,
            mode,
            TurnTarget::Open(&exchange),
            input,
            start.input_submission.take(),
        ).map(Some)
    }

    /// Select the mode used for an authorized task input or a detached required answer.
    pub(super) fn task_input_mode(
        &mut self,
        task: &Task,
        start: &mut TurnStart,
    ) -> PromptMode {
        match &task.workflow {
            WorkflowSnapshot::Plan { plan } => match plan.artifact.state {
                PlanState::ConfiguringChecks => {
                    self.check_setup = true;
                    start.reset_check_setup = true;
                    PromptMode::Chat
                }
                PlanState::AwaitingReview => PromptMode::PlanDiscussion,
                _ => PromptMode::Plan,
            },
            WorkflowSnapshot::Implement { .. } => PromptMode::ExecutePlan,
            WorkflowSnapshot::Goal { .. } => PromptMode::GoalContinuation,
        }
    }

    /// Capture planning postprocessing evidence for a planning, plan-discussion, or check-setup
    /// turn of a Plan task. Check setup runs in Chat mode, yet its completion must still advance
    /// the retained plan, so setup turns carry their starting configuration digest.
    pub(in crate::session) fn planning_context(
        &self,
        task: &Task,
        mode: PromptMode,
    ) -> Result<Option<PlanningContext>> {
        let WorkflowSnapshot::Plan { plan } = &task.workflow else {
            return Ok(None);
        };
        let configures_checks = plan.artifact.state == PlanState::ConfiguringChecks;
        if !configures_checks && !matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) {
            return Ok(None);
        }
        let plan_id = plan.artifact.id.clone();
        let before_version = self
            .observer.plan_file
            .read_working_document(&self.info.id, &plan_id)?
            .version;
        Ok(Some(PlanningContext {
            plan_id,
            permit: task.permit(),
            before_version,
            discussion: plan.artifact.state == PlanState::AwaitingReview,
            configures_checks,
        }))
    }
}
