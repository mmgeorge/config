//! Configure task entries and attach plan evidence to a turn.

use crate::error::{Context, Result};
use crate::plan::{PlanPrompt, PlanState};
use crate::session::InheritedModelCatalog;
use crate::session::{
    ExchangeAdmission, ExchangeOpening, Session, TurnTarget,
    command::ExecutionPolicyChange,
    input::InputKind,
    provider::{PromptMode, ProviderInput, ProviderModel},
};
use crate::settings::ValidatedModelSelection;
use crate::task::{ExecutionEntry, Task, TaskEvent, TaskPermit, WorkflowSnapshot};

use super::super::{PendingUpdates, session_changes::SessionChanges};
use super::{Opening, PreparedPrompt};

/// Preserve the task and document evidence used when a planning turn finishes.
pub(crate) struct PlanningContext {
    pub(crate) plan_id: String,
    pub(crate) permit: crate::task::TaskPermit,
    pub(crate) before_version: u64,
    pub(crate) discussion: bool,
    /// True when the turn configures project checks before planning can start.
    pub(crate) configures_checks: bool,
}

/// The settings chosen for a task entry and the task revision they apply to.
#[derive(Clone)]
struct EntrySettings {
    permit: TaskPermit,
    execution: ExecutionEntry,
}

/// Apply a task entry's model and approval settings before its prompt opens an exchange.
pub(super) async fn configure_task_entry(session: &SessionChanges) -> Result<()> {
    let entry = session
        .open(|session, opening| session.entry_settings(opening))
        .await?;
    let Some(entry) = entry else {
        return Ok(());
    };
    let model = if entry.execution.executor.enabled {
        let catalog = session
            .apply(|session, _| session.executor_catalog())
            .await?;
        let models = catalog.run().await?.models;
        let entry = entry.clone();
        Some(
            session
                .apply(move |session, _| session.executor_model(&entry, models))
                .await?,
        )
    } else {
        None
    };
    // The review answer governs the whole task, including later turns and Verify.
    let approval = entry.clone();
    let updates = session
        .apply(move |session, _| session.apply_entry_approval(&approval))
        .await?;
    if let Some(updates) = updates {
        session.send(updates).await?;
    }
    session
        .open(move |session, opening| {
            session.validate_entry(&entry)?;
            opening.draft.executor_model = model;
            session.tasks.apply(
                &mut session.store,
                &entry.permit,
                TaskEvent::EntryReady,
                session.clock.now_ms(),
            )?;
            Ok(())
        })
        .await
}

/// Get the mode for an authorized task input or a detached required answer.
pub(super) fn task_input_mode(task: &Task) -> PromptMode {
    match &task.workflow {
        WorkflowSnapshot::Plan { plan } => match plan.artifact.state {
            PlanState::ConfiguringChecks => PromptMode::Chat,
            PlanState::AwaitingReview => PromptMode::PlanDiscussion,
            _ => PromptMode::Plan,
        },
        WorkflowSnapshot::Implement { .. } => PromptMode::ExecutePlan,
        WorkflowSnapshot::Goal { .. } => PromptMode::Goal,
    }
}

fn configures_checks(task: &Task) -> bool {
    matches!(&task.workflow, WorkflowSnapshot::Plan { plan }
        if plan.artifact.state == PlanState::ConfiguringChecks)
}

impl Session {
    /// Read the execution settings when this input is the task's pending entry.
    fn entry_settings(&self, opening: &Opening<'_>) -> Result<Option<EntrySettings>> {
        if opening.draft.prepared_prompt.is_some() {
            return Ok(None);
        }
        let Some(task) = self.tasks.current()? else {
            return Ok(None);
        };
        let record = opening
            .draft
            .input_submission
            .as_ref()
            .map(|submission| submission.record())
            .transpose()?;
        let input_id = record
            .as_ref()
            .and_then(|record| record.input_message_id.as_deref());
        let execution = task
            .entry
            .as_ref()
            .filter(|entry| {
                input_id == Some(entry.id.as_str())
                    || matches!(&opening.input.kind, InputKind::TaskEntry { id, .. } if id == &entry.id)
            })
            .and_then(|entry| entry.execution.clone());
        Ok(execution.map(|execution| EntrySettings {
            permit: task.permit(),
            execution,
        }))
    }

    /// Reject settings whose task changed while a catalog or permission update was pending.
    fn validate_entry(&self, entry: &EntrySettings) -> Result<()> {
        let task = self.tasks.current()?;
        entry.permit.validate(task.as_ref())?;
        let current = task
            .as_ref()
            .and_then(|task| task.entry.as_ref())
            .and_then(|entry| entry.execution.as_ref());
        crate::error::ensure!(
            current == Some(&entry.execution),
            "task entry settings changed"
        );
        Ok(())
    }

    fn executor_catalog(&self) -> Result<InheritedModelCatalog> {
        crate::error::ensure!(
            self.capability.model_selection,
            "current provider does not support model selection"
        );
        self.prepare_model_catalog()
    }

    /// Validate the configured executor against the catalog of the current provider.
    fn executor_model(
        &self,
        entry: &EntrySettings,
        models: Option<Vec<ProviderModel>>,
    ) -> Result<ValidatedModelSelection> {
        self.validate_entry(entry)?;
        let models = models.context("provider does not support model selection")?;
        Ok(ValidatedModelSelection::executor(
            &entry.execution.executor,
            self.info.service_tier,
            &self.capability,
            &models,
        )?)
    }

    fn apply_entry_approval(&mut self, entry: &EntrySettings) -> Result<Option<PendingUpdates>> {
        self.validate_entry(entry)?;
        if self.info.approval_mode == entry.execution.approval_mode {
            return Ok(None);
        }
        let captured =
            self.prepare_permission_configuration(ExecutionPolicyChange::SetApproval {
                mode: entry.execution.approval_mode,
            })?;
        self.commit_permission_configuration(captured).map(Some)
    }

    /// Open a task entry or continuation only while its queued revision is current.
    pub(super) fn stage_task_input(
        &mut self,
        opening: &mut Opening<'_>,
    ) -> Result<Option<PreparedPrompt>> {
        let (revision, mut shown_as, is_entry) = match &opening.input.kind {
            InputKind::TaskEntry {
                revision, start, ..
            } => (
                revision,
                start.as_ref().map_or_else(
                    || ExchangeOpening::task_follow_up("The task was resumed"),
                    |start| ExchangeOpening::TaskStarted {
                        start: start.clone(),
                    },
                ),
                true,
            ),
            InputKind::TaskFollowUp {
                revision, reason, ..
            } => (
                revision,
                ExchangeOpening::task_follow_up(reason.clone()),
                false,
            ),
            _ => return Ok(None),
        };
        let task = self
            .tasks
            .current()?
            .context("task input was cleared before dispatch")?;
        crate::error::ensure!(
            &task.revision == revision,
            "task input was replaced before dispatch"
        );
        let entry = task.entry.as_ref().filter(|_| is_entry);
        // Name an explicit review decision in the transcript.
        if let Some(entry) = entry
            && matches!(&shown_as, ExchangeOpening::TaskFollowUp { .. })
            && PlanPrompt::is_review_decision(&entry.instruction)
        {
            shown_as = ExchangeOpening::task_follow_up(entry.instruction.label());
        }
        let text = opening.draft.text.clone();
        let mut exchange = ExchangeAdmission::chat(text.clone());
        exchange.opening = shown_as;
        if entry.is_some_and(|entry| PlanPrompt::is_revision_request(&entry.instruction)) {
            let plan_id = match &task.workflow {
                WorkflowSnapshot::Plan { plan } => &plan.artifact.id,
                WorkflowSnapshot::Implement { execution } => &execution.record.plan_id,
                WorkflowSnapshot::Goal { .. } => {
                    crate::error::bail!("revision entry requires a plan")
                }
            };
            exchange.plan_event_id = self
                .store
                .unanchored_revision_request(&self.info.id, plan_id)?;
        }
        exchange.check_setup = configures_checks(&task);
        let mode = task_input_mode(&task);
        opening.input.planning = self.planning_context(&task, mode)?;
        // The queue text is only a label. Use the exact typed input captured for this task.
        let typed = opening.draft.turn.clone().or_else(|| {
            if is_entry {
                entry.map(|entry| entry.instruction.clone())
            } else {
                task.turn
                    .as_ref()
                    .and_then(|turn| turn.follow_up.as_ref())
                    .map(|input| input.instruction().clone())
            }
        });
        let input = typed.map_or_else(
            || ProviderInput::from_user_text(text.clone()),
            ProviderInput::new,
        );
        self.stage_turn(
            &text,
            mode,
            TurnTarget::Open(&exchange),
            input,
            opening.draft.input_submission.take(),
        )
        .map(Some)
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
        let configures_checks = configures_checks(task);
        if !configures_checks && !matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) {
            return Ok(None);
        }
        let plan_id = plan.artifact.id.clone();
        let before_version = self
            .view
            .plan_file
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
