//! Record review decisions and apply them when their exchange closes.

use std::path::Path;

use forge_protocol::message::SessionEvent;
use uuid::Uuid;

use crate::error::{Context, Result};
use crate::plan::state_machine::{PlanEvent, PlanStateMachine};
use crate::plan::{
    PlanExecutionState, PlanLifecycleKind, PlanLifecycleRecord, PlanRecord, PlanState,
    WorkspaceDesign,
};
use crate::session::{ActiveElicitation, Exchange, PlanQuestionSource, Session};

use super::{SessionPlans, ValidatedPlanExecution};

/// Prepared review decision owned by an open exchange.
pub(in crate::session) struct RecordedPlanApproval {
    exchange_id: String,
    selection: crate::session::command::PlanExecutionSelection,
    saved_digest: Option<String>,
    permit: crate::task::TaskPermit,
    next: crate::task::Task,
    plan: Vec<PlanRecord>,
    lifecycle: Vec<PlanLifecycleRecord>,
    receipt_id: String,
}

impl Session {
    /// Build the `question` event for the review questions a plan's acceptance is waiting on.
    ///
    /// Returns no event when the plan has no pending review questions, such as after a refused
    /// acceptance withdrew them.
    pub(crate) fn plan_review_question_event(
        &self,
        plan_id: &str,
    ) -> Result<Vec<SessionEvent>> {
        // Read committed history: the question handler recorded them outside this session state's
        // store, which may still hold the plan as it was before acceptance.
        let Some(plan) =
            crate::history::ReadStore::current(&self.view.data_root)?.load_plan(plan_id)?
        else {
            return Ok(Vec::new());
        };
        let Some(elicitation) = plan
            .review_questions()
            .filter(|questions| questions.has_pending_decisions())
        else {
            return Ok(Vec::new());
        };
        Ok(vec![self.event(
            forge_protocol::contract::SessionEventName::Question,
            ActiveElicitation {
                source: PlanQuestionSource::PlanReview,
                plan_id: Some(plan.id.clone()),
                exchange_id: None,
                elicitation: elicitation.clone(),
            },
        )?])
    }

    /// Prepare and record a review decision without changing the active task.
    pub(crate) fn review_approval_record(
        &mut self,
        exchange_id: String,
        command: &crate::session::command::CommandId,
        selection: &crate::session::command::PlanExecutionSelection,
        validated: &ValidatedPlanExecution,
        record: impl FnOnce() -> Result<()>,
    ) -> Result<()> {
        if let Some(previous) = &self.recorded_plan_approval
            && previous.exchange_id == exchange_id
        {
            crate::error::ensure!(
                previous.selection == *selection,
                "another review decision is already recorded for this exchange"
            );
            return Ok(());
        }
        let task = self
            .tasks
            .current()?
            .context("active task missing")?;
        let (next, records) = self.view.plans().prepare_execution(
            validated.request(),
            self.goal_max_turns,
            self.clock.now_ms(),
            self.runtime.providers,
            &self.view.session_cache,
            self.view.execution_approval_modes()?,
        )?;
        record()?;
        self.recorded_plan_approval = Some(Box::new(RecordedPlanApproval {
            exchange_id,
            selection: selection.clone(),
            saved_digest: validated.request().saved_source_digest.clone(),
            permit: task.permit(),
            next,
            plan: records.plan,
            lifecycle: records.lifecycle,
            receipt_id: format!("plan_acceptance:{}", command.as_str()),
        }));
        Ok(())
    }

    /// Reject the recorded review without affecting a different exchange.
    pub(in crate::session) fn review_approval_reject(&mut self, exchange_id: &str, reason: &str) -> Result<()> {
        if let Some(approval) = &self.recorded_plan_approval
            && approval.exchange_id == exchange_id
        {
            self.store
                .reject_terminal_request(&self.info.id, &approval.receipt_id, reason)?;
            self.recorded_plan_approval = None;
        }

        Ok(())
    }

    /// Release the pending decision after its exchange commits.
    pub(in crate::session) fn review_approval_release(&mut self, exchange_id: &str) {
        if self
            .recorded_plan_approval
            .as_ref()
            .is_some_and(|approval| approval.exchange_id == exchange_id)
        {
            self.recorded_plan_approval = None;
        }
    }

    /// Recheck the reviewed source and select the decision owned by this close.
    pub(in crate::session) fn approval_prepare(
        &mut self,
        exchange: &Exchange,
        outcome: crate::session::ExchangeOutcome,
    ) -> Result<Option<crate::session::tasks::ApprovedPlanClose>> {
        let Some(approval) = self
            .recorded_plan_approval
            .as_ref()
            .filter(|approval| approval.exchange_id == exchange.id)
        else {
            return self.submitted_approval_prepare(exchange, outcome);
        };
        let runtime = self.view.session_cache.runtime()?;
        let current = runtime.active_task.as_ref();
        let checked = (|| -> Result<()> {
            crate::error::ensure!(
                outcome == crate::session::ExchangeOutcome::Complete
                    && crate::session::tasks::latest_turn_completed_normally(exchange)
                    && !self.view.questions.snapshot().required_pending(),
                "planning exchange did not complete normally"
            );
            approval.permit.validate_turn(current)?;
            let plan = runtime
                .active_plan()
                .context("reviewed plan is no longer active")?;
            approval.selection.source().validate(plan)?;
            let source = self.view.plan_file.capture_review_source(
                &self.info.id,
                &plan.id,
                (plan.submitted_version == Some(plan.document_version))
                    .then_some(plan.model_revision),
                approval.selection.source().execution_digest()?,
            )?;
            crate::error::ensure!(
                approval.saved_digest.as_deref() == Some(source.saved_digest.as_str()),
                "saved plan source changed before exchange close"
            );
            let design = source
                .document
                .design
                .as_ref()
                .context("reviewed plan has no design")?;
            if let Some(current) = current
                && let crate::task::WorkflowSnapshot::Implement { execution } =
                    &current.workflow
                && let Some(baseline) = self.execution_baseline(&execution.record)?
            {
                design
                    .baseline_drift("execution checkpoint", |path| {
                        baseline
                            .read(&self.store.objects, path)
                            .map_err(crate::HarnessError::from)
                    })?
                    .require_fresh()?;
            } else {
                design
                    .workspace_drift(Path::new(&self.info.workspace))?
                    .require_fresh()?;
            }
            Ok(())
        })();
        if let Err(error) = checked {
            self.review_approval_reject(&exchange.id, &error.to_string())?;
            return Ok(None);
        }
        let mut lifecycle = approval.lifecycle.clone();
        for record in &mut lifecycle {
            record.anchor = Some(crate::plan::ExchangeAnchor::capture(exchange));
        }
        Ok(Some(crate::session::tasks::ApprovedPlanClose {
            permit: current.context("approved task disappeared")?.permit(),
            next: approval.next.clone(),
            records: crate::history::TaskRecords {
                plan: approval.plan.clone(),
                lifecycle,
                terminal_commit: Some(crate::history::TerminalCommit {
                    id: approval.receipt_id.clone(),
                    result: crate::history::TerminalResult::PlanAcceptance(
                        crate::history::PlanAcceptance { approved: true },
                    ),
                }),
                ..Default::default()
            },
        }))
    }

    /// Prepare automatic implementation from the revision approved by this exchange.
    pub(in crate::session) fn submitted_approval_prepare(
        &self,
        exchange: &Exchange,
        outcome: crate::session::ExchangeOutcome,
    ) -> Result<Option<crate::session::tasks::ApprovedPlanClose>> {
        if outcome != crate::session::ExchangeOutcome::Complete
            || !crate::session::tasks::latest_turn_completed_normally(exchange)
            || self.view.questions.snapshot().required_pending()
        {
            return Ok(None);
        }
        let runtime = self.view.session_cache.runtime()?;
        let Some(task) = runtime.active_task.as_ref() else {
            return Ok(None);
        };
        let session = &self.info;
        let (plan, amendment) = match &task.workflow {
            crate::task::WorkflowSnapshot::Plan { plan } if !plan.paused => {
                (&plan.artifact, None)
            }
            crate::task::WorkflowSnapshot::Implement { execution }
                if execution.record.state == PlanExecutionState::Active
                    && execution.record.pending_revision_reason.is_some() =>
            {
                let Some(plan) = runtime.active_plan().filter(|plan| {
                    plan.id == execution.record.plan_id
                        && plan.model_revision > execution.record.revision
                }) else {
                    return Ok(None);
                };
                (plan, Some(&execution.record))
            }
            crate::task::WorkflowSnapshot::Plan { .. }
            | crate::task::WorkflowSnapshot::Implement { .. }
            | crate::task::WorkflowSnapshot::Goal { .. } => return Ok(None),
        };
        let Some(approval) = task.submitted_approval.as_ref().filter(|approval| {
            approval.scope.exchange_id.as_str() == exchange.id
                && plan.review_digest.as_deref() == Some(approval.digest.as_str())
                && exchange.turn.iter().any(|turn| {
                    turn.provider().scope == approval.scope
                        && crate::session::tasks::turn_completed_normally(turn)
                })
        }) else {
            return Ok(None);
        };
        if plan.state != PlanState::AwaitingReview {
            return Ok(None);
        }
        let mut plan = plan.clone();
        let document =
            self.view.plan_file
                .read_submitted_document(&session.id, &plan.id, plan.model_revision)?;
        let working = self
            .view.plan_file
            .read_working_document(&session.id, &plan.id)?;
        let design = document
            .design
            .as_ref()
            .context("approved plan has no design")?;
        let stale_sources = match amendment {
            Some(record) => match self.execution_baseline(record)? {
                Some(baseline) => !design
                    .baseline_drift("execution checkpoint", |path| {
                        baseline
                            .read(&self.store.objects, path)
                            .map_err(crate::HarnessError::from)
                    })?
                    .paths()
                    .is_empty(),
                // Without a checkpoint the amendment tool validates against the frozen
                // implementation contract, not the already modified workspace.
                None => false,
            },
            None => !design
                .workspace_drift(Path::new(&session.workspace))?
                .paths()
                .is_empty(),
        };
        if forge_plan::digest_serialized(&document)? != approval.digest
            || forge_plan::digest_serialized(&working)? != approval.digest
            || stale_sources
        {
            return Ok(None);
        }
        let now_ms = self.clock.now_ms();
        let next = if amendment.is_some() {
            let mut next = task.draft();
            next.accept_execution_revision(
                &mut plan,
                approval.digest.clone(),
                design.document.manual_checks.clone(),
                crate::session::tasks::ExecutionRevisionApproval::Automatic,
                Some(crate::plan::ExchangeAnchor::capture(exchange)),
                now_ms,
            )?;
            crate::task::Task::try_from(next)?
        } else {
            plan.user_revision += 1;
            plan.accepted_digest = Some(approval.digest.clone());
            plan.accepted_revision = Some(plan.model_revision);
            plan.review = None;
            PlanStateMachine::apply(&mut plan, PlanEvent::Accepted, now_ms)?;
            let choice = crate::task::ExecutionEntry {
                approval_mode: session.approval_mode,
                executor: session.plan_executor.clone(),
            };
            let mut session = session.clone();
            session.active_task = Some(task.clone());
            SessionPlans::implementation_task_prepare(
                &session,
                &plan,
                &document,
                choice,
                None,
                self.goal_max_turns,
                now_ms,
            )?
        };
        let lifecycle = PlanLifecycleRecord {
            title: plan.title.clone(),
            anchor: Some(crate::plan::ExchangeAnchor::capture(exchange)),
            id: Uuid::new_v4().to_string(),
            session_id: session.id.clone(),
            plan_id: plan.id.clone(),
            kind: PlanLifecycleKind::Accepted,
            model_revision: plan.model_revision,
            user_revision: plan.user_revision,
            overall_comment: None,
            annotation: Vec::new(),
            question: None,
            answer: None,
            created_at_ms: now_ms,
        };
        Ok(Some(crate::session::tasks::ApprovedPlanClose {
            permit: task.permit(),
            next,
            records: crate::history::TaskRecords {
                plan: vec![plan],
                lifecycle: vec![lifecycle],
                ..Default::default()
            },
        }))
    }
}
