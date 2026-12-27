//! Record review decisions and apply them when their exchange closes.

use std::sync::Arc;

use crate::session::EditorUpdate;

use crate::error::{Context, Result};
use crate::plan::{
    PlanExecutionState, PlanLifecycleKind, PlanLifecycleRecord, PlanRecord, PlanState,
};
use crate::session::{ActiveElicitation, Exchange, Session};

use super::{SessionPlans, ValidatedPlanExecution, source_drift};

/// Prepared review decision owned by an open exchange.
pub(in crate::session) struct RecordedPlanApproval {
    exchange_id: String,
    selection: crate::session::command::PlanExecutionSelection,
    saved_digest: Option<String>,
    permit: crate::task::TaskPermit,
    next: crate::task::Task,
    plan: Vec<PlanRecord>,
    plan_files: Option<crate::plan::PlanFileWrite>,
    lifecycle: Vec<PlanLifecycleRecord>,
    receipt_id: String,
}

/// Build the `question` event for the review questions a plan's acceptance is waiting on.
///
/// Returns no event when the plan has no pending review questions, such as after a refused
/// acceptance withdrew them.
pub(in crate::session) fn plan_review_question_event(session: &Session, plan_id: &str) -> Result<Vec<EditorUpdate>> {
    // Read committed history: the question handler recorded them outside this session state's
    // store, which may still hold the plan as it was before acceptance.
    let Some(plan) =
        crate::history::ReadStore::current(&session.view.data_root)?.load_plan(plan_id)?
    else {
        return Ok(Vec::new());
    };
    let Some(elicitation) = plan
        .review_questions()
        .filter(|questions| questions.has_pending_decisions())
    else {
        return Ok(Vec::new());
    };
    Ok(vec![session.event(
        forge_protocol::contract::SessionEventName::Question,
        ActiveElicitation {
            plan_id: plan.id.clone(),
            elicitation: elicitation.clone(),
        },
    )?])
}

/// Prepare and record a review decision without changing the active task.
pub(in crate::session) fn review_approval_record(
    session: &mut Session,
    exchange_id: String,
    command: &crate::session::command::CommandId,
    selection: &crate::session::command::PlanExecutionSelection,
    validated: &ValidatedPlanExecution,
    record: impl FnOnce() -> Result<()>,
) -> Result<()> {
    if let Some(previous) = &session.recorded_plan_approval
        && previous.exchange_id == exchange_id
    {
        crate::error::ensure!(
            previous.selection == *selection,
            "another review decision is already recorded for this exchange"
        );
        return Ok(());
    }
    let task = session.tasks.current()?.context("active task missing")?;
    let (next, records) = session.view.plans().prepare_execution(
        validated,
        session.goal_max_turns,
        session.clock.now_ms(),
    )?;
    record()?;
    session.recorded_plan_approval = Some(Box::new(RecordedPlanApproval {
        exchange_id,
        selection: selection.clone(),
        saved_digest: validated.request().saved_source_digest.clone(),
        permit: task.permit(),
        next,
        plan: records.plan,
        plan_files: records.plan_files,
        lifecycle: records.lifecycle,
        receipt_id: format!("plan_acceptance:{}", command.as_str()),
    }));
    Ok(())
}

/// Reject the recorded review without affecting a different exchange.
pub(in crate::session) fn review_approval_reject(
    session: &mut Session,
    exchange_id: &str,
    reason: &str,
) -> Result<()> {
    if let Some(approval) = &session.recorded_plan_approval
        && approval.exchange_id == exchange_id
    {
        crate::history::terminal::reject_terminal_request(&mut session.store, &session.info.id, &approval.receipt_id, reason)?;
        session.recorded_plan_approval = None;
    }

    Ok(())
}

/// Release the pending decision after its exchange commits.
pub(in crate::session) fn review_approval_release(session: &mut Session, exchange_id: &str) {
    if session
        .recorded_plan_approval
        .as_ref()
        .is_some_and(|approval| approval.exchange_id == exchange_id)
    {
        session.recorded_plan_approval = None;
    }
}

/// Recheck the reviewed source and select the decision owned by this close.
pub(in crate::session) fn approval_prepare(
    session: &mut Session,
    exchange: &Exchange,
    outcome: crate::session::ExchangeOutcome,
) -> Result<Option<crate::session::tasks::ApprovedPlanClose>> {
    let Some(approval) = session
        .recorded_plan_approval
        .as_ref()
        .filter(|approval| approval.exchange_id == exchange.id)
    else {
        return submitted_approval_prepare(session, exchange, outcome);
    };
    let runtime = session.view.session_cache.runtime()?;
    let current = runtime.active_task.as_ref();
    let checked = (|| -> Result<()> {
        crate::error::ensure!(
            outcome == crate::session::ExchangeOutcome::Complete
                && crate::session::tasks::latest_turn_completed_normally(exchange)
                && !session.view.questions.snapshot().required_pending(),
            "planning exchange did not complete normally"
        );
        approval.permit.validate_turn(current)?;
        let plan = runtime
            .active_plan()
            .context("reviewed plan is no longer active")?;
        approval.selection.source().validate(plan)?;
        let source = session.view.plan_file.capture_review_source(
            &session.info.id,
            &plan.id,
            (plan.submitted_version == Some(plan.document_version))
                .then_some(plan.model_revision),
            approval.selection.source().execution_digest()?,
        )?;
        crate::error::ensure!(
            approval.saved_digest.as_deref() == Some(source.saved_digest.as_str()),
            "saved plan source changed before exchange close"
        );
        let baseline = match current.map(|task| &task.workflow) {
            Some(crate::task::WorkflowSnapshot::Implement { execution }) => {
                crate::session::plan_execution::execution_baseline(session, &execution.record)?
            }
            _ => None,
        };
        source_drift(
            &source.document.design,
            baseline.map(Arc::as_ref),
            &session.store.objects,
            &session.info.workspace,
        )?
        .require_fresh()?;
        Ok(())
    })();
    if let Err(error) = checked {
        review_approval_reject(session, &exchange.id, &error.to_string())?;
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
            plan_files: approval.plan_files.clone(),
            lifecycle,
            plan_acceptance: Some(approval.receipt_id.clone()),
            ..Default::default()
        },
    }))
}

/// Prepare automatic implementation from the revision approved by this exchange.
fn submitted_approval_prepare(
    live: &Session,
    exchange: &Exchange,
    outcome: crate::session::ExchangeOutcome,
) -> Result<Option<crate::session::tasks::ApprovedPlanClose>> {
    if outcome != crate::session::ExchangeOutcome::Complete
        || !crate::session::tasks::latest_turn_completed_normally(exchange)
        || live.view.questions.snapshot().required_pending()
    {
        return Ok(None);
    }
    let runtime = live.view.session_cache.runtime()?;
    let Some(task) = runtime.active_task.as_ref() else {
        return Ok(None);
    };
    let session = &live.info;
    let (plan, amendment) = match &task.workflow {
        crate::task::WorkflowSnapshot::Plan { plan } if !plan.paused => (&plan.artifact, None),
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
    let document = live.view.plan_file.read_submitted_document(
        &session.id,
        &plan.id,
        plan.model_revision,
    )?;
    let working = live
        .view
        .plan_file
        .read_working_document(&session.id, &plan.id)?;
    let design = &document.design;
    let baseline = amendment
        .map(|record| crate::session::plan_execution::execution_baseline(live, record))
        .transpose()?
        .flatten();
    // Without a checkpoint the amendment tool validates against the frozen
    // implementation contract, not the already modified workspace.
    let compares_sources = amendment.is_none() || baseline.is_some();
    let stale_sources = compares_sources
        && !source_drift(
            design,
            baseline.map(Arc::as_ref),
            &live.store.objects,
            &session.workspace,
        )?
        .paths()
        .is_empty();
    if forge_plan::digest_serialized(&document)? != approval.digest
        || forge_plan::digest_serialized(&working)? != approval.digest
        || stale_sources
    {
        return Ok(None);
    }
    let now_ms = live.clock.now_ms();
    let next = if amendment.is_some() {
        let mut next = task.draft();
        next.accept_execution_revision(
            &mut plan,
            approval.digest.clone(),
            design.document.manual_checks(),
            crate::session::tasks::ExecutionRevisionApproval::Automatic,
            Some(crate::plan::ExchangeAnchor::capture(exchange)),
            now_ms,
        )?;
        crate::task::Task::try_from(next)?
    } else {
        plan.user_revision += 1;
        plan.accept(approval.digest.clone(), now_ms)?;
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
            live.goal_max_turns,
            now_ms,
        )?
    };
    let lifecycle = live.view.plans().review_lifecycle(
        &plan,
        Some(crate::plan::ExchangeAnchor::capture(exchange)),
        PlanLifecycleKind::Accepted,
        None,
        Vec::new(),
        now_ms,
    );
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
