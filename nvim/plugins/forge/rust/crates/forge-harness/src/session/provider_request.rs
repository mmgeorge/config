//! Build provider requests using the session's current settings and task.

use super::provider::ProviderPrompt;
use super::tools::ToolContext;
use super::*;
use crate::history::session_cache::RuntimeSnapshot;
use crate::plan::{PlanAuthoringScope, PlanDocument};

/// Capture queued input and committed configuration without borrowing an earlier request's context.
/// Native admission seals any later task or question overrides into the same receipt.
pub(crate) fn input_submission_request(
    session: &Session,
    input: ProviderInput,
    mode: PromptMode,
) -> Result<ProviderRequest> {
    let input = input.with_open_questions(session.view.questions.snapshot().prompt_questions());
    Ok(ProviderRequest {
        send_tracker: forge_provider_api::submission::SendTracker::default(),
        harness_session_id: session.info.id.clone(),
        workspace: session.info.workspace.clone(),
        input,
        mode,
        model: session.info.model.clone(),
        effort: session.info.effort.clone(),
        context_window: session.info.context_window.clone(),
        service_tier: session.info.service_tier,
        access: session.info.access.clone(),
        approval_mode: session.info.approval_mode,
        provider_session_id: session
            .info
            .provider_session_id
            .clone()
            .map(TryInto::try_into)
            .transpose()?,
        submission: None,
        pending_inputs: Default::default(),
        pending_message_ids: Default::default(),
        check_shell: session.info.shell,
    })
}

/// Apply request attachments, access restrictions and model overrides.
pub(crate) fn provider_request(
    session: &Session,
    input: ProviderInput,
    mode: PromptMode,
) -> Result<ProviderRequest> {
    let mut request = input_submission_request(session, input, mode)?;
    if !session.submitted_attachments.is_empty() {
        request.input = request
            .input
            .with_attachments(session.submitted_attachments.clone());
    }
    request.access = prompt_access(session, request.access);
    if let Some(selection) = &session.question_model {
        let model = selection
            .model
            .clone()
            .unwrap_or_else(|| session.info.model.clone());
        if model != request.model {
            request.context_window = None;
        }
        request.model = model;
        request.effort = selection.effort.clone().unwrap_or_else(|| "default".into());
        request.service_tier = selection.service_tier.unwrap_or_default();
    }
    Ok(request)
}

/// Apply the write restriction of question discussions to the request's selected access.
pub(super) fn prompt_access(
    session: &Session,
    mut access: crate::session::AccessPolicy,
) -> crate::session::AccessPolicy {
    if session.question_model.is_some() {
        access.write_access = crate::session::WriteScope::Off;
        access.writable_directory.clear();
    }
    access
}

/// Capture permissions and tool access only for a turn that will run.
pub(crate) fn provider_prompt(
    session: &Session,
    input: ProviderInput,
    mode: PromptMode,
) -> Result<ProviderPrompt> {
    let mut request = provider_request(session, input, mode)?;
    let tools = tool_context(session, request.mode)?;
    if let Some(authoring) = &tools.plan_authoring {
        let directory = authoring.directory().to_string_lossy().into_owned();
        let baseline = authoring
            .readable_directory()
            .to_string_lossy()
            .into_owned();
        if request.mode != PromptMode::ExecutePlan {
            request.access.effective_write_roots = Some(Arc::new(vec![directory.clone()]));
        }
        let mut roots = vec![directory, baseline];
        if let Some(report) = authoring.report_directory() {
            roots.push(report.display().to_string());
        }
        request.access.effective_read_roots = Some(Arc::new(roots));
    }
    let handoff = if session.provider_fork {
        let store = crate::history::ReadStore::current(&session.view.data_root)?;
        crate::history::fork_handoff::load(&store, &session.info.id)?.map(Arc::new)
    } else {
        None
    };
    Ok(ProviderPrompt {
        request,
        tools,
        handoff,
    })
}

fn tool_context(session: &Session, mode: PromptMode) -> Result<ToolContext> {
    let permission_policy = session
        .runtime
        .permission_store
        .write()
        .map_err(|_| crate::HarnessError::Poisoned("permission store lock poisoned"))?
        .refreshed()?;
    let (generation, runtime) = session.tasks.callback_snapshot()?;
    let task = runtime.active_task.as_ref();
    let tools = ToolContext {
        session_permissions: Some(session.view.approvals.clone()),
        permission_policy: Some(permission_policy),
        tasks: Some(session.tasks.clone()),
        task_permit: task.map(|task| task.permit()),
        task_generation: Some(generation),
        ..ToolContext::inactive(mode)
    };
    let plan = runtime.active_plan();
    let document = read_plan_draft(session, plan)?;
    let authoring = plan_authoring(session, mode, &runtime, document.as_ref())?;
    let prompt_task = task_section(session, mode, &runtime, authoring.as_ref())?
        .map(Arc::new);
    let exchange = session.exchange.as_ref();
    Ok(ToolContext {
        questions: Some(session.view.questions.clone()),
        question_events: session.question_events.clone(),
        question_exchange_id: exchange.map(|exchange| exchange.exchange_id.clone()),
        question_discussion: session.question_model.is_some(),
        submission_cancelled: Some(session.turn_cancellation.submission_flag()),
        checkpoint: exchange.and_then(|exchange| exchange.tool_gate.clone()),
        plan_state: plan.map(|plan| plan.state),
        plan_document: document,
        plan_authoring: authoring,
        prompt_task,
        workspace_root: Some(PathBuf::from(&session.info.workspace)),
        aside: crate::session::tools::AsideToolScope::open(
            &session.info,
            &session.runtime.origin_sessions,
        ),
        ..tools
    })
}

fn read_plan_draft(session: &Session, plan: Option<&PlanRecord>) -> Result<Option<PlanDocument>> {
    let Some(plan) = plan else { return Ok(None) };
    match session
        .view
        .plan_file
        .read_working_document(&session.info.id, &plan.id)
    {
        Ok(document) => Ok(Some(document)),
        // The working file appears when the first draft is saved.
        Err(error)
            if matches!(error.kind(), crate::HarnessError::Io(io)
            if io.kind() == std::io::ErrorKind::NotFound) =>
        {
            Ok(None)
        }
        Err(error) => Err(error),
    }
}

fn plan_authoring(
    session: &Session,
    mode: PromptMode,
    runtime: &RuntimeSnapshot,
    document: Option<&PlanDocument>,
) -> Result<Option<PlanAuthoringScope>> {
    if session.question_model.is_some() {
        return Ok(None);
    }
    if mode == PromptMode::ExecutePlan {
        let Some(crate::task::WorkflowSnapshot::Implement { execution }) =
            runtime.active_task.as_ref().map(|task| &task.workflow)
        else {
            return Ok(None);
        };
        crate::error::ensure!(
            execution.record.session_id == session.info.id,
            "execution belongs to another session"
        );
        return super::plan_execution::amendment_scope(session, &execution.record).map(Some);
    }
    if !matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) {
        return Ok(None);
    }
    let plan = runtime
        .active_plan()
        .filter(|plan| plan.state != crate::plan::PlanState::ConfiguringChecks);
    Ok(plan.map(|plan| {
        PlanAuthoringScope::new(
            session.view.plan_file.clone(),
            session.info.id.clone(),
            plan.id.clone(),
            session.info.access.write_access,
            document.map(|draft| draft.design.line_width),
        )
    }))
}

/// Keep paused tasks visible even when the new prompt is an ordinary chat message.
fn task_section(
    session: &Session,
    mode: PromptMode,
    runtime: &RuntimeSnapshot,
    authoring: Option<&PlanAuthoringScope>,
) -> Result<Option<forge_provider_api::forge::Task>> {
    use forge_provider_api::forge::{GoalTask, PlanTask, Task};

    let task = runtime.active_task.as_ref();
    if let Some(paused) = task.and_then(paused_task) {
        return Ok(Some(Task::Paused(paused)));
    }
    Ok(match mode {
        PromptMode::Plan | PromptMode::PlanDiscussion => {
            authoring.zip(runtime.active_plan()).map(|(scope, plan)| {
                Task::Plan(PlanTask {
                    plan_id: scope.plan_id().to_owned(),
                    directory: scope.directory().display().to_string(),
                    request: plan.request.clone(),
                    contract: crate::plan::PlanPrompt::planning_contract().to_owned(),
                })
            })
        }
        PromptMode::ExecutePlan => super::plan_execution::execution_task(session, runtime)?.map(Task::Execute),
        PromptMode::Goal => task
            .filter(|task| task.kind() != crate::task::TaskKind::Plan)
            .map(|task| {
                Task::Goal(GoalTask {
                    objective: task.title().to_owned(),
                })
            }),
        _ => None,
    })
}

fn paused_task(task: &crate::task::Task) -> Option<forge_provider_api::forge::PausedTask> {
    use forge_provider_api::forge::{PausedTask, PausedTaskKind};
    if task.status() != crate::task::TaskStatus::Paused {
        return None;
    }
    let (kind, objective) = match &task.workflow {
        crate::task::WorkflowSnapshot::Goal { goal } => {
            (PausedTaskKind::Goal, goal.objective.clone())
        }
        crate::task::WorkflowSnapshot::Plan { plan } => {
            (PausedTaskKind::Plan, plan.artifact.request.clone())
        }
        crate::task::WorkflowSnapshot::Implement { execution } => {
            (PausedTaskKind::Execute, execution.title.clone())
        }
    };
    Some(PausedTask { kind, objective })
}
