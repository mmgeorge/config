//! Send queued input, or start an approved plan, when something they wait for changes.

use super::*;
use crate::session::event::provider_error;
use crate::session::tasks::command::SessionCommand;

/// Send the next input after a change that could have unblocked it.
///
/// A reopened session keeps its saved prompts until an editor asks for delivery.
pub(super) async fn deliver(runner: &mut SessionLoop, env: &SessionContext, step: u64) {
    if !runner.inputs.ready(&env.services) {
        return;
    }
    runner.inputs.delivery = match send_next_input(runner, env, step).await {
        Ok(delivery) => delivery,
        Err(error) => {
            // The event queue already reported its own loss.
            if !env
                .services
                .provider_events
                .current()
                .is_terminal_failure(&error)
            {
                report_undelivered(&env.services, &error.display_message());
            }
            InputDelivery::WaitForChange
        }
    };
}

async fn send_next_input(runner: &mut SessionLoop, env: &SessionContext, step: u64) -> Result<InputDelivery> {
    // A pending reply gets the first chance to claim execution before a recorded approval.
    let pending = if env.services.view.input.pending.is_empty() {
        None
    } else {
        Some(messages::schedule_next_message(runner, env, step).await?)
    };
    if resume_approved_plan(runner, &env.services)? {
        return Ok(InputDelivery::Ready);
    }
    match pending {
        Some(delivery) => Ok(delivery),
        None => Ok(messages::schedule_next_message(runner, env, step).await?),
    }
}

/// Start a plan whose approval was saved before its command could run.
fn resume_approved_plan(runner: &mut SessionLoop, services: &SessionServices) -> Result<bool> {
    let view = &services.view;
    let runtime = view.session_cache.runtime()?;
    let Some(task) = runtime.active_task.as_ref() else {
        return Ok(false);
    };
    let crate::task::WorkflowSnapshot::Plan { plan } = &task.workflow else {
        return Ok(false);
    };
    let Some(approval) = SessionCommand::recorded_acceptance_command(task) else {
        return Ok(false);
    };
    let input = view.input.snapshot()?;
    let prompt_queued = !input.suspended
        && input.messages.iter().any(|message| {
            message.is_direct_prompt()
                && message.status() == crate::session::input::InputStatus::Queued
                && message.reservation().is_none()
        });
    if prompt_queued
        || crate::session::input::questions_block_task_work(&input, &view.questions)?
    {
        return Ok(false);
    }
    let command = crate::session::command::TaskCommand::from_session_action(
        &approval.action,
        Some(task),
        Some(&plan.artifact),
    )
    .map_err(|error| ExecuteCommandError::Failed(CommandError::Task(error)))?;
    let request = CommandRequest {
        id: CommandId::new(approval.operation_id)?,
        command: Command::Task(command),
    };
    if let Some(record) = runner.queue.commands.record(&request.id) {
        if record.is_finished() {
            report_stopped_acceptance(&mut runner.inputs, services, &request.id);
        }
        return Ok(false);
    }
    let (reply, response) = oneshot::channel();
    let receipt = runner.queue.intake.submit(Arc::new(request), true, reply)?;
    if let Some(receipt) = receipt {
        services.editor.send(receipt)?;
    }
    let editor = services.editor.clone();
    let session = view.session_id().to_owned();
    tokio::spawn(async move {
        if let Ok(Err(error)) = response.await {
            let message = format!("Could not start the approved plan: {error}");
            let _ = editor.send(provider_error(&session, &message, None));
        }
    });
    Ok(true)
}

/// Tell the editor once that an approval already ran and will not run again.
fn report_stopped_acceptance(inputs: &mut Inputs, services: &SessionServices, id: &CommandId) {
    if inputs.reported_acceptance.as_ref() == Some(id) {
        return;
    }
    inputs.reported_acceptance = Some(id.clone());
    let _ = services.editor.send(provider_error(
        services.view.session_id(),
        "Automatic plan acceptance stopped: this revision's acceptance already finished, \
         so it was not submitted again. Accept the plan from the review, or run \
         /plan accept off and /plan accept on to accept it as a new decision.",
        Some("automatic_acceptance_stopped"),
    ));
}

fn report_undelivered(services: &SessionServices, reason: &str) {
    let session = services.view.session_id();
    let message = format!("Could not send input: {reason}");
    if let Err(error) = services
        .editor
        .send(provider_error(session, &message, None))
    {
        tracing::warn!(session, %error, "could not report undelivered input");
    }
}
