//! Send queued input, or start an approved plan, when something they wait for changes.

use super::*;
use crate::session::event::provider_error;
use crate::session::tasks::command::SessionCommand;

impl SessionLoop {
    /// Send the next input after a change that could have unblocked it.
    ///
    /// A reopened session keeps its saved prompts until an editor asks for delivery.
    pub(super) async fn deliver_input(&mut self, env: &SessionContext, step: u64) {
        if !self.input_ready(&env.services) {
            return;
        }
        self.inputs.changed = false;
        self.inputs.waits_for_turn = false;
        match self.send_next_input(env, step).await {
            Ok(ScheduleResult::Started) => self.inputs.changed = true,
            Ok(ScheduleResult::WaitForTurn) => self.inputs.waits_for_turn = true,
            Ok(ScheduleResult::Waiting | ScheduleResult::QueueEmpty) => {}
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
            }
        }
    }

    /// Check whether a change has arrived that delivery has not looked at yet.
    pub(super) fn input_ready(&self, services: &SessionServices) -> bool {
        self.inputs.changed
            && services.view.input.can_deliver()
            && !services.provider_slot.is_closed()
    }

    async fn send_next_input(&mut self, env: &SessionContext, step: u64) -> Result<ScheduleResult> {
        if !env.services.view.input.pending.is_empty() {
            self.schedule_next_message(env, step).await?;
        }
        if self.resume_approved_plan(&env.services)? {
            return Ok(ScheduleResult::Started);
        }
        Ok(self.schedule_next_message(env, step).await?)
    }

    /// Start a plan whose approval was saved before its command could run.
    fn resume_approved_plan(&mut self, services: &SessionServices) -> Result<bool> {
        let view = &services.view;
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
        let Some(request) = approved_plan_command(services)? else {
            return Ok(false);
        };
        if let Some(record) = self.queue.commands.record(&request.id) {
            if record.is_finished() {
                self.report_stopped_acceptance(services, &request.id);
            }
            return Ok(false);
        }
        let (reply, response) = oneshot::channel();
        let receipt = self.queue.intake.submit(Arc::new(request), true, reply)?;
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
    fn report_stopped_acceptance(&mut self, services: &SessionServices, id: &CommandId) {
        if self.inputs.reported_acceptance.as_ref() == Some(id) {
            return;
        }
        self.inputs.reported_acceptance = Some(id.clone());
        let _ = services.editor.send(provider_error(
            services.view.session_id(),
            "Automatic plan acceptance stopped: this revision's acceptance already finished, \
             so it was not submitted again. Accept the plan from the review, or run \
             /plan accept off and /plan accept on to accept it as a new decision.",
            Some("automatic_acceptance_stopped"),
        ));
    }
}

/// Build the command for an approval the reviewer already recorded on the active plan.
fn approved_plan_command(services: &SessionServices) -> Result<Option<CommandRequest>> {
    let Some(task) = services.tasks.current()? else {
        return Ok(None);
    };
    let crate::task::WorkflowSnapshot::Plan { plan } = &task.workflow else {
        return Ok(None);
    };
    let Some(approval) = SessionCommand::recorded_acceptance_command(&task) else {
        return Ok(None);
    };
    let command = crate::session::command::TaskCommand::from_session_action(
        &approval.action,
        Some(&task),
        Some(&plan.artifact),
    )
    .map_err(|error| ExecuteCommandError::Failed(CommandError::Task(error)))?;
    Ok(Some(CommandRequest {
        id: CommandId::new(approval.operation_id)?,
        command: Command::Task(command),
    }))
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
