use super::*;
use crate::session::input::{InputRoute, InputUpdate};

impl SessionHandle {
    /// Release admitted drafts only after the complete native session row commits.
    pub(super) fn commit_provisional_input(
        &self,
        provider: &crate::session::provider::Provider,
    ) -> Result<()> {
        let thread =
            crate::session::provider::ThreadIdentity::root(self.services.view.session_id());
        self.services
            .view
            .input
            .commit_provisional(|| provider.check_startup_resources(&thread))
    }

    /// Choose a route from published session activity when no input route was recorded.
    pub(super) fn automatic_prompt_status_route(&self) -> Result<Option<InputRoute>> {
        let activity = self
            .services
            .view
            .activity
            .read()
            .map_err(|_| crate::error::HarnessError::Poisoned("session activity lock poisoned"))?
            .clone();
        if activity.operation_id.is_some() && self.services.view.native_steer_supported()? {
            Ok(Some(InputRoute::Steering))
        } else if activity.phase != crate::session::ActivityPhase::Idle
            || self
                .services
                .view
                .session_cache
                .awaiting_answer()
                .is_ok_and(|waiting| waiting)
        {
            Ok(Some(InputRoute::Turn))
        } else {
            Ok(None)
        }
    }

    /// Keep automatic work behind both the required gate and committed answers awaiting delivery.
    /// Submit changes to the session's input queue and return its current view.
    pub(super) async fn input_request(
        &self,
        request: Request,
        method: RuntimeMethod,
        sink: &MessageSender,
    ) -> Result<()> {
        let session_view = &self.services.view;
        ensure!(
            !self.input_stopping.load(Ordering::Acquire),
            "Harness session is closing"
        );
        if matches!(method, RuntimeMethod::SessionInputApply) {
            self.attach_editor(sink)?;
        }
        let response = match method {
            RuntimeMethod::SessionInputApply => {
                use crate::session::command::{CommandRequest, ExecuteCommandError};
                let crate::protocol::input::ApplyInput { operation, target } =
                    request.decode_params()?;
                let command = CommandRequest::from_input(operation, target)?;
                match self.provisional_input(&command).await {
                    Ok(Some(update)) => {
                        sink.send_response(Response::success(request.id, update)?)
                            .await?;
                        return Ok(());
                    }
                    Ok(None) => {}
                    Err(error) => {
                        if let crate::error::HarnessError::CommandRecordError(record) = error.kind()
                            && matches!(
                                record.as_ref(),
                                crate::session::command_records::CommandRecordError::IdentityConflict
                            )
                        {
                            let conflict = ExecuteCommandError::IdentityConflict;
                            sink.send_response(Response::failure(
                                request.id,
                                conflict.code(),
                                conflict.to_string(),
                            ))
                            .await?;
                            return Ok(());
                        }
                        return Err(error);
                    }
                }
                let id = command.id.clone();
                let outcome = self.execute_command(command, sink).await;
                match outcome {
                    Ok(_) => {}
                    Err(crate::session::command::ExecuteCommandError::Failed(
                        crate::session::command::CommandError::Input(_),
                    )) if session_view.input.operation(id.as_str())?.is_some() => {}
                    Err(error) => {
                        sink.send_response(Response::failure(
                            request.id,
                            error.code(),
                            error.to_string(),
                        ))
                        .await?;
                        return Ok(());
                    }
                }
                let update = self
                    .input_operation_receipt(id.as_str())?
                    .context("committed input command has no domain receipt")?;
                Response::success(request.id, update)?
            }
            RuntimeMethod::SessionInputGet => {
                Response::success(request.id, session_view.input.snapshot()?)?
            }
            _ => unreachable!("input routing accepts only input commands and queries"),
        };
        sink.send_response(response).await?;
        Ok(())
    }

    async fn provisional_input(
        &self,
        command: &crate::session::command::CommandRequest,
    ) -> Result<Option<InputUpdate>> {
        use crate::session::input::{
            InputKind, InputRejectedError, ProvisionalInput, ProvisionalInputUpdate,
        };

        let queue = &self.services.view.input;
        let mut operation = match queue.provisional_input(command)? {
            ProvisionalInput::Live => return Ok(None),
            ProvisionalInput::Replay(update) => return Ok(Some(update)),
            ProvisionalInput::Draft(operation) => operation,
        };
        ensure!(
            command.command.submission().is_none_or(|message| {
                matches!(message.kind, InputKind::User) && message.turn().is_none()
            }),
            "targeted input requires an established session"
        );
        let session = self.services.view.session_id();
        let warnings =
            crate::session::prepare_provisional_input(&mut operation, queue.workspace(), session)
                .await?;
        let update = match queue.apply_provisional(command, operation)? {
            None => return Ok(None),
            Some(ProvisionalInputUpdate::Replay(update)) => return Ok(Some(update)),
            Some(ProvisionalInputUpdate::Applied(update)) => update,
        };
        if update.error.is_none() || update.error_code == Some(InputRejectedError::MissingContent) {
            for event in warnings {
                self.services.editor.send(event)?;
            }
        }
        self.services.editor.send(SessionEvent::new(
            session.into(),
            forge_protocol::contract::SessionEventName::InputChanged,
            &update,
        )?)?;
        Ok(Some(update))
    }

    fn input_operation_receipt(&self, id: &str) -> Result<Option<InputUpdate>> {
        let queue = &self.services.view.input;
        if let Some(update) = queue.operation(id)? {
            return Ok(Some(update));
        }
        if self
            .services
            .view
            .questions
            .has_clarification_operation(id)?
        {
            return Ok(Some(InputUpdate::question_committed(
                id.into(),
                queue.snapshot()?,
            )));
        }
        Ok(None)
    }

    /// Send session output to this editor and let the session deliver its queued input.
    pub(super) fn attach_input(&self, sink: &MessageSender) -> Result<()> {
        self.attach_editor(sink)?;
        self.services.view.input.start_delivery();
        Ok(())
    }
}
