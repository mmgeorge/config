//! Send steering on the active invocation and record native acceptance.

use super::CopilotProvider;
use crate::{input, thread::CopilotThread, turn};
use copilot_sdk::DeliveryMode as SendMode;
use forge_provider_api::session::{BindingId, SteeringRequest};
use forge_provider_api::{ProviderError, ProviderErrorKind, ProviderOperation};
use forge_provider_runtime::error::{LockUnpoisoned, failure};
use forge_provider_runtime::running_operation;

impl CopilotProvider {
    pub(super) async fn steer_input(
        &self,
        id: &BindingId,
        request: SteeringRequest,
    ) -> Result<(), ProviderError> {
        running_operation::check()?;
        let binding = self.binding(id, ProviderOperation::TurnSteer)?;
        binding.require_open(ProviderOperation::TurnSteer)?;
        let wrong_invocation = || {
            failure(
                ProviderOperation::TurnSteer,
                ProviderErrorKind::WrongInvocation,
            )
        };
        if request.scope.thread_id != binding.owner {
            return Err(wrong_invocation());
        }
        let submission_id = request.receipt.id().clone();
        let covered_input = request.covered_input(id)?;
        match binding.active.lock_unpoisoned().as_ref() {
            Some(active) if active.scope != request.scope => return Err(wrong_invocation()),
            Some(_) if binding.turn.is_active() => {}
            _ => return Err(ProviderError::InputNotConsumed(None)),
        }
        binding
            .turn
            .register_input(&request.scope, covered_input)
            .map_err(|error| wrong_invocation().with_source(error))?;
        let callbacks = binding
            .callbacks
            .callbacks(&request.scope)
            .await
            .map_err(|cause| cause.for_operation(ProviderOperation::TurnSteer))?;
        callbacks.guard.before_send(&request.scope).await?;
        if let Some(shell) = binding.callbacks.shell() {
            shell.interrupt_waits();
        }
        let session = binding.thread(ProviderOperation::TurnSteer)?;
        binding
            .turn
            .send_steer(&request.scope, submission_id, async {
                session
                    .steer(&request, &binding.turn)
                    .await
                    .map_err(crate::CopilotError::from)
            })
            .await
            .map_err(|error| {
                error.provider().cloned().unwrap_or_else(|| {
                    failure(ProviderOperation::TurnSteer, ProviderErrorKind::Protocol)
                })
            })?;
        Ok(())
    }
}

impl CopilotThread {
    async fn steer(
        &self,
        request: &SteeringRequest,
        turn: &turn::TurnLedger,
    ) -> Result<(String, String), ProviderError> {
        self.ensure_healthy()?;
        // Steering adds only this input's elements before the user's words.
        let prompt = [
            forge_provider_api::forge::input_block(&request.input),
            match request.input.user_input() {
                Some(forge_provider_api::PromptInput::Text(text)) => text.clone(),
                Some(forge_provider_api::PromptInput::Skill { name, arguments }) => {
                    format!("Use skill {name} with arguments: {arguments}")
                }
                None => String::new(),
            },
        ]
        .into_iter()
        .filter(|text| !text.is_empty())
        .collect::<Vec<_>>()
        .join("\n");
        let message =
            input::message(prompt, request.attachments.iter()).with_mode(SendMode::Immediate);
        let receipt = &request.receipt;
        self.ensure_healthy()?;
        receipt.clone().record_sending().await?;
        self.ensure_healthy()?;
        let expected_prompt = message.prompt.clone();
        let accepted = match input::send(
            &self.sdk_session,
            message,
            request.send.as_ref(),
            turn,
            ProviderOperation::TurnSteer,
        )
        .await
        {
            Ok(accepted) => accepted,
            Err(error) => {
                if running_operation::unchanged() {
                    receipt.clone().record_rejected(error.clone()).await?;
                }
                return Err(error);
            }
        };
        receipt.clone().record_accepted().await?;
        Ok((accepted, expected_prompt))
    }
}
