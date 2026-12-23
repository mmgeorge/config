//! Admit steering on the active invocation and track its immediate delivery.

use super::CopilotProvider;
use super::callbacks::NativeCallbackRouter;
use crate::{handle::CopilotSession, input, operation, turn};
use copilot_sdk::DeliveryMode;
use forge_provider_api::session::{BindingId, SteeringAcceptance, SteeringRequest};
use forge_provider_api::{ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation};
use forge_provider_runtime::error::failure;
use std::sync::{Arc, atomic::Ordering};

impl CopilotProvider {
    pub(super) async fn steer_input(
        &self,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<SteeringAcceptance, ProviderError> {
        operation::check()?;
        let state = self.binding(binding, ProviderOperation::TurnSteer).await?;
        let weak_state = Arc::downgrade(&state);
        let target_scope = request.scope.clone();
        operation::fence(move || {
            if let Some(state) = weak_state.upgrade() {
                let _ = state.turn.request_stop_for(&target_scope);
            }
        });
        if self.closed.load(Ordering::Acquire) || state.closing.load(Ordering::Acquire) {
            return Err(ProviderError::from(
                ProviderFailure::new(
                    ProviderOperation::TurnSteer,
                    ProviderFailureKind::BindingClosed,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            ));
        }
        if state.unsafe_history.load(Ordering::Acquire) {
            return Err(ProviderError::from(
                ProviderFailure::new(
                    ProviderOperation::TurnSteer,
                    ProviderFailureKind::BindingInvalidated,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            ));
        }
        if request.scope.thread_id != state.owner {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        let submission_id = request.delivery.submission_id().cloned();
        let covered_input = request
            .delivery
            .receipt()
            .map(|receipt| {
                receipt.attempt_id().map(|attempt| {
                    forge_provider_api::CoveredInput::new(receipt.id().clone(), attempt)
                })
            })
            .transpose()?;
        if let Some(dispatch) = &request.dispatch
            && !covered_input.as_ref().is_some_and(|covered| {
                dispatch.matches(
                    binding,
                    &request.scope,
                    covered.submission_id(),
                    covered.attempt_id(),
                )
            })
        {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        let active_scope = state
            .active
            .lock()
            .await
            .as_ref()
            .map(|active| active.scope.clone());
        if active_scope
            .as_ref()
            .is_some_and(|scope| scope != &request.scope)
        {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        if !state.turn.is_active() || active_scope.is_none() {
            return Err(ProviderError::InputNotConsumed(None));
        }
        if let Some(input) = covered_input {
            state
                .turn
                .register_input(&request.scope, input)
                .map_err(|error| {
                    failure(
                        ProviderOperation::TurnSteer,
                        ProviderFailureKind::WrongInvocation,
                    )
                    .with_source(error)
                })?;
        }
        let callbacks = state
            .callbacks
            .callbacks(&request.scope)
            .await
            .map_err(|cause| cause.for_operation(ProviderOperation::TurnSteer))?;
        callbacks.control.before_send(&request.scope).await?;
        if let Some(shell) = state.callbacks.shell() {
            shell.interrupt_waits();
        }
        let session = state.session.read().await.clone();
        let workspace = state.request.lock().await.workspace.clone();
        state
            .turn
            .steer_native(
                Some(&request.scope),
                submission_id.clone(),
                |authority| async {
                    session
                        .steer(&request, &workspace, authority)
                        .await
                        .map_err(crate::CopilotError::from)
                },
            )
            .await
            .map_err(|error| {
                error.provider().cloned().unwrap_or_else(|| {
                    failure(ProviderOperation::TurnSteer, ProviderFailureKind::Protocol)
                })
            })?;
        Ok(match submission_id {
            Some(submission_id) => SteeringAcceptance::Tracked { submission_id },
            None => SteeringAcceptance::Context,
        })
    }
}

impl CopilotSession {
    async fn steer(
        &self,
        request: &SteeringRequest,
        workspace: &str,
        authority: turn::NativeSendAuthority<'_>,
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
            input::message(prompt, request.attachments.iter()).with_mode(DeliveryMode::Immediate);
        let receipt = request.delivery.receipt();
        let scope = &request.scope;
        if let Some(receipt) = receipt {
            let (cursor, anchor) = self.delivery_boundary().await?;
            self.ensure_healthy()?;
            input::record_sending(
                receipt,
                scope,
                input::NativeDeliveryBoundary {
                    session_id: self.id(),
                    cursor,
                    anchor,
                },
                workspace,
                &message.prompt,
            )
            .await?;
        }
        self.ensure_healthy()?;
        let expected_prompt = message.prompt.clone();
        let accepted = match input::send(
            &self.inner,
            message,
            request.dispatch.as_ref(),
            authority,
            ProviderOperation::TurnSteer,
        )
        .await
        {
            Ok(accepted) => accepted,
            Err(error) => {
                if operation::current().is_some_and(|operation| !operation.dispatched())
                    && let Some(receipt) = receipt
                {
                    receipt.clone().record_rejected(error.clone()).await?;
                }
                return Err(error);
            }
        };
        if let Some(receipt) = receipt {
            input::record_accepted(receipt, scope, self.id(), &accepted).await?;
        }
        Ok((accepted, expected_prompt))
    }
}
