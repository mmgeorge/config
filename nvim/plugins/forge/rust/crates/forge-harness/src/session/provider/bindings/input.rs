//! Build native prompts and steering requests from admitted submissions.

use forge_provider_api::submission::SendTracker;
use forge_provider_bindings::input::input_rejection;

use super::super::{ProviderPrompt, submission::Submission};
use super::*;
use crate::session::approvals::provider::{ProviderOwner, ProviderPermissionContext};

impl Provider {
    /// Submit the session's admitted input through the provider interface.
    pub(crate) async fn turn_start(
        &self,
        prompt: ProviderPrompt,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        let _send_worker = prompt.request.send_tracker.observe_worker();
        let identity = prompt.request.thread().map_err(|error| {
            ProviderError::InputNotConsumed(Some(Box::new(failure_with_source(
                ProviderOperation::TurnStart,
                ProviderErrorKind::Rejected,
                error,
            ))))
        })?;
        let _admission = self.provider_shared().await;
        if self.closed.load(std::sync::atomic::Ordering::Acquire) {
            return Err(ProviderError::InputNotConsumed(Some(Box::new(failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::Rejected,
            )))));
        }
        let _thread_lock = self.lock_thread_shared(&identity).await;
        let thread = self.thread(identity.clone()).await;
        let send_lock = thread.send_lock.lock().await;
        let (prepared, submission) = build_prompt(self, &identity, &thread, prompt, scope)
            .await
            .map_err(|error| ProviderError::InputNotConsumed(Some(Box::new(error))))?;
        let AdmittedPrompt {
            binding,
            request,
            context,
        } = prepared.admit(&submission)?;
        let sent_context = request.context.clone();
        drop(send_lock);
        // The dispatch slot and the invocation's cancellation now guard the native send, so
        // configuration, close, and shutdown need not wait for the provider's reply.
        drop(_thread_lock);
        drop(_admission);
        let native_scope = request.scope.clone();
        let result = super::super::operation::run(
            ProviderOperation::TurnStart,
            &context,
            native_scope.clone().into(),
            Some(binding.clone()),
            self.binding_collection
                .session(&binding)
                .turn_start(context.clone(), *request),
        )
        .await
        .map_err(|error| input_rejection(ProviderOperation::TurnStart, error));
        match result {
            Ok(()) => {}
            Err(primary @ ProviderError::InputNotConsumed(_)) => {
                // Negative delivery evidence does not prove an allocated native scope has collected.
                let collected = self.cancel_unsent_invocation(&native_scope, None).await;
                let collected = match collected {
                    Ok(()) => {
                        let rejected = ProviderOperationError::new(
                            ProviderOperation::TurnStart,
                            ProviderErrorKind::Rejected,
                        );
                        let failure = match &primary {
                            ProviderError::InputNotConsumed(Some(cause)) => match cause.as_ref() {
                                ProviderError::Failure { failure, .. } => *failure,
                                _ => rejected,
                            },
                            _ => rejected.at_phase(
                                forge_provider_api::ProviderPhase::ReadingResult,
                                forge_provider_api::FailureDisposition::Unchanged,
                            ),
                        };
                        crate::history::HistoryStore::persist_unconsumed_turn(
                            &self.root,
                            native_scope,
                            failure,
                            crate::clock::now_ms(),
                        )
                        .await
                        .map_err(super::super::submission::submission_error)
                    }
                    Err(error) => Err(error),
                };
                return match collected {
                    Ok(()) => Err(primary),
                    Err(cleanup) => Err(primary.with_secondary(cleanup)),
                };
            }
            Err(error) => return Err(error),
        }
        // Resend the context until the provider confirms the input.
        thread
            .accepted_context
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .record_accepted(&sent_context);
        Ok(())
    }

    /// Send a queued steer to its original thread and invocation.
    pub(crate) async fn turn_steer(
        &self,
        identity: &ThreadIdentity,
        scope: forge_provider_api::InvocationScope,
        submission: &Arc<Submission>,
        send_tracker: &SendTracker,
    ) -> Result<(), ProviderError> {
        let admission = self.provider_shared().await;
        let thread_lock = self.lock_thread_shared(identity).await;
        let (binding, request) = prepare_steering(self, identity, scope, submission, send_tracker)
            .await
            .map_err(|error| {
                ProviderError::InputNotConsumed(Some(Box::new(
                    error.for_operation(ProviderOperation::TurnSteer),
                )))
            })?;
        let operation = OperationControl::fresh(ProviderOperation::TurnSteer)?;
        let context = operation.context();
        // Release admission before the native steer, as `turn_start` does. Some providers answer
        // a steer only when the whole turn ends, and holding admission that long would queue
        // configuration and close behind it. The steered invocation stays registered, so close and
        // shutdown still cancel it and native close ends the outstanding steer.
        drop(thread_lock);
        drop(admission);
        super::super::operation::run(
            ProviderOperation::TurnSteer,
            &context,
            request.scope.clone().into(),
            Some(binding.clone()),
            self.binding_collection
                .session(&binding)
                .turn_steer(context.clone(), request),
        )
        .await
        .map_err(|error| input_rejection(ProviderOperation::TurnSteer, error))
    }
}

/// Retain a native request and its invocation until it can be sent.
struct PreparedPrompt {
    binding: BindingId,
    request: Box<forge_provider_api::PromptRequest>,
    callbacks: Arc<super::super::turn_callbacks::TurnCallbacks>,
}

impl PreparedPrompt {
    /// Admit the original journal attempt before handing any request to the native adapter.
    fn admit(self, submission: &Submission) -> Result<AdmittedPrompt, ProviderError> {
        let prepare = |error| ProviderError::InputNotConsumed(Some(Box::new(error)));
        if self.request.submission_id != *submission.receipt_id() {
            return Err(prepare(failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::WrongInvocation,
            )));
        }
        submission
            .record()
            .map_err(super::super::submission::submission_error)
            .and_then(|record| record.send_state.require_prepared())
            .map_err(prepare)?;
        let operation = OperationControl::fresh(ProviderOperation::TurnStart).map_err(prepare)?;
        self.callbacks.request_native_input()?;
        Ok(AdmittedPrompt {
            binding: self.binding,
            request: self.request,
            context: operation.context(),
        })
    }
}

/// A prompt ready to send with its native operation context.
struct AdmittedPrompt {
    binding: BindingId,
    request: Box<forge_provider_api::PromptRequest>,
    context: forge_provider_api::OperationContext,
}

/// Build the native prompt, open its binding and register its callbacks.
async fn build_prompt(
    provider: &Provider,
    identity: &ThreadIdentity,
    thread: &Arc<ProviderThread>,
    mut prompt: ProviderPrompt,
    scope: forge_provider_api::InvocationScope,
) -> Result<(PreparedPrompt, Arc<Submission>), ProviderError> {
    let request = &prompt.request;
    let session_permissions = prompt
        .tools
        .session_permissions
        .clone()
        .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderErrorKind::Rejected))?;
    if identity != &scope.thread() {
        return Err(forge_provider_api::lifecycle::LifecycleError::OwnershipMismatch.into());
    }
    let submission = request
        .submission
        .as_ref()
        .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderErrorKind::Rejected))?;
    submission
        .validate_send(&request.submission_scope())
        .map_err(super::super::submission::submission_error)?;
    let prepared_attachments = prepare_attachments(
        request.input.clone(),
        provider.binding_collection.lease().adapter().image_input(),
        ProviderOperation::TurnStart,
    )
    .await?;
    let input = neutralized_input(request.input.normalized());
    let mut recovered_inputs = Vec::with_capacity(request.pending_inputs.len());
    let recovered_image_input = provider
        .binding_collection
        .lease()
        .adapter()
        .recovered_image_input();
    for pending in request.pending_inputs.iter() {
        recovered_inputs.push(forge_provider_api::RecoveredInput {
            input: neutralized_input(pending.normalized()),
            attachments: prepare_attachments(
                pending.clone(),
                recovered_image_input,
                ProviderOperation::TurnStart,
            )
            .await?,
        });
    }
    provider.admit_binding_open(identity)?;
    let access = prompt.access();
    let bound = provider
        .open_binding(identity, thread, request, &access)
        .await?;
    let binding = &bound.binding;

    let previous = thread
        .turn_callbacks
        .lock()
        .await
        .get(&scope.turn_id)
        .cloned();
    if let Some(previous) = previous {
        if previous.call_pending() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::Rejected,
            ));
        }
        // A settled attempt cannot authorize callbacks against its replacement's policy.
        previous.cancel();
    }
    thread
        .event_progress
        .state
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .ownership()
        .ok_or_else(|| {
            ProviderError::Execution(forge_provider_api::ExecutionError::ownership_conflict())
        })?
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .register_turn(scope.clone())?;
    let agent_overrides = if provider
        .descriptor()
        .capability
        .integration
        .native_resources
    {
        let resource_error = |_| failure(ProviderOperation::TurnStart, ProviderErrorKind::Rejected);
        let resources = match &bound.resources {
            Some(resources) => resources.clone(),
            None => crate::settings::load_resource_overrides(
                &provider.root,
                request.into(),
                provider.descriptor(),
                None,
            )
            .map(Arc::new)
            .map_err(resource_error)?,
        };
        // Retained skill and server choices need not freeze per-turn role choices.
        if !scope.thread().is_root() || !resources.native_agents {
            Default::default()
        } else if bound.resources.is_none() {
            resources.agent_overrides.clone()
        } else {
            crate::session::agents::preferences::load(
                &provider.root,
                &request.workspace,
                provider.descriptor().kind.as_str(),
            )
            .map_err(resource_error)?
        }
    } else {
        Default::default()
    };
    let sink = super::super::HarnessEventSink::new(
        scope.clone().into(),
        thread.event_progress.sender.clone(),
    );
    let context = &mut prompt.tools;
    context.invocation = Some(scope.clone());
    if scope.thread().is_root() {
        context.report = Some(Arc::new(crate::session::tools::report::Scope::new(
            provider.root.clone(),
            session_permissions.clone(),
            sink.clone(),
        )));
    }
    let directory_policy =
        session_permissions.directory_policy(Some(&provider.root), request, context.amendment());
    if let Some(checks) = &context.checks {
        context.checks = Some(
            checks
                .bind_invocation(scope.clone(), directory_policy.clone(), sink.clone())
                .map_err(|error| {
                    super::super::lifecycle_error::classify(ProviderOperation::TurnStart, error)
                })?,
        );
    }
    context.bind_callback_state();
    let tools = context.tool_definitions(scope.thread().is_root());
    let instructions = {
        let sections = prompt.standing_sections(&tools, &access);
        let context = thread
            .accepted_context
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        // Bundled Antigravity can compact without notifying the client.
        if provider.descriptor().kind.as_str() == "antigravity" {
            context.all(sections)
        } else {
            context.pending(sections)
        }
    };
    let mut context = prompt.tools;
    let permissions = Arc::new(
        ProviderPermissionContext::new(
            session_permissions,
            directory_policy,
            request.approval_mode,
            sink.clone(),
            ProviderOwner {
                closed: provider.closed.clone(),
                registry: provider.binding_collection.registry(&binding.id)?,
            },
            &context,
            &tools,
        )
        .map_err(|error| {
            failure_with_source(
                ProviderOperation::TurnStart,
                ProviderErrorKind::Rejected,
                error,
            )
        })?,
    );
    context.file_permissions = Some(permissions.clone());
    let binding_tools = thread.endpoint.get().map(|binding| binding.tools.clone());
    let callbacks = Arc::new(super::super::turn_callbacks::TurnCallbacks::new(
        binding.id.clone(),
        scope.clone(),
        request,
        context,
        &tools,
        super::super::turn_callbacks::TurnCallbackResources {
            provider_closed: provider.closed.clone(),
            provider_id: provider.descriptor().kind.clone(),
            permissions: permissions.clone(),
            binding_tools,
            events: sink,
        },
    ));
    thread
        .turn_callbacks
        .lock()
        .await
        .insert(scope.turn_id.clone(), callbacks.clone());
    let configuration = forge_provider_api::InvocationConfiguration {
        agent_overrides,
        model: request.model_selection(),
        access,
        approval: request.approval_mode,
    };
    let native_receipt = submission.receipt_for_attempt()?;
    let submission_id = native_receipt.id().clone();
    let attempt_id = native_receipt.attempt_id()?;
    let send = submission.track_send(&request.send_tracker, binding.id.clone(), scope.clone())?;
    let prepared = PreparedPrompt {
        binding: binding.id.clone(),
        callbacks: Arc::clone(&callbacks),
        request: Box::new(forge_provider_api::PromptRequest {
            configuration,
            tools,
            tool_endpoint: None,
            resource_lease: None,
            thread_id: scope.thread_id.clone(),
            turn_id: scope.turn_id.clone(),
            scope,
            execution: forge_provider_api::ExecutionMode::Default,
            attempt_id,
            submission_id,
            send,
            input,
            recovered_inputs,
            context: instructions,
            attachments: prepared_attachments,
            receipt: native_receipt,
            permissions,
            provider_tools: callbacks.clone(),
            turn_guard: callbacks,
        }),
    };
    Ok((prepared, submission.clone()))
}

/// Prepare steering without changing the original invocation or inventing receipt identities.
async fn prepare_steering(
    provider: &Provider,
    identity: &ThreadIdentity,
    scope: forge_provider_api::InvocationScope,
    submission: &Arc<Submission>,
    send_tracker: &SendTracker,
) -> Result<(BindingId, forge_provider_api::SteeringRequest), ProviderError> {
    if provider.closed.load(std::sync::atomic::Ordering::Acquire) {
        return Err(failure(
            ProviderOperation::TurnSteer,
            ProviderErrorKind::Rejected,
        ));
    }
    if identity != &scope.thread() {
        return Err(forge_provider_api::lifecycle::LifecycleError::OwnershipMismatch.into());
    }
    let thread = provider
        .threads
        .lock()
        .await
        .get(identity)
        .cloned()
        .ok_or_else(|| {
            failure(
                ProviderOperation::TurnSteer,
                ProviderErrorKind::SessionMissing,
            )
        })?;
    let native = thread.open_binding.get().ok_or_else(|| {
        failure(
            ProviderOperation::TurnSteer,
            ProviderErrorKind::SessionMissing,
        )
    })?;
    let callbacks = thread
        .turn_callbacks
        .lock()
        .await
        .get(&scope.turn_id)
        .cloned()
        .ok_or_else(|| failure(ProviderOperation::TurnSteer, ProviderErrorKind::Rejected))?;
    callbacks.require_scope(&scope)?;
    submission
        .validate_send(&callbacks.submission_scope)
        .map_err(super::super::submission::submission_error)?;
    let record = submission.record().map_err(|error| {
        failure_with_source(
            ProviderOperation::TurnSteer,
            ProviderErrorKind::Persistence,
            error,
        )
    })?;
    let normalized = record.request.input.normalized();
    let attachments = prepare_attachments(
        record.request.input.clone(),
        provider.binding_collection.lease().adapter().image_input(),
        ProviderOperation::TurnSteer,
    )
    .await?;
    let receipt = submission.receipt_for_attempt()?;
    let send = submission.track_send(send_tracker, native.binding.id.clone(), scope.clone())?;
    submission
        .claim_steering(&provider.root, scope.clone(), receipt.attempt_id()?)
        .await
        .map_err(super::super::submission::submission_error)?;
    Ok((
        native.binding.id.clone(),
        forge_provider_api::SteeringRequest {
            scope,
            receipt,
            send: Some(send),
            input: neutralized_input(normalized),
            attachments,
        },
    ))
}

fn neutralized_input(
    mut input: forge_provider_api::forge::TurnInput,
) -> forge_provider_api::forge::TurnInput {
    use forge_provider_api::PromptInput;
    use forge_provider_api::forge::neutralize;
    input.map_user_input(|user| match user {
        PromptInput::Text(text) => PromptInput::Text(neutralize(&text).into_owned()),
        PromptInput::Skill { name, arguments } => PromptInput::Skill {
            name,
            arguments: neutralize(&arguments).into_owned(),
        },
    });
    input
}

/// Resolve admitted attachments on the blocking pool before any native dispatch.
pub(super) async fn prepare_attachments(
    input: ProviderInput,
    image_input: forge_provider_api::input::ImageInput,
    operation: ProviderOperation,
) -> Result<Arc<[forge_provider_api::FileAttachment]>, ProviderError> {
    tokio::task::spawn_blocking(move || {
        let mut labels = crate::attachment::AttachmentLabels::default();
        input
            .attachments()
            .iter()
            .map(|attachment| {
                labels.prepare(attachment, image_input).map_err(|error| {
                    ProviderError::InputNotConsumed(Some(Box::new(ProviderError::from_failure(
                        ProviderOperationError::new(operation, ProviderErrorKind::Rejected)
                            .at_phase(
                                forge_provider_api::ProviderPhase::TransportSetup,
                                forge_provider_api::FailureDisposition::Unchanged,
                            ),
                        Some(format!("{error:#}")),
                    ))))
                })
            })
            .collect::<Result<Arc<[_]>, ProviderError>>()
    })
    .await
    .map_err(|error| failure_with_source(operation, ProviderErrorKind::Runtime, error))?
}
