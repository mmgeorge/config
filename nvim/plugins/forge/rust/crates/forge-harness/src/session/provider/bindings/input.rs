//! Build native prompts and steering requests from admitted submissions.

use forge_provider_bindings::input::{SendReceipt, SteeringHandoff, input_rejection};
use tracing::Instrument;

use super::*;

impl Provider {
    /// Submit the session's admitted input through the provider interface.
    pub(crate) async fn turn_start(
        &self,
        request: ProviderRequest,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        let _send_worker = request.send_tracker.observe_worker();
        let identity = request.thread().map_err(|error| {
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
        let (prepared, submission) = build_prompt(self, &identity, &thread, &request, scope)
            .await
            .map_err(|error| ProviderError::InputNotConsumed(Some(Box::new(error))))?;
        let AdmittedPrompt {
            binding,
            request,
            context,
            send_guard,
        } = prepared.admit(submission.clone())?;
        let sent_context = request.context.clone();
        drop(send_lock);
        // The dispatch slot and the invocation's cancellation now guard the native send, so
        // configuration, close, and shutdown need not wait for the provider's reply.
        drop(_thread_lock);
        drop(_admission);
        let native_scope = request.scope.clone();
        let result = super::super::operation::observe(
            &self.operations,
            ProviderOperation::TurnStart,
            &context,
            native_scope.clone().into(),
            Some(binding.clone()),
            self.binding_collection
                .send_prompt(context.clone(), &binding, *request),
        )
        .await
        .map_err(|error| input_rejection(ProviderOperation::TurnStart, error));
        let accepted = match result {
            Ok(accepted) => accepted,
            Err(primary @ ProviderError::InputNotConsumed(_)) => {
                drop(send_guard);
                // Negative delivery evidence does not prove an allocated native scope has collected.
                let collected = self
                    .collect_unconsumed_invocation(
                        &native_scope,
                        OperationControl::cancellation_collection()?,
                        None,
                    )
                    .await;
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
                                forge_provider_api::ProviderPhase::Observation,
                                forge_provider_api::FailureDisposition::Unchanged,
                            ),
                        };
                        crate::history::HistoryStore::persist_unconsumed_turn(
                            &self.root,
                            native_scope,
                            failure,
                            super::super::retry::now_ms(),
                        )
                        .await
                        .map_err(super::super::submission::submission_error)
                    }
                    Err(error) => Err(error),
                };
                return match collected {
                    Ok(()) => Err(primary),
                    Err(cleanup) => Err(ProviderError::Combined {
                        primary: Box::new(primary),
                        secondary: vec![cleanup],
                    }),
                };
            }
            Err(error) => return Err(error),
        };
        if accepted == SendReceipt::Mismatched {
            return self.invalid_acceptance(&binding).await;
        }
        // Resend the context until the provider confirms the input.
        thread.accepted_context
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
        input: super::super::SteeringInput,
        publication: Option<Arc<tokio::sync::Notify>>,
    ) -> Result<(), ProviderError> {
        let admission = self.provider_shared().await;
        let thread_lock = self.lock_thread_shared(identity).await;
        let (binding, mut request) =
            prepare_steering(self, identity, scope, input)
                .await
                .map_err(|error| {
                    ProviderError::InputNotConsumed(Some(Box::new(
                        error.for_operation(ProviderOperation::TurnSteer),
                    )))
                })?;
        let handoff = SteeringHandoff::attach(&binding, &mut request, publication)?;
        let operation = OperationControl::fresh(ProviderOperation::TurnSteer)?;
        let context = operation.context();
        // Release admission before the native steer, as `turn_start` does. Some providers answer
        // a steer only when the whole turn ends, and holding admission that long would queue
        // configuration and close behind it. The steered invocation stays registered, so close and
        // shutdown still cancel it and native close ends the outstanding steer.
        drop(thread_lock);
        drop(admission);
        let work = super::super::operation::observe(
            &self.operations,
            ProviderOperation::TurnSteer,
            &context,
            request.scope.clone().into(),
            Some(binding.clone()),
            self.binding_collection
                .send_steering(context.clone(), &binding, request),
        );
        if handoff.observe(work).await? == SendReceipt::Mismatched {
            return self.invalid_acceptance(&binding).await;
        }
        Ok(())
    }

    /// Retract the exact checked cancelled submission without selecting current history.
    pub async fn input_retract(
        &self,
        context: forge_provider_api::OperationContext,
        identity: &ThreadIdentity,
        request: forge_provider_api::InputRetractRequest,
    ) -> Result<forge_provider_api::InputRetractOutcome, ProviderError> {
        let thread = self
            .threads
            .lock()
            .await
            .get(identity)
            .cloned()
            .ok_or_else(|| {
                failure(
                    ProviderOperation::InputRetract,
                    ProviderErrorKind::SessionMissing,
                )
            })?;
        let bound = thread.open_binding.get().ok_or_else(|| {
            failure(
                ProviderOperation::InputRetract,
                ProviderErrorKind::SessionMissing,
            )
        })?;
        // Retracting a turn can also remove the context delivered with it.
        thread.clear_context();
        super::super::operation::observe(
            &self.operations,
            ProviderOperation::InputRetract,
            &context,
            request.scope.clone().into(),
            Some(bound.binding.id.clone()),
            self.binding_collection
                .session(&bound.binding.id)
                .input_retract(context.clone(), request),
        )
        .await
    }

    /// Fence a provider that acknowledges a different normalized input than was admitted.
    async fn invalid_acceptance(&self, binding: &BindingId) -> Result<(), ProviderError> {
        let primary = ProviderError::Execution(
            forge_provider_api::lifecycle::ExecutionError::ownership_conflict(),
        );
        let context = OperationControl::fresh(ProviderOperation::ThreadClose)?.context();
        let span = self
            .register_binding_operation(&context, binding, None)
            .await?;
        let close = self
            .binding_collection
            .session(binding)
            .thread_close(context);
        match trace(ProviderOperation::ThreadClose, close)
            .instrument(span)
            .await
        {
            Ok(()) => Err(primary),
            Err(cleanup) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![cleanup],
            }),
        }
    }
}

/// Retain a native request and its invocation until it can be sent.
struct PreparedPrompt {
    binding: BindingId,
    request: Box<forge_provider_api::PromptRequest>,
    invocation: Arc<super::super::host_invocation::HostInvocation>,
}

impl PreparedPrompt {
    /// Admit the original journal attempt before handing any request to the native adapter.
    fn admit(
        self,
        submission: Arc<super::super::submission::Submission>,
    ) -> Result<AdmittedPrompt, ProviderError> {
        let prepare = |error| ProviderError::InputNotConsumed(Some(Box::new(error)));
        if self.request.submission_id != *submission.receipt_id() {
            return Err(prepare(failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::WrongInvocation,
            )));
        }
        let send_guard = submission.begin_prompt().map_err(|error| {
            prepare(super::super::lifecycle_error::classify(
                ProviderOperation::TurnStart,
                error,
            ))
        })?;
        let operation = OperationControl::fresh(ProviderOperation::TurnStart).map_err(prepare)?;
        self.invocation.request_native_input()?;
        Ok(AdmittedPrompt {
            binding: self.binding,
            request: self.request,
            context: operation.context(),
            send_guard,
        })
    }
}

/// Own a prompt's dispatch slot and native operation context.
struct AdmittedPrompt {
    binding: BindingId,
    request: Box<forge_provider_api::PromptRequest>,
    context: forge_provider_api::OperationContext,
    send_guard: super::super::submission::SendGuard,
}

/// Build the native prompt, open its binding and register its callbacks.
async fn build_prompt(
    provider: &Provider,
    identity: &ThreadIdentity,
    thread: &Arc<ProviderThread>,
    request: &ProviderRequest,
    scope: forge_provider_api::InvocationScope,
) -> Result<(PreparedPrompt, Arc<super::super::submission::Submission>), ProviderError> {
    let session_permissions = match request.control_context.as_ref() {
        Some(context) if context.permission_required => {
            context.session_permissions.as_ref().ok_or_else(|| {
                failure(ProviderOperation::TurnStart, ProviderErrorKind::Rejected)
            })?
        }
        context => context
            .and_then(|context| context.session_permissions.as_ref())
            .unwrap_or(&provider.permissions),
    };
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
        provider.binding_collection
            .lease()
            .adapter()
            .image_input(),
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
    let bound = provider.open_binding(identity, thread, request).await?;
    let binding = &bound.binding;

    let previous = thread.invocations.lock().await.get(&scope.turn_id).cloned();
    if let Some(previous) = previous {
        if previous.foreground_pending() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::Rejected,
            ));
        }
        // A settled attempt cannot authorize callbacks against its replacement's policy.
        previous.cancel();
    }
    thread.observation
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .ownership()
        .ok_or_else(|| {
            ProviderError::Execution(forge_provider_api::ExecutionError::ownership_conflict())
        })?
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .register_turn(scope.clone())?;
    let (skills, agent_overrides) = if provider.descriptor().capability.integration.native_resources
    {
        let resource_error =
            |_| failure(ProviderOperation::TurnStart, ProviderErrorKind::Rejected);
        let resources = if let Some(resources) = &bound.resources {
            resources.clone()
        } else if request.mode == super::super::PromptMode::Background {
            Arc::new(crate::settings::SessionResources::default())
        } else {
            Arc::new(
                crate::settings::SessionResources::load(
                    provider.providers,
                    &provider.root,
                    request.into(),
                    provider.descriptor(),
                )
                .map_err(resource_error)?,
            )
        };
        let skills = session_permissions
            .skills(request, &resources.selected_skill)
            .map_err(resource_error)?;
        // Retained skill and server catalogs need not freeze per-turn role choices.
        let overrides = if !scope.thread().is_root()
            || request.mode == super::super::PromptMode::Background
            || !resources.native_agents
        {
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
        };
        (Some(skills), overrides)
    } else {
        (None, Default::default())
    };
    let sink = super::super::HarnessEventSink::new(scope.clone().into(), thread.sender.clone());
    let mut context = request
        .control_context
        .clone()
        .unwrap_or_else(|| crate::session::tools::ControlTurnContext::inactive(request.mode));
    context.question_invocation = Some(scope.clone());
    if scope.thread().is_root() && request.mode != super::super::PromptMode::Background {
        context.report = Some(Arc::new(crate::session::tools::report::Scope::new(
            provider.root.clone(),
            session_permissions.clone(),
            sink.clone(),
        )));
    }
    if let Some(checks) = &context.checks {
        context.checks = Some(
            checks
                .bind_invocation(scope.clone(), sink.clone())
                .map_err(|error| {
                    super::super::lifecycle_error::classify(ProviderOperation::TurnStart, error)
                })?,
        );
    }
    context.bind_callback_state();
    let directories = session_permissions
        .directories(Some(&provider.root), request, &scope)
        .map_err(|error| {
            super::super::lifecycle_error::classify(ProviderOperation::TurnStart, error)
        })?;
    if let Some(lsp) = &context.lsp {
        let protected_path = session_permissions
            .store()
            .read()
            .map_err(|_| {
                failure_with_source(
                    ProviderOperation::TurnStart,
                    ProviderErrorKind::Rejected,
                    ProviderLockError("permission store"),
                )
            })?
            .open()
            .0
            .into();
        lsp.bind_mutation_policy(directories.policy(), protected_path)
            .map_err(|error| {
                super::super::lifecycle_error::classify(ProviderOperation::TurnStart, error)
            })?;
    }
    let tools = context.tool_definitions(scope.thread().is_root());
    let turn_context = {
        let sections = request.standing_sections(&tools);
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
    let permissions = Arc::new(
        crate::session::approvals::provider::ProviderPermissionContext::new(session_permissions.clone())
            .with_ownership(provider.binding_collection.registry(&binding.id)?)
            .with_host_tools(&tools)
            .track_tool_work(context.tool_admission.clone()),
    );
    permissions
        .bind_provider_fence(provider.closed.clone())
        .map_err(|error| {
            super::super::lifecycle_error::classify(ProviderOperation::TurnStart, error)
        })?;
    permissions
        .configure(
            identity.clone(),
            request.approval_mode,
            request.workspace.clone(),
            Some(sink.clone()),
        )
        .map_err(|error| {
            failure_with_source(
                ProviderOperation::TurnStart,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
    // Background generation returns text only, so every native tool request is rejected.
    if request.mode == super::super::PromptMode::Background {
        permissions.deny_all_tools().map_err(|error| {
            failure_with_source(
                ProviderOperation::TurnStart,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
    }
    permissions.bind_context(Some(&context)).map_err(|error| {
        failure_with_source(
            ProviderOperation::TurnStart,
            ProviderErrorKind::Rejected,
            error,
        )
    })?;
    context.file_permissions = Some(permissions.clone());
    let binding_control = thread.endpoint.get().map(|binding| binding.control.clone());
    let invocation = Arc::new(super::super::host_invocation::HostInvocation::new(
        binding.id.clone(),
        scope.clone(),
        request,
        context.clone(),
        &tools,
        super::super::host_invocation::HostInvocationResources {
            provider_closed: provider.closed.clone(),
            provider_id: provider.descriptor().kind.clone(),
            permissions: permissions.clone(),
            directories: Some(directories),
            binding_control,
            events: sink,
            skills,
        },
    ));
    thread.invocations
        .lock()
        .await
        .insert(scope.turn_id.clone(), invocation.clone());
    let configuration = forge_provider_api::InvocationConfiguration {
        agent_overrides,
        model: request.model_selection(),
        access: request.provider_access(),
        approval: request.approval_mode,
    };
    let native_receipt = submission.receipt_for_attempt()?;
    let submission_id = native_receipt.id().clone();
    let attempt_id = native_receipt.attempt_id()?;
    let send =
        submission.track_send(&request.send_tracker, binding.id.clone(), scope.clone())?;
    let prepared = PreparedPrompt {
        binding: binding.id.clone(),
        invocation: Arc::clone(&invocation),
        request: Box::new(forge_provider_api::PromptRequest {
            configuration,
            tools,
            tool_endpoint: None,
            resource_lease: None,
            thread_id: scope.thread_id.clone(),
            turn_id: scope.turn_id.clone(),
            scope,
            execution: request.mode.execution(),
            attempt_id,
            submission_id,
            send,
            input: {
                let mut input = input;
                crate::session::TaskStart::announce(context.task_start.as_ref(), &mut input);
                input
            },
            recovered_inputs,
            context: turn_context,
            attachments: prepared_attachments,
            receipt: native_receipt,
            permissions,
            provider_tools: invocation.clone(),
            turn_control: invocation,
        }),
    };
    Ok((prepared, submission.clone()))
}


/// Prepare steering without changing the original invocation or inventing receipt identities.
async fn prepare_steering(
    provider: &Provider,
    identity: &ThreadIdentity,
    scope: forge_provider_api::InvocationScope,
    input: super::super::SteeringInput,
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
    let invocation = thread
        .invocations
        .lock()
        .await
        .get(&scope.turn_id)
        .cloned()
        .ok_or_else(|| failure(ProviderOperation::TurnSteer, ProviderErrorKind::Rejected))?;
    invocation.require_scope(&scope)?;
    let receipt = input
        .submission()
        .ok_or_else(|| failure(ProviderOperation::TurnSteer, ProviderErrorKind::Rejected))?;
    let (source, normalized, attachments) = {
        receipt
            .validate_send(&invocation.submission_scope)
            .map_err(super::super::submission::submission_error)?;
        let record = receipt.record().map_err(|error| {
            failure_with_source(
                ProviderOperation::TurnSteer,
                ProviderErrorKind::Persistence,
                error,
            )
        })?;
        let normalized = record.request.input.normalized();
        let attachments = prepare_attachments(
            record.request.input.clone(),
            provider.binding_collection
                .lease()
                .adapter()
                .image_input(),
            ProviderOperation::TurnSteer,
        )
        .await?;
        let send_receipt = receipt.receipt_for_attempt()?;
        receipt.claim_steering(&provider.root, scope.clone(), send_receipt.attempt_id()?)
            .await
            .map_err(super::super::submission::submission_error)?;
        (
            forge_provider_api::SteeringSource::Tracked {
                receipt: send_receipt,
            },
            normalized,
            attachments,
        )
    };
    Ok((
        native.binding.id.clone(),
        forge_provider_api::SteeringRequest {
            scope,
            source,
            send: None,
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
                        ProviderOperationError::new(operation, ProviderErrorKind::Rejected).at_phase(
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
