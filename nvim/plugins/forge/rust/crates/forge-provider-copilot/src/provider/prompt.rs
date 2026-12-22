//! Prepare and drive the initial prompt through native completion.

use super::callbacks::{CallbackRouter, InvocationCallbacks, NativeCallbackRouter};
use super::configure::resolve_model_selection;
use super::turn::CopilotTurnDriver;
use super::{ActiveExecution, CopilotProvider};
use crate::events::decoder::CopilotEventDecoder;
use crate::handle::CopilotSession;
use crate::input::{self, NativeDeliveryBoundary};
use crate::transport::wire::{Identity, fields};
use crate::turn::{CopilotTurnEvent, CopilotTurnEventGuard};
use copilot_sdk::rpc::{CommandsInvokeRequest, SlashCommandInvocationResult};
use copilot_sdk::session::Session;
use forge_provider_api::SessionHistory;
use forge_provider_api::completion::ProviderCompletion;
use forge_provider_api::input::{MessageInput, PromptInput};
use forge_provider_api::session::{BindingId, InputAcceptance, PromptRequest};
use forge_provider_api::submission::InputReceipt;
use forge_provider_api::turn_control::TurnControl;
use forge_provider_api::{
    ProviderCapability, ProviderError, ProviderRuntime,
    error::{ProviderFailure, ProviderFailureKind, ProviderOperation},
};
use forge_provider_runtime::error::failure;
use forge_provider_runtime::error::{LockUnpoisoned, now_ms};
use std::sync::atomic::Ordering;
use std::{collections::HashSet, sync::Arc, time::Instant};
use tokio::sync::Mutex;

impl CopilotProvider {
    pub(super) async fn submit(
        &self,
        binding: &BindingId,
        request: PromptRequest,
        pending: &forge_provider_runtime::pending_input::PendingInput,
    ) -> Result<InputAcceptance, ProviderError> {
        let state = self.binding(binding, ProviderOperation::TurnStart).await?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        crate::operation::check()
            .map_err(|cause| ProviderError::PreparationFailed(Box::new(cause)))?;
        let weak_state = Arc::downgrade(&state);
        let target_scope = request.scope.clone();
        crate::operation::fence(move || {
            if let Some(state) = weak_state.upgrade() {
                let _ = state.turn.request_stop_for(&target_scope);
            }
        });
        let _admission = tokio::select! {
            biased;
            _ = pending.cancelled() => {
                pending.check_admission(ProviderOperation::TurnStart)?;
                unreachable!("pending cancellation is sticky");
            }
            admission = state.admission.lock() => admission,
        };
        pending.check_admission(ProviderOperation::TurnStart)?;
        if self.closed.load(Ordering::Acquire) || state.closing.load(Ordering::Acquire) {
            return Err(ProviderError::from(
                ProviderFailure::new(
                    ProviderOperation::TurnStart,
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
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::BindingInvalidated,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            ));
        }
        if state.settlements.lock().await.contains_key(&request.scope) {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        let submission_id = request.submission_id.clone();
        let attempt_id = request.attempt_id.clone();
        let isolated_text = matches!(
            state.request.lock().await.history,
            SessionHistory::Temporary
        );
        if isolated_text && (!request.tools.is_empty() || request.tool_endpoint.is_some()) {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Policy,
            ));
        }
        let allowed_tools = request
            .tools
            .iter()
            .map(|tool| tool.name.to_owned())
            .collect::<HashSet<_>>();
        if request.scope.thread_id != state.owner
            || request.receipt.id().as_str() != request.submission_id.as_str()
            || request.receipt.attempt_id().map_err(|_| {
                failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::WrongInvocation,
                )
            })? != request.attempt_id
            || !request.dispatch.matches(
                binding,
                &request.scope,
                &request.submission_id,
                &request.attempt_id,
            )
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        self.descriptor()
            .capability
            .validate_access(&request.configuration.access)
            .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Rejected))?;
        if state.stream.lock().await.is_some() {
            return Err(ProviderError::from(
                ProviderFailure::new(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::BindingInvalidated,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            ));
        }
        let previous = {
            let mut active = state.active.lock().await;
            if active.as_ref().is_some_and(|task| !task.task.is_finished()) {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::ExecutionActive,
                ));
            }
            active.take()
        };
        if let Some(previous) = previous {
            match previous.task.await {
                Ok(Ok(())) => {}
                Ok(Err(error)) => return Err(error),
                Err(error) => {
                    return Err(failure(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::Runtime,
                    )
                    .with_source(error));
                }
            }
        }
        let event_sink = state.sink.invocation_sink(&request.scope)?;
        let session = state.session.read().await.clone();
        // The SDK session's own workspace path is Copilot's session-state directory, so the
        // project directory comes from the request that opened this binding.
        let (workspace, delegation) = {
            let binding = state.request.lock().await;
            (
                binding.workspace.clone(),
                super::profile::delegation_enabled(&binding),
            )
        };
        let client = state.runtime.client(&workspace).await?;
        let models = tokio::select! {
            biased;
            _ = pending.cancelled() => {
                pending.check_admission(ProviderOperation::TurnStart)?;
                unreachable!("pending cancellation is sticky");
            }
            models = self.model_catalog.get_or_load(client.models()) => models?,
        };
        let (selected_model, reasoning) = resolve_model_selection(
            &request.configuration.model,
            &models,
            &self.descriptor().capability,
        )
        .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Rejected))?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        session
            .set_model(
                selected_model.as_deref().unwrap_or("auto"),
                reasoning,
                request.configuration.model.context_window.as_deref(),
            )
            .await?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        if delegation {
            session
                .apply_agents(
                    &request.configuration.agent_overrides,
                    ProviderOperation::TurnStart,
                )
                .await?;
            pending.check_admission(ProviderOperation::TurnStart)?;
        }
        let callbacks = InvocationCallbacks {
            agent_sink: delegation.then(|| event_sink.clone()),
            scope: request.scope.clone(),
            generation: 0,
            permissions: request.permissions.clone(),
            tools: request.provider_tools.clone(),
            control: request.turn_control.clone(),
            allowed_tools,
            _resource_lease: request.resource_lease.clone(),
            session_directory: crate::session_directory::SessionDirectory::from_session(&session),
        };
        state.callbacks.install(callbacks).await?;
        let callback_generation = state.callbacks.callbacks(&request.scope).await?.generation;
        let history_repaired = self.sessions.repair(&state.owner).await.is_some();
        if let Err(error) = pending.check_admission(ProviderOperation::TurnStart) {
            state.callbacks.retire_all(&state.binding.id).await?;
            return Err(error);
        }
        let (accepted, acceptance) = tokio::sync::oneshot::channel();
        let turn = state.turn.clone();
        let task_state = state.clone();
        let grant_scope = request.scope.clone();
        let invocation_scope = request.scope.clone();
        let collecting_submission = submission_id.clone();
        state
            .inputs
            .lock()
            .await
            .insert(submission_id.clone(), (request.scope.clone(), attempt_id));
        // A repaired history is reported as a typed notice on this input. Copilot has no
        // mid-session developer channel, so the turn's standing sections and elements travel as
        // one `<forge>` block at the start of the user message.
        let mut request = request;
        if history_repaired {
            request
                .input
                .push_notice(forge_provider_api::forge::Notice::HistoryRepaired);
        }
        let instructions = request.user_message_block();
        let options = TurnOptions {
            delegation,
            workspace,
            reported_event_types: state.reported_event_types.clone(),
            model: selected_model,
            capability: self.descriptor().capability,
            input: request.input,
            recovered: request.recovered_inputs,
            instructions,
            attachments: forge_provider_api::input::MessageInput {
                prompt: String::new(),
                attachments: request.attachments,
            },
            receipt: Some(request.receipt),
            dispatch: Some(request.dispatch),
            submission_id: Some(submission_id.clone()),
            scope: request.scope.clone(),
            accepted: Some(accepted),
        };
        let control: Arc<CallbackRouter> = state.callbacks.clone();
        let (activated, activation) = tokio::sync::oneshot::channel();
        let (registered, registration) = tokio::sync::oneshot::channel();
        let native_operation = crate::operation::current();
        let dispatch_evidence = native_operation.clone();
        let (start_sender, start_receiver) = tokio::sync::oneshot::channel();
        let task = tokio::spawn(crate::operation::scope(native_operation, async move {
            if registration.await.is_err() {
                return Err(ProviderError::Cancelled);
            }
            let native_start = start_receiver.await.map_err(|error| {
                failure(ProviderOperation::TurnStart, ProviderFailureKind::Runtime)
                    .with_source(error)
            })?;
            let guard = match turn.activate(Some(event_sink.clone()), None) {
                Ok(guard) => {
                    let _ = activated.send(Ok(()));
                    guard
                }
                Err(_) => {
                    let error = failure(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::ExecutionActive,
                    );
                    let _ = activated.send(Err(()));
                    return Err(error);
                }
            };
            let result = run(
                &session,
                &guard,
                &native_start,
                options,
                &event_sink,
                control.as_ref(),
                task_state.callbacks.clone(),
            )
            .await;
            let native_result = result;
            task_state
                .callbacks
                .finish_foreground_scope(&grant_scope, callback_generation)
                .await;
            drop(guard);
            native_result
        }));
        let collecting = state.clone();
        let history_sessions = self.sessions.clone();
        let history_session = state.session.read().await.clone();
        let collect_scope = invocation_scope.clone();
        let task = forge_provider_runtime::retained_task::RetainedTask::new(
            ProviderOperation::TurnStart,
            task,
        );
        let driver = Arc::new(CopilotTurnDriver {
            native: task,
            start: Mutex::new(Some(start_sender)),
            state: collecting.clone(),
            sessions: history_sessions,
            session: history_session,
            dispatch: dispatch_evidence,
            submission: collecting_submission.clone(),
        });
        let address = forge_provider_api::TurnAddress {
            scope: collect_scope.clone(),
            thread_id: collect_scope.thread_id.clone(),
            turn_id: collect_scope.turn_id().map_err(|_| {
                failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::WrongInvocation,
                )
            })?,
        };
        let retained = Arc::new(forge_provider_runtime::turn_runner::RetainedTurn::spawn(
            driver,
            collecting.sink.clone(),
            address,
        )?);
        let collecting_turn = retained.clone();
        let collector = tokio::spawn(async move {
            let result = collecting_turn.join().await;
            let rejected = result.as_ref().is_err_and(|error| {
                matches!(
                    error,
                    ProviderError::NotConsumed | ProviderError::PreparationFailed(_)
                )
            }) || collecting
                .unconsumed
                .lock()
                .await
                .contains(&collecting_submission);
            collecting
                .settlements
                .lock()
                .await
                .insert(collect_scope.clone(), result.clone());
            collecting.settled.notify_waiters();
            if rejected
                || result
                    .as_ref()
                    .is_err_and(ProviderError::is_clean_cancellation)
                    && collecting
                        .turn
                        .foreground_anchor()
                        .is_ok_and(|anchor| anchor.is_none())
            {
                Ok(())
            } else {
                result.map(|_| ())
            }
        });
        *state.active.lock().await = Some(ActiveExecution {
            scope: invocation_scope,
            task: collector,
        });
        // Native cancellation now has a stable collector; do not wait for activation or acceptance.
        pending.registered();
        let _ = registered.send(());
        match activation.await {
            Ok(Ok(())) => {}
            Ok(Err(())) => {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::ExecutionActive,
                ));
            }
            Err(error) => {
                return Err(
                    failure(ProviderOperation::TurnStart, ProviderFailureKind::Runtime)
                        .with_source(error),
                );
            }
        }
        drop(_admission);
        match acceptance.await {
            Ok(Ok(())) => {}
            Ok(Err(error)) => return Err(error),
            Err(error) => {
                let failure = ProviderError::Observation(
                    forge_provider_api::ObservationFailure::Disconnected,
                )
                .with_source(error);
                return Err(match retained.join().await {
                    Err(collection) => crate::error::combine(failure, collection),
                    Ok(_) => failure,
                });
            }
        }
        retained.started().await?;
        Ok(InputAcceptance { submission_id })
    }
}

#[derive(Default, serde::Deserialize)]
struct Idle {
    aborted: bool,
}

#[derive(Default)]
struct NativeToolWaits {
    observed: HashSet<String>,
    running: bool,
    incomplete: bool,
    call_finished: Option<Instant>,
    pending_tools: HashSet<String>,
    tool_completed: bool,
    intervals: Vec<(Instant, Instant)>,
}

impl NativeToolWaits {
    fn observe(&mut self, event: &copilot_sdk::SessionEvent, at: Instant) {
        let kind = event.event_type.as_str();
        if event.agent_id.is_some()
            || !matches!(
                kind,
                "model.call_start"
                    | "model.call_finished"
                    | "tool.execution_start"
                    | "tool.execution_complete"
            )
            || !self.observed.insert(event.id.clone())
        {
            return;
        }
        match kind {
            "model.call_start" => {
                self.incomplete |= self.running || !self.pending_tools.is_empty();
                if let Some(start) = self.call_finished.take()
                    && self.tool_completed
                {
                    self.intervals.push((start, at));
                }
                self.running = true;
                self.tool_completed = false;
            }
            "model.call_finished" => {
                self.incomplete |= !self.running;
                self.running = false;
                self.call_finished = Some(at);
            }
            "tool.execution_start" | "tool.execution_complete" => {
                let Some(id) = fields::<Identity>(&event.data).tool_call_id else {
                    self.incomplete = true;
                    return;
                };
                if kind == "tool.execution_start" {
                    self.incomplete |=
                        self.call_finished.is_none() || !self.pending_tools.insert(id.into());
                } else {
                    self.incomplete |= !self.pending_tools.remove(id);
                    self.tool_completed = true;
                }
            }
            _ => unreachable!("non-timing event was filtered"),
        }
    }

    fn finish(self) -> Option<Vec<(Instant, Instant)>> {
        (!self.running
            && !self.incomplete
            && self.call_finished.is_some()
            && self.pending_tools.is_empty()
            && !self.tool_completed)
            .then_some(self.intervals)
    }
}

struct TurnOptions {
    delegation: bool,
    scope: forge_provider_api::InvocationScope,
    /// Project directory of the binding, against which reported paths become relative.
    workspace: String,
    /// The binding's memory of unapplied notification types it has already warned about.
    reported_event_types: crate::events::decoder::ReportedEventTypes,
    model: Option<String>,
    capability: ProviderCapability,
    input: forge_provider_api::forge::TurnInput,
    recovered: Vec<forge_provider_api::session::RecoveredInput>,
    /// The turn's `<forge>` block, which starts the user message.
    instructions: String,
    attachments: MessageInput,
    receipt: Option<Arc<dyn InputReceipt>>,
    /// Confirm the exact tracked input transport handoff independently of acceptance.
    dispatch: Option<forge_provider_api::submission::DispatchReporter>,
    submission_id: Option<forge_provider_api::SubmissionId>,
    accepted: Option<tokio::sync::oneshot::Sender<std::result::Result<(), ProviderError>>>,
}

async fn run(
    session: &Arc<CopilotSession>,
    turn_event_guard: &CopilotTurnEventGuard<'_>,
    native_start: &forge_provider_api::NativeTurnStart,
    mut options: TurnOptions,
    owner_sink: &forge_provider_api::ProviderEventSink,
    control: &dyn TurnControl,
    native_callbacks: Arc<dyn NativeCallbackRouter>,
) -> Result<forge_provider_api::TurnResult, ProviderError> {
    let writer = owner_sink.activity_writer();
    let sink = &writer;
    let turn_event = turn_event_guard.events();
    match (&options.submission_id, &options.receipt) {
        (Some(submission), Some(receipt)) if submission == receipt.id() => {
            normalize_internal(
                turn_event.register_input(
                    &options.scope,
                    forge_provider_api::CoveredInput::new(
                        submission.clone(),
                        receipt.attempt_id()?,
                    ),
                ),
                ProviderOperation::TurnStart,
                ProviderFailureKind::WrongInvocation,
            )?;
        }
        (None, None) => {}
        (Some(_), Some(_) | None) | (None, Some(_)) => {
            return Err(native_failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::WrongInvocation,
            ));
        }
    }
    session.ensure_healthy()?;
    let owned_session = session;
    let session = &session.inner;
    if !owned_session.instructions.lock_unpoisoned().initialized() {
        let sources = crate::transport::request::typed(
            "session.instructions.getSources",
            session.rpc().instructions().get_sources(),
        )
        .await;
        let mut included = Vec::new();
        let mut available = Vec::new();
        if let Ok(result) = sources {
            for source in result.sources {
                if owned_session
                    .disabled_instruction_sources
                    .lock_unpoisoned()
                    .contains(&source.id)
                {
                    continue;
                }
                available.push(source.source_path.clone());
                if source.default_disabled != Some(true)
                    && source.apply_to.as_ref().is_none_or(Vec::is_empty)
                {
                    included.push(source.source_path);
                    included.extend(crate::instructions::copilot_imports(&source.content));
                }
            }
        }
        owned_session.instructions.lock_unpoisoned().initialize(
            included,
            available,
            &options.workspace,
        );
    }
    let output = ProviderCompletion {
        provider_session_id: Some(session.id().to_string().try_into().map_err(|_| {
            native_failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Protocol)
        })?),
        capability: options.capability,
        runtime: ProviderRuntime {
            provider: "Copilot CLI".into(),
            model: options.model.clone(),
        },
        ..Default::default()
    };
    let decoder =
        CopilotEventDecoder::new(sink.invocation_scope()?.clone(), options.workspace.clone())
            .with_spill_directory(owned_session.generation.spill_directory())
            .with_callbacks(native_callbacks.clone())
            .with_history(Arc::downgrade(session))
            .with_agent_dispatch(owned_session.agent_settings.lock().await.dispatch())
            .with_instructions(owned_session.instructions.clone())
            .with_reported_event_types(options.reported_event_types.clone());
    let retained_context = Arc::new(tokio::sync::Mutex::new(
        crate::events::intake::TurnContext {
            decoder,
            output,
            sink: sink.clone(),
        },
    ));
    let mut subscription = owned_session
        .events
        .attach(retained_context.clone())
        .await?;
    let mut active_context = retained_context.lock().await;
    let crate::events::intake::TurnContext {
        decoder, output, ..
    } = &mut *active_context;
    decoder.todos_changed(sink).await?;
    let provider_text = user_text(session, &options.input).await?;
    let provider_text = with_attachment_context(provider_text, &options.attachments.attachments);
    let mut recovered = Vec::new();
    for input in &options.recovered {
        let text = user_text(session, &input.input).await?;
        recovered.push((
            &input.input,
            with_attachment_context(text, &input.attachments),
        ));
    }
    let provider_text = forge_provider_api::input::recovered_text(&provider_text, recovered);
    let prompt = [options.instructions.as_str(), provider_text.as_str()]
        .into_iter()
        .filter(|text| !text.is_empty())
        .collect::<Vec<_>>()
        .join("\n\n");
    let (cursor, anchor) = owned_session.delivery_boundary().await?;
    let attachments = options
        .recovered
        .iter()
        .flat_map(|input| input.attachments.iter())
        .chain(options.attachments.attachments.iter());
    let mut message_prompt = options.attachments.prompt;
    message_prompt.push_str(&prompt);
    let message = input::message(message_prompt, attachments);
    let sending = turn_event_guard
        .send_native(
            cursor.clone(),
            message.prompt.clone(),
            options.submission_id.clone(),
            |authority| async {
                owned_session.ensure_healthy()?;
                control.before_send(&options.scope).await?;
                if let Some(submission) = &options.receipt {
                    input::record_sending(
                        submission,
                        &options.scope,
                        NativeDeliveryBoundary {
                            session_id: session.id().to_string(),
                            cursor: cursor.clone(),
                            anchor: anchor.clone(),
                        },
                        &options.workspace,
                        &message.prompt,
                    )
                    .await?;
                }
                owned_session.ensure_healthy()?;
                let message_id = input::send(
                    session,
                    message,
                    options.dispatch.as_ref(),
                    authority,
                    ProviderOperation::TurnStart,
                )
                .await?;
                if let Some(submission) = &options.receipt {
                    input::record_accepted(
                        submission,
                        &options.scope,
                        session.id().to_string(),
                        &message_id,
                    )
                    .await?;
                }
                Ok(message_id)
            },
        )
        .await;
    if let Err(error) = sending {
        let acceptance_error = error.provider().cloned().unwrap_or_else(|| {
            native_failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
        });
        let acceptance_error =
            if crate::operation::current().is_some_and(|operation| operation.dispatched()) {
                crate::error::after_input_dispatch(acceptance_error, ProviderOperation::TurnStart)
            } else {
                acceptance_error
            };
        if crate::operation::current().is_some_and(|operation| !operation.dispatched())
            && let Some(receipt) = &options.receipt
        {
            receipt
                .clone()
                .record_rejected(acceptance_error.clone())
                .await?;
        }
        if let Some(accepted) = options.accepted.take() {
            let _ = accepted.send(Err(acceptance_error.clone()));
        }
        return Err(acceptance_error);
    }
    if let Some(accepted) = options.accepted.take() {
        let _ = accepted.send(Ok(()));
    }
    let mut provider_aborted = false;
    let mut native_tool_waits = NativeToolWaits::default();
    let processing: std::result::Result<crate::turn::IdleOutcome, ProviderError> = async {
        loop {
            tokio::select! {
                () = turn_event.wait_withdrawal() => return Ok(crate::turn::IdleOutcome::Aborted),
                settled = turn_event.idle_settled() => {
                    normalize_internal(settled, ProviderOperation::TurnStart, ProviderFailureKind::Protocol)?;
                    return normalize_internal(turn_event.terminal_outcome(), ProviderOperation::TurnStart, ProviderFailureKind::Protocol);
                },
                provider_event = subscription.recv() => {
                    let provider_event = provider_event.map_err(|error| {
                        native_failure(ProviderOperation::ThreadClose, ProviderFailureKind::Transport)
                            .with_source(error)
                    })?;
                    let (observed_at_ms, observed_at) = subscription.receipt_time(&provider_event);
                    if crate::events::decoder::child_event(&provider_event) {
                        decoder.decode_at(&provider_event, observed_at_ms, output, sink).await?;
                        continue;
                    }
                    native_tool_waits.observe(&provider_event, observed_at);
                    normalize_internal(turn_event.observe(&provider_event), ProviderOperation::TurnStart, ProviderFailureKind::Protocol)?;
                    if provider_event.agent_id.is_none()
                        && provider_event.event_type == "user.message"
                        && let Some(submission) = fields::<Identity>(&provider_event.data).message_id
                            .map(|message| turn_event.accepted_submission(message))
                            .transpose()
                            .map_err(|error| native_failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol).with_source(error))?
                            .flatten()
                    {
                        decoder.consumed_input(&provider_event, submission, sink).await?;
                    }
                    if provider_event.agent_id.is_none()
                        && provider_event.event_type == "assistant.idle"
                    {
                        provider_aborted |= fields::<Idle>(&provider_event.data).aborted;
                    }
                    if completes_exchange(&provider_event, options.delegation) {
                        let aborted = provider_aborted || fields::<Idle>(&provider_event.data).aborted;
                        if decoder.root_address().is_none() && !aborted {
                            continue;
                        }
                        decoder.decode_at(&provider_event, observed_at_ms, output, sink).await?;
                        output.provider_checkpoint_id = if provider_event.ephemeral == Some(true) {
                            provider_event.parent_id.clone()
                        } else {
                            Some(provider_event.id.clone())
                        };
                        let outcome = if aborted { crate::turn::IdleOutcome::Aborted }
                            else { crate::turn::IdleOutcome::Completed };
                        normalize_internal(turn_event.observe_idle_timestamp(&provider_event, outcome, observed_at_ms), ProviderOperation::TurnStart, ProviderFailureKind::Protocol)?;
                        continue;
                    }
                    if provider_event.event_type == "session.todos_changed" {
                        decoder.todos_changed(sink).await?;
                        continue;
                    }
                    if provider_event.agent_id.is_none() && provider_event.event_type == "assistant.turn_start" {
                        native_start.observed(observed_at_ms).await?;
                    }
                    decoder.decode_at(&provider_event, observed_at_ms, output, sink).await?;
                    // An abort that discards still-queued input is terminal once no root turn runs;
                    // Copilot reports no `user.message` for that input and need not emit an idle.
                    if normalize_internal(turn_event.observe_abort_terminal(&provider_event, observed_at_ms), ProviderOperation::TurnStart, ProviderFailureKind::Protocol)? {
                        return Ok(crate::turn::IdleOutcome::Aborted);
                    }
                }
                result = control.receive(&options.scope) => { result?; }

            }
        }
        }.await;
    let mut callback_failures = native_callbacks.take_callback_failures().await;
    if !callback_failures.is_empty() {
        let mut failure = callback_failures.remove(0);
        if let Err(error) = processing {
            failure = crate::error::combine(
                failure,
                crate::error::after_input_dispatch(error, ProviderOperation::TurnStart),
            );
        }
        for additional in callback_failures {
            failure = crate::error::combine(failure, additional);
        }
        return Err(failure);
    }
    let native_cancelled = matches!(processing, Ok(crate::turn::IdleOutcome::Aborted));
    if let Err(error) = processing {
        let error = crate::error::after_input_dispatch(error, ProviderOperation::TurnStart);
        return match decoder.interrupt_content(sink).await {
            Ok(()) => Err(error),
            Err(cleanup) => Err(crate::error::combine(error, cleanup)),
        };
    }
    subscription.ensure_healthy()?;
    if native_cancelled && decoder.root_address().is_none() {
        return Err(ProviderError::Cancelled);
    }
    let native = if turn_event.withdrawal().is_some() {
        forge_provider_api::TurnResult::new(
            forge_provider_api::turn::TurnOutcome::Interrupted,
            now_ms(),
            None,
            Vec::new(),
            Vec::new(),
            None,
        )
        .map_err(|error| {
            native_failure(
                ProviderOperation::TurnInterrupt,
                ProviderFailureKind::Protocol,
            )
            .with_source(error)
        })?
    } else {
        normalized_result(turn_event, output)?
    };
    decoder.finish_native(native.outcome(), sink).await?;
    drop(active_context);
    Ok(native.with_native_tool_waits(native_tool_waits.finish()))
}

fn with_attachment_context(
    mut prompt: String,
    attachments: &[forge_provider_api::FileAttachment],
) -> String {
    for attachment in attachments {
        if !prompt.is_empty() {
            prompt.push_str("\n\n");
        }
        prompt.push_str(&attachment.context);
        prompt.push_str("\nNative attachment: ");
        prompt.push_str(
            &attachment
                .label
                .replace('&', "&amp;")
                .replace('<', "&lt;")
                .replace('>', "&gt;"),
        );
    }
    prompt
}

/// Freeze the retained native idle outcome and its exact accepted input attempts once.
fn normalized_result(
    turn_event: &CopilotTurnEvent,
    completion: &ProviderCompletion,
) -> Result<forge_provider_api::TurnResult, ProviderError> {
    let outcome = match normalize_internal(
        turn_event.terminal_outcome(),
        ProviderOperation::TurnStart,
        ProviderFailureKind::Protocol,
    )? {
        crate::turn::IdleOutcome::Completed => forge_provider_api::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        },
        crate::turn::IdleOutcome::Aborted => forge_provider_api::turn::TurnOutcome::Interrupted,
    };
    let inputs = normalize_internal(
        turn_event.covered_inputs(),
        ProviderOperation::TurnStart,
        ProviderFailureKind::Protocol,
    )?;
    let checkpoint = completion
        .provider_checkpoint_id
        .clone()
        .map(forge_provider_api::CheckpointId::new)
        .transpose()
        .map_err(|error| {
            native_failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
                .with_source(error)
        })?;
    let completed_at_ms = normalize_internal(
        turn_event.completed_at_ms(),
        ProviderOperation::TurnStart,
        ProviderFailureKind::Protocol,
    )?;
    forge_provider_api::TurnResult::new(
        outcome,
        completed_at_ms,
        None,
        inputs,
        Vec::new(),
        checkpoint,
    )
    .map_err(|error| {
        native_failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
            .with_source(error)
    })
}

fn native_failure(operation: ProviderOperation, kind: ProviderFailureKind) -> ProviderError {
    ProviderError::from(ProviderFailure::new(operation, kind))
}

async fn input_text(session: &Arc<Session>, input: &PromptInput) -> Result<String, ProviderError> {
    Ok(match input {
        PromptInput::Text(text) => text.clone(),
        PromptInput::Skill { name, arguments } => {
            let skill_available = crate::transport::request::typed(
                "session.skills.list",
                session.rpc().skills().list(),
            )
            .await
            .map_err(|error| {
                native_failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
                    .with_source(error)
            })?
            .skills
            .into_iter()
            .any(|skill| skill.name == *name && skill.enabled && skill.user_invocable);
            if !skill_available {
                return Err(native_failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Rejected,
                ));
            }
            match crate::transport::request::typed(
                "session.commands.invoke",
                session.rpc().commands().invoke(CommandsInvokeRequest {
                    origin: None,
                    name: name.clone(),
                    input: (!arguments.is_empty()).then(|| arguments.clone()),
                }),
            )
            .await
            .map_err(|error| {
                native_failure(ProviderOperation::TurnStart, ProviderFailureKind::Rejected)
                    .with_source(error)
            })? {
                SlashCommandInvocationResult::AgentPrompt(result) => result.prompt,
                _ => {
                    return Err(native_failure(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::Protocol,
                    ));
                }
            }
        }
    })
}

/// Resolve the user's own words of one turn input, or nothing for a Harness-started turn.
async fn user_text(
    session: &Arc<Session>,
    input: &forge_provider_api::forge::TurnInput,
) -> Result<String, ProviderError> {
    match input.user_input() {
        Some(input) => input_text(session, input).await,
        None => Ok(String::new()),
    }
}

fn normalize_internal<T>(
    result: crate::failure::Result<T>,
    operation: ProviderOperation,
    kind: ProviderFailureKind,
) -> Result<T, ProviderError> {
    result.map_err(|error| {
        let cause = if let Some(provider) = error.provider().cloned() {
            provider
        } else {
            native_failure(operation, kind).with_source(error)
        };
        // Every caller validates a live native turn or terminal observed after input handoff.
        crate::error::after_input_dispatch(cause, operation)
    })
}

fn completes_exchange(event: &copilot_sdk::SessionEvent, delegation: bool) -> bool {
    // Delegated sessions require a root session idle. Standalone assistant idle
    // preserves independent background terminal lifetimes.
    !crate::events::decoder::child_event(event)
        && (event.event_type == "session.idle"
            || !delegation && event.event_type == "assistant.idle")
}

#[cfg(test)]
mod tests {
    use super::NativeToolWaits;
    use std::time::Instant;

    #[test]
    fn only_root_session_idle_settles_delegated_work() {
        let mut idle = crate::test_peer::event(
            "idle",
            None,
            None,
            "session.idle",
            "2026-01-01T00:00:00Z",
            crate::test_peer::encode(crate::test_peer::Empty {}),
        );
        assert!(super::completes_exchange(&idle, true));
        idle.agent_id = Some("reader".into());
        assert!(!super::completes_exchange(&idle, true));
        idle.agent_id = None;
        idle.event_type = "assistant.idle".into();
        assert!(!super::completes_exchange(&idle, true));
        assert!(super::completes_exchange(&idle, false));
    }

    #[test]
    fn native_tool_wait_requires_a_complete_gap() -> crate::failure::Result<()> {
        let start = Instant::now();
        let at = |seconds| start + std::time::Duration::from_secs(seconds);
        let mut waits = NativeToolWaits::default();
        for (second, kind, id) in [
            (0, "model.call_start", ""),
            (1, "model.call_finished", ""),
            (2, "tool.execution_start", "a"),
            (3, "tool.execution_start", "b"),
            (4, "tool.execution_complete", "a"),
            (5, "tool.execution_complete", "b"),
            (6, "model.call_start", ""),
            (7, "model.call_finished", ""),
        ] {
            let event = crate::test_peer::event(
                &second.to_string(),
                None,
                None,
                kind,
                "2026-11-02T17:33:08Z",
                {
                    #[derive(serde::Serialize)]
                    #[serde(rename_all = "camelCase")]
                    struct ToolCall<'a> {
                        tool_call_id: &'a str,
                    }
                    crate::test_peer::encode(ToolCall { tool_call_id: id })
                },
            );
            waits.observe(&event, at(second));
        }
        assert_eq!(waits.finish(), Some(vec![(at(1), at(6))]));
        assert_eq!(NativeToolWaits::default().finish(), None);
        Ok(())
    }
}
