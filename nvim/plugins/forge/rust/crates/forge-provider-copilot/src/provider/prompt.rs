//! Send the prompt and read native events until the turn ends.

use super::callbacks::{CallbackRouter, InvocationCallbacks, NativeCallbackRouter};
use super::configure::resolve_model_selection;
use super::turn::CopilotTurnDriver;
use super::{ActiveInvocation, CopilotProvider};
use crate::events::decoder::CopilotEventDecoder;
use crate::thread::CopilotThread;
use crate::input::{self, NativeHistoryBoundary};
use crate::transport::wire::{Identity, fields};
use crate::turn::{TurnReaderGuard, TurnLedger};
use copilot_sdk::rpc::{CommandsInvokeRequest, SlashCommandInvocationResult};
use copilot_sdk::session::Session;
use forge_provider_api::SessionHistory;
use forge_provider_api::input::{MessageInput, PromptInput};
use forge_provider_api::session::{BindingId, InputAcceptance, PromptRequest};
use forge_provider_api::submission::InputReceipt;
use forge_provider_api::{
    ProviderError, ProviderSessionId,
    error::{ProviderOperationError, ProviderErrorKind, ProviderOperation},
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
            .map_err(|cause| ProviderError::InputNotConsumed(Some(Box::new(cause))))?;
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
                ProviderOperationError::new(
                    ProviderOperation::TurnStart,
                    ProviderErrorKind::BindingClosed,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            ));
        }
        if state.unsafe_history.load(Ordering::Acquire) {
            return Err(ProviderError::from(
                ProviderOperationError::new(
                    ProviderOperation::TurnStart,
                    ProviderErrorKind::BindingInvalidated,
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
                ProviderErrorKind::WrongInvocation,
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
                ProviderErrorKind::Policy,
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
                    ProviderErrorKind::WrongInvocation,
                )
            })? != request.attempt_id
            || !request.send.matches(
                binding,
                &request.scope,
                &request.submission_id,
                &request.attempt_id,
            )
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::WrongInvocation,
            ));
        }
        self.descriptor()
            .capability
            .validate_access(&request.configuration.access)
            .map_err(|_| failure(ProviderOperation::TurnStart, ProviderErrorKind::Rejected))?;
        if state.stream.lock().await.is_some() {
            return Err(ProviderError::from(
                ProviderOperationError::new(
                    ProviderOperation::TurnStart,
                    ProviderErrorKind::BindingInvalidated,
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
                    ProviderErrorKind::ExecutionActive,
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
                        ProviderErrorKind::Runtime,
                    )
                    .with_source(error));
                }
            }
        }
        let event_sink = state.sink.invocation_sink(&request.scope)?;
        let session = state.thread.read().await.clone();
        // The SDK session's own workspace path is Copilot's session-state directory, so the
        // project directory comes from the request that opened this binding.
        let (workspace, delegation) = {
            let binding = state.request.lock().await;
            (
                binding.workspace.clone(),
                super::profile::delegation_enabled(&binding),
            )
        };
        let client = self.runtime.client(&workspace).await?;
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
        .map_err(|_| failure(ProviderOperation::TurnStart, ProviderErrorKind::Rejected))?;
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
            guard: request.turn_guard.clone(),
            allowed_tools,
            _resource_lease: request.resource_lease.clone(),
            session_directory: crate::session_directory::SessionDirectory::from_session(&session),
        };
        state.callbacks.install(callbacks).await?;
        let callback_generation = state.callbacks.callbacks(&request.scope).await?.generation;
        let history_repaired = self.threads.repair(&state.owner).await.is_some();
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
            input: request.input,
            recovered: request.recovered_inputs,
            instructions,
            attachments: forge_provider_api::input::MessageInput {
                prompt: String::new(),
                attachments: request.attachments,
            },
            receipt: Some(request.receipt),
            send: Some(request.send),
            submission_id: Some(submission_id.clone()),
            scope: request.scope.clone(),
            accepted: Some(accepted),
        };
        let (activated, activation) = tokio::sync::oneshot::channel();
        let (registered, registration) = tokio::sync::oneshot::channel();
        let native_operation = crate::operation::current();
        let send_operation = native_operation.clone();
        let (start_sender, start_receiver) = tokio::sync::oneshot::channel();
        let task = tokio::spawn(crate::operation::scope(native_operation, async move {
            if registration.await.is_err() {
                return Err(ProviderError::Cancelled);
            }
            let native_start = start_receiver.await.map_err(|error| {
                failure(ProviderOperation::TurnStart, ProviderErrorKind::Runtime)
                    .with_source(error)
            })?;
            let guard = match turn.activate(options.scope.clone()) {
                Ok(guard) => {
                    let _ = activated.send(Ok(()));
                    guard
                }
                Err(_) => {
                    let error = failure(
                        ProviderOperation::TurnStart,
                        ProviderErrorKind::ExecutionActive,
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
                task_state.callbacks.clone(),
            )
            .await;
            task_state
                .callbacks
                .release_turn_callbacks(&grant_scope, callback_generation)
                .await;
            drop(guard);
            result
        }));
        let collecting = state.clone();
        let threads = self.threads.clone();
        let thread = state.thread.read().await.clone();
        let collect_scope = invocation_scope.clone();
        let task = forge_provider_runtime::retained_task::RetainedTask::new(
            ProviderOperation::TurnStart,
            task,
        );
        let driver = Arc::new(CopilotTurnDriver {
            native: task,
            start: Mutex::new(Some(start_sender)),
            state: collecting.clone(),
            threads,
            thread,
            send_operation,
            submission: collecting_submission.clone(),
        });
        let address = forge_provider_api::TurnAddress {
            scope: collect_scope.clone(),
            thread_id: collect_scope.thread_id.clone(),
            turn_id: collect_scope.turn_id.clone(),
        };
        let retained = Arc::new(forge_provider_runtime::turn_runner::RetainedTurn::spawn(
            driver,
            collecting.sink.clone(),
            address,
        )?);
        let collecting_turn = retained.clone();
        let collector = tokio::spawn(async move {
            let result = collecting_turn.join().await;
            let rejected = result
                .as_ref()
                .is_err_and(|error| matches!(error, ProviderError::InputNotConsumed(_)))
                || collecting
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
                        .input_start_marker()
                        .is_ok_and(|anchor| anchor.is_none())
            {
                Ok(())
            } else {
                result.map(|_| ())
            }
        });
        *state.active.lock().await = Some(ActiveInvocation {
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
                    ProviderErrorKind::ExecutionActive,
                ));
            }
            Err(error) => {
                return Err(
                    failure(ProviderOperation::TurnStart, ProviderErrorKind::Runtime)
                        .with_source(error),
                );
            }
        }
        drop(_admission);
        match acceptance.await {
            Ok(Ok(())) => {}
            Ok(Err(error)) => return Err(error),
            Err(error) => {
                let failure =
                    ProviderError::Execution(forge_provider_api::ExecutionError::EventStreamClosed)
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
    received_event_ids: HashSet<String>,
    running: bool,
    incomplete: bool,
    call_finished: Option<Instant>,
    pending_tools: HashSet<String>,
    tool_completed: bool,
    intervals: Vec<(Instant, Instant)>,
}

impl NativeToolWaits {
    fn record(&mut self, event: &copilot_sdk::SessionEvent, at: Instant) {
        let kind = event.event_type.as_str();
        if event.agent_id.is_some()
            || !matches!(
                kind,
                "model.call_start"
                    | "model.call_finished"
                    | "tool.execution_start"
                    | "tool.execution_complete"
            )
            || !self.received_event_ids.insert(event.id.clone())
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
    input: forge_provider_api::forge::TurnInput,
    recovered: Vec<forge_provider_api::session::RecoveredInput>,
    /// The turn's `<forge>` block, which starts the user message.
    instructions: String,
    attachments: MessageInput,
    receipt: Option<Arc<dyn InputReceipt>>,
    /// Confirm the exact tracked input transport handoff independently of acceptance.
    send: Option<forge_provider_api::submission::SendReporter>,
    submission_id: Option<forge_provider_api::SubmissionId>,
    accepted: Option<tokio::sync::oneshot::Sender<std::result::Result<(), ProviderError>>>,
}

async fn run(
    thread: &Arc<CopilotThread>,
    turn_event_guard: &TurnReaderGuard<'_>,
    native_start: &forge_provider_api::NativeTurnStart,
    mut options: TurnOptions,
    owner_sink: &forge_provider_api::ProviderEventSink,
    native_callbacks: Arc<CallbackRouter>,
) -> Result<forge_provider_api::TurnResult, ProviderError> {
    let writer = owner_sink.activity_writer();
    let sink = &writer;
    let turn_event = turn_event_guard.ledger();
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
                ProviderErrorKind::WrongInvocation,
            )?;
        }
        (None, None) => {}
        (Some(_), Some(_) | None) | (None, Some(_)) => {
            return Err(native_failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::WrongInvocation,
            ));
        }
    }
    thread.ensure_healthy()?;
    let session = &thread.sdk_session;
    if !thread.instructions.lock_unpoisoned().initialized() {
        let sources = crate::transport::request::typed(
            "session.instructions.getSources",
            session.rpc().instructions().get_sources(),
        )
        .await;
        let mut included = Vec::new();
        let mut available = Vec::new();
        if let Ok(result) = sources {
            for source in result.sources {
                if thread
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
        thread.instructions.lock_unpoisoned().initialize(
            included,
            available,
            &options.workspace,
        );
    }
    let session_id = ProviderSessionId::try_from(session.id().to_string()).map_err(|_| {
        native_failure(ProviderOperation::ThreadOpen, ProviderErrorKind::Protocol)
    })?;
    let decoder = CopilotEventDecoder::new(
        sink.invocation_scope()?.clone(),
        session_id,
        options.workspace.clone(),
    )
    .with_spill_directory(thread.generation.spill_directory())
    .with_callbacks(native_callbacks.clone())
    .with_history(Arc::downgrade(session))
    .with_child_model_evidence(thread.agent_settings.lock().await.child_models())
    .with_instructions(thread.instructions.clone())
    .with_reported_event_types(options.reported_event_types.clone());
    let retained_context = Arc::new(tokio::sync::Mutex::new(
        crate::events::intake::TurnEventDecoder {
            decoder,
            sink: sink.clone(),
        },
    ));
    let mut subscription = thread
        .events
        .attach(retained_context.clone())
        .await?;
    let mut active_context = retained_context.lock().await;
    let decoder = &mut active_context.decoder;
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
    let (cursor, anchor) = thread.history_boundary().await?;
    let attachments = options
        .recovered
        .iter()
        .flat_map(|input| input.attachments.iter())
        .chain(options.attachments.attachments.iter());
    let mut message_prompt = options.attachments.prompt;
    message_prompt.push_str(&prompt);
    let message = input::message(message_prompt, attachments);
    let sending = turn_event_guard
        .send_prompt(
            cursor.clone(),
            message.prompt.clone(),
            options.submission_id.clone(),
            async {
                thread.ensure_healthy()?;
                native_callbacks.callbacks(&options.scope).await?
                    .guard.before_send(&options.scope).await?;
                if let Some(submission) = &options.receipt {
                    input::record_sending(
                        submission,
                        &options.scope,
                        NativeHistoryBoundary {
                            session_id: session.id().to_string(),
                            cursor: cursor.clone(),
                            anchor: anchor.clone(),
                        },
                        &options.workspace,
                        &message.prompt,
                    )
                    .await?;
                }
                thread.ensure_healthy()?;
                let message_id = input::send(
                    session,
                    message,
                    options.send.as_ref(),
                    turn_event_guard.ledger(),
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
            native_failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol)
        });
        let send_started = crate::operation::mutation_started();
        let acceptance_error = if send_started == Some(true) {
            crate::error::after_input_send(acceptance_error, ProviderOperation::TurnStart)
        } else {
            acceptance_error
        };
        if send_started == Some(false)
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
    let mut checkpoint = None;
    let mut native_tool_waits = NativeToolWaits::default();
    let processing: std::result::Result<crate::turn::IdleOutcome, ProviderError> = async {
        loop {
            tokio::select! {
                () = turn_event.wait_withdrawal() => return Ok(crate::turn::IdleOutcome::Aborted),
                settled = turn_event.idle_settled() => {
                    normalize_internal(settled, ProviderOperation::TurnStart, ProviderErrorKind::Protocol)?;
                    return normalize_internal(turn_event.terminal_outcome(), ProviderOperation::TurnStart, ProviderErrorKind::Protocol);
                },
                provider_event = subscription.recv() => {
                    let provider_event = provider_event.map_err(|error| {
                        native_failure(ProviderOperation::ThreadClose, ProviderErrorKind::Transport)
                            .with_source(error)
                    })?;
                    let (received_at_ms, received_at) = subscription.receipt_time(&provider_event);
                    if crate::events::decoder::child_event(&provider_event) {
                        decoder.decode_at(&provider_event, received_at_ms, sink).await?;
                        continue;
                    }
                    native_tool_waits.record(&provider_event, received_at);
                    normalize_internal(turn_event.record_event(&provider_event), ProviderOperation::TurnStart, ProviderErrorKind::Protocol)?;
                    if provider_event.agent_id.is_none()
                        && provider_event.event_type == "user.message"
                        && let Some(submission) = fields::<Identity>(&provider_event.data).message_id
                            .map(|message| turn_event.accepted_submission(message))
                            .transpose()
                            .map_err(|error| native_failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol).with_source(error))?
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
                        decoder.decode_at(&provider_event, received_at_ms, sink).await?;
                        checkpoint = if provider_event.ephemeral == Some(true) {
                            provider_event.parent_id.clone()
                        } else {
                            Some(provider_event.id.clone())
                        };
                        let outcome = if aborted { crate::turn::IdleOutcome::Aborted }
                            else { crate::turn::IdleOutcome::Completed };
                        normalize_internal(turn_event.record_idle(&provider_event, outcome, received_at_ms), ProviderOperation::TurnStart, ProviderErrorKind::Protocol)?;
                        continue;
                    }
                    if provider_event.event_type == "session.todos_changed" {
                        decoder.todos_changed(sink).await?;
                        continue;
                    }
                    if provider_event.agent_id.is_none() && provider_event.event_type == "assistant.turn_start" {
                        native_start.publish_started(received_at_ms).await?;
                    }
                    decoder.decode_at(&provider_event, received_at_ms, sink).await?;
                    // An abort that discards still-queued input is terminal once no root turn runs;
                    // Copilot reports no `user.message` for that input and need not emit an idle.
                    if normalize_internal(turn_event.settle_on_abort(&provider_event, received_at_ms), ProviderOperation::TurnStart, ProviderErrorKind::Protocol)? {
                        return Ok(crate::turn::IdleOutcome::Aborted);
                    }
                }
            }
        }
        }.await;
    let mut callback_failures = native_callbacks.take_callback_failures().await;
    if !callback_failures.is_empty() {
        let mut failure = callback_failures.remove(0);
        if let Err(error) = processing {
            failure = crate::error::combine(
                failure,
                crate::error::after_input_send(error, ProviderOperation::TurnStart),
            );
        }
        for additional in callback_failures {
            failure = crate::error::combine(failure, additional);
        }
        return Err(failure);
    }
    let native_cancelled = matches!(processing, Ok(crate::turn::IdleOutcome::Aborted));
    if let Err(error) = processing {
        let error = crate::error::after_input_send(error, ProviderOperation::TurnStart);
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
                ProviderErrorKind::Protocol,
            )
            .with_source(error)
        })?
    } else {
        normalized_result(turn_event, checkpoint)?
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
    turn_event: &TurnLedger,
    checkpoint: Option<String>,
) -> Result<forge_provider_api::TurnResult, ProviderError> {
    let outcome = match normalize_internal(
        turn_event.terminal_outcome(),
        ProviderOperation::TurnStart,
        ProviderErrorKind::Protocol,
    )? {
        crate::turn::IdleOutcome::Completed => forge_provider_api::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        },
        crate::turn::IdleOutcome::Aborted => forge_provider_api::turn::TurnOutcome::Interrupted,
    };
    let inputs = normalize_internal(
        turn_event.covered_inputs(),
        ProviderOperation::TurnStart,
        ProviderErrorKind::Protocol,
    )?;
    let checkpoint = checkpoint
        .map(forge_provider_api::CheckpointId::new)
        .transpose()
        .map_err(|error| {
            native_failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol)
                .with_source(error)
        })?;
    let completed_at_ms = normalize_internal(
        turn_event.completed_at_ms(),
        ProviderOperation::TurnStart,
        ProviderErrorKind::Protocol,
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
        native_failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol)
            .with_source(error)
    })
}

fn native_failure(operation: ProviderOperation, kind: ProviderErrorKind) -> ProviderError {
    ProviderError::from(ProviderOperationError::new(operation, kind))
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
                native_failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol)
                    .with_source(error)
            })?
            .skills
            .into_iter()
            .any(|skill| skill.name == *name && skill.enabled && skill.user_invocable);
            if !skill_available {
                return Err(native_failure(
                    ProviderOperation::TurnStart,
                    ProviderErrorKind::Rejected,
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
                native_failure(ProviderOperation::TurnStart, ProviderErrorKind::Rejected)
                    .with_source(error)
            })? {
                SlashCommandInvocationResult::AgentPrompt(result) => result.prompt,
                _ => {
                    return Err(native_failure(
                        ProviderOperation::TurnStart,
                        ProviderErrorKind::Protocol,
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
    kind: ProviderErrorKind,
) -> Result<T, ProviderError> {
    result.map_err(|error| {
        let cause = if let Some(provider) = error.provider().cloned() {
            provider
        } else {
            native_failure(operation, kind).with_source(error)
        };
        // Callers validate a native turn or a terminal event after the send.
        crate::error::after_input_send(cause, operation)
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
            waits.record(&event, at(second));
        }
        assert_eq!(waits.finish(), Some(vec![(at(1), at(6))]));
        assert_eq!(NativeToolWaits::default().finish(), None);
        Ok(())
    }
}
