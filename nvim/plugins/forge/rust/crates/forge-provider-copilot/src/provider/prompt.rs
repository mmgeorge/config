//! Send the prompt and read native events until the turn ends.

use super::CopilotProvider;
use super::binding::CopilotBinding;
use super::callbacks::InvocationCallbacks;
use super::turn::CopilotTurn;
use crate::events::decoder::CopilotEventDecoder;
use crate::events::intake::{TurnEventDecoder, TurnReceiver};
use crate::events::stream::ReceivedEvent;
use crate::input;
use crate::thread::CopilotThread;
use crate::transport::wire::{Identity, fields};
use crate::turn::{IdleOutcome, TurnReaderGuard};
use copilot_sdk::SessionEvent;
use copilot_sdk::rpc::{CommandsInvokeRequest, SlashCommandInvocationResult};
use copilot_sdk::session::Session;
use forge_provider_api::input::PromptInput;
use forge_provider_api::session::{BindingId, PromptRequest};
use forge_provider_api::{
    AdapterActivityWriter, NativeTurnStart, ProviderError, ProviderSessionId, SessionHistory,
    TurnResult,
    error::{ProviderErrorKind, ProviderOperation, ProviderOperationError},
};
use forge_provider_runtime::error::{LockUnpoisoned, failure, reject_before_send};
use forge_provider_runtime::pending_input::PendingInput;
use forge_provider_runtime::prompt::{PromptAcceptance, validate_binding};
use forge_provider_runtime::running_operation;
use std::{collections::HashSet, sync::Arc, time::Instant};
use tokio::sync::Mutex;

const OPERATION: ProviderOperation = ProviderOperation::TurnStart;

impl CopilotProvider {
    /// Start a turn on an idle binding and wait until Copilot accepts and starts it.
    pub(super) async fn submit(
        &self,
        id: &BindingId,
        request: PromptRequest,
        pending: &PendingInput,
    ) -> Result<(), ProviderError> {
        let binding = self.binding(id, OPERATION)?;
        pending.check_admission(OPERATION)?;
        running_operation::check()
            .map_err(|cause| ProviderError::InputNotConsumed(Some(Box::new(cause))))?;
        let turn = Arc::downgrade(&binding.turn);
        let scope = request.scope.clone();
        running_operation::set_fence(move || {
            if let Some(turn) = turn.upgrade() {
                let _ = turn.request_stop_for(&scope);
            }
        });
        let admission = pending.lock_prompt(&binding.admission).await?;
        pending.check_admission(OPERATION)?;
        binding.require_open(OPERATION)?;
        self.validate_prompt(&binding, &request)?;
        binding.require_idle(OPERATION)?;
        let thread = binding.thread(OPERATION)?;
        let delegation = self
            .configure_prompt(&binding, &thread, &request, pending)
            .await?;
        let agent_sink = if delegation {
            Some(binding.sink.invocation_sink(&request.scope)?)
        } else {
            None
        };
        let generation = binding
            .callbacks
            .install(InvocationCallbacks {
                agent_sink,
                scope: request.scope.clone(),
                generation: 0,
                permissions: request.permissions.clone(),
                tools: request.provider_tools.clone(),
                guard: request.turn_guard.clone(),
                allowed_tools: request
                    .tools
                    .iter()
                    .map(|tool| tool.name.to_string())
                    .collect(),
                _resource_lease: request.resource_lease.clone(),
                session_directory: crate::session_directory::SessionDirectory::from_session(
                    &thread,
                ),
            })
            .await?;
        let started = pending
            .check_admission(OPERATION)
            .and_then(|()| CopilotTurn::start(&binding, thread, request, delegation, generation));
        match started {
            Ok((prompt, turn)) => prompt.accept(pending, &turn, admission).await,
            Err(error) => {
                binding.callbacks.retire_all().await;
                Err(error)
            }
        }
    }

    fn validate_prompt(
        &self,
        binding: &CopilotBinding,
        request: &PromptRequest,
    ) -> Result<(), ProviderError> {
        validate_binding(request, &binding.id, &binding.owner)?;
        let isolated = matches!(
            binding.request.lock_unpoisoned().history,
            SessionHistory::Temporary
        );
        if isolated && (!request.tools.is_empty() || request.tool_endpoint.is_some()) {
            return Err(failure(OPERATION, ProviderErrorKind::Policy));
        }
        self.descriptor()
            .capability
            .validate_access(&request.configuration.access)
            .map_err(|_| failure(OPERATION, ProviderErrorKind::Rejected))
    }

    /// Apply the prompt's model and agents, and report whether it may start child agents.
    async fn configure_prompt(
        &self,
        binding: &CopilotBinding,
        thread: &CopilotThread,
        request: &PromptRequest,
        pending: &PendingInput,
    ) -> Result<bool, ProviderError> {
        let delegation = super::profile::delegation_enabled(&binding.request.lock_unpoisoned());
        let workspace = binding.workspace();
        let selection = &request.configuration.model;
        let (_, (model, reasoning)) = tokio::select! {
            biased;
            _ = pending.cancelled() => {
                pending.check_admission(OPERATION)?;
                unreachable!("pending cancellation is sticky");
            }
            resolved = self.resolve_model(&workspace, selection) => resolved?,
        };
        pending.check_admission(OPERATION)?;
        thread
            .set_model(
                model.as_deref().unwrap_or("auto"),
                reasoning,
                selection.context_window.as_deref(),
            )
            .await?;
        pending.check_admission(OPERATION)?;
        if delegation {
            thread
                .apply_agents(&request.configuration.agent_overrides, OPERATION)
                .await?;
        }
        Ok(delegation)
    }
}

/// Send one admitted prompt and read native events until its turn ends.
pub(super) async fn run_prompt(
    turn: &CopilotTurn,
    reader: &TurnReaderGuard,
    start: NativeTurnStart,
    request: PromptRequest,
    mut acceptance: PromptAcceptance,
) -> Result<TurnResult, ProviderError> {
    let (context, mut events) = match send_prompt(turn, reader, &request).await {
        Ok(sent) => sent,
        // Nothing reached Copilot, so the host can offer the input again.
        Err(error) if running_operation::unchanged() => {
            return Err(reject_before_send(&request.receipt, error).await);
        }
        Err(error) => return Err(error),
    };
    acceptance.accept();
    let mut context = context.lock().await;
    let TurnEventDecoder { decoder, sink } = &mut *context;
    let mut progress = TurnProgress::default();
    let ended = read_turn(
        turn,
        reader,
        &start,
        &mut events,
        decoder,
        sink,
        &mut progress,
    )
    .await;
    if let Some(failure) = callback_failure(turn, ended.as_ref().err()).await {
        return Err(failure);
    }
    let outcome = match ended {
        Ok(outcome) => outcome,
        Err(error) => {
            let error = crate::error::after_input_send(error, OPERATION);
            return Err(match decoder.interrupt_content(sink).await {
                Ok(()) => error,
                Err(cleanup) => error.with_secondary(cleanup),
            });
        }
    };
    events.ensure_healthy()?;
    if outcome == IdleOutcome::Aborted && decoder.root_address().is_none() {
        return Err(ProviderError::Cancelled);
    }
    let native = protocol(reader.ledger().turn_result(progress.checkpoint))?;
    decoder.finish_native(native.outcome(), sink).await?;
    Ok(native.with_native_tool_waits(progress.tool_waits.finish()))
}

/// Attach the turn's decoder, then hand the prompt to Copilot and wait until it accepts it.
async fn send_prompt(
    turn: &CopilotTurn,
    reader: &TurnReaderGuard,
    request: &PromptRequest,
) -> Result<(Arc<Mutex<TurnEventDecoder>>, TurnReceiver), ProviderError> {
    let thread = &turn.thread;
    let input = forge_provider_api::CoveredInput::new(
        request.submission_id.clone(),
        request.attempt_id.clone(),
    );
    normalize_internal(
        reader.ledger().register_input(&request.scope, input),
        OPERATION,
        ProviderErrorKind::WrongInvocation,
    )?;
    thread.ensure_healthy()?;
    let workspace = turn.binding.workspace();
    load_instructions(thread, &workspace).await;
    let context = turn_decoder(turn, request, workspace).await?;
    let events = thread.events.attach(context.clone()).await?;
    {
        let mut context = context.lock().await;
        let TurnEventDecoder { decoder, sink } = &mut *context;
        decoder.todos_changed(sink).await?;
    }
    let message = prompt_message(&thread.sdk_session, request).await?;
    let send = async {
        thread.ensure_healthy()?;
        request.turn_guard.before_send(&request.scope).await?;
        request.receipt.clone().record_sending().await?;
        thread.ensure_healthy()?;
        let message_id = input::send(
            &thread.sdk_session,
            message,
            Some(&request.send),
            reader.ledger(),
            OPERATION,
        )
        .await?;
        request.receipt.clone().record_accepted().await?;
        Ok::<_, crate::CopilotError>(message_id)
    };
    reader
        .send_prompt(request.submission_id.clone(), send)
        .await
        .map_err(|error| {
            let cause = error
                .provider()
                .cloned()
                .unwrap_or_else(|| native_failure(OPERATION, ProviderErrorKind::Protocol));
            super::classify_input_failure(cause)
        })?;
    Ok((context, events))
}

/// Read the session's instruction sources before its first turn.
async fn load_instructions(thread: &CopilotThread, workspace: &str) {
    if thread.instructions.lock_unpoisoned().initialized() {
        return;
    }
    let sources = crate::transport::request::typed(
        "session.instructions.getSources",
        thread.sdk_session.rpc().instructions().get_sources(),
    )
    .await
    .map(|result| result.sources)
    .unwrap_or_default();
    let mut included = Vec::new();
    let mut available = Vec::new();
    for source in sources {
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
    thread
        .instructions
        .lock_unpoisoned()
        .initialize(included, available, workspace);
}

/// Create the decoder that owns this turn's events, including those that arrive after it ends.
async fn turn_decoder(
    turn: &CopilotTurn,
    request: &PromptRequest,
    workspace: String,
) -> Result<Arc<Mutex<TurnEventDecoder>>, ProviderError> {
    let CopilotTurn {
        binding, thread, ..
    } = turn;
    let session = &thread.sdk_session;
    let session_id = ProviderSessionId::try_from(session.id().to_string())
        .map_err(|_| native_failure(ProviderOperation::ThreadOpen, ProviderErrorKind::Protocol))?;
    let decoder = CopilotEventDecoder::new(request.scope.clone(), session_id, workspace)
        .with_spill_directory(thread.generation.spill_directory())
        .with_callbacks(binding.callbacks.clone())
        .with_history(Arc::downgrade(session))
        .with_child_model_evidence(thread.agent_settings.lock().await.child_models())
        .with_instructions(thread.instructions.clone())
        .with_reported_event_types(binding.reported_event_types.clone());
    Ok(Arc::new(Mutex::new(TurnEventDecoder {
        decoder,
        sink: binding
            .sink
            .invocation_sink(&request.scope)?
            .activity_writer(),
    })))
}

/// Put the turn's `<forge>` block before the user's words and any recovered input.
///
/// Copilot has no mid-session developer channel, so the turn's standing sections and notices
/// travel in the user message.
async fn prompt_message(
    session: &Arc<Session>,
    request: &PromptRequest,
) -> Result<copilot_sdk::types::MessageOptions, ProviderError> {
    let text = user_text(session, &request.input).await?;
    let text = with_attachment_context(text, &request.attachments);
    let mut recovered = Vec::new();
    for input in &request.recovered_inputs {
        let text = user_text(session, &input.input).await?;
        recovered.push((
            &input.input,
            with_attachment_context(text, &input.attachments),
        ));
    }
    let text = forge_provider_api::input::recovered_text(&text, recovered);
    let prompt = [request.user_message_block(), text]
        .into_iter()
        .filter(|text| !text.is_empty())
        .collect::<Vec<_>>()
        .join("\n\n");
    let attachments = request
        .recovered_inputs
        .iter()
        .flat_map(|input| input.attachments.iter())
        .chain(request.attachments.iter());
    Ok(input::message(prompt, attachments))
}

/// Evidence collected while a turn runs.
#[derive(Default)]
struct TurnProgress {
    aborted: bool,
    /// The history event after which a rewind keeps this turn.
    checkpoint: Option<String>,
    tool_waits: NativeToolWaits,
}

/// Decode events until the ledger can prove how the turn ended.
async fn read_turn(
    turn: &CopilotTurn,
    reader: &TurnReaderGuard,
    start: &NativeTurnStart,
    events: &mut TurnReceiver,
    decoder: &mut CopilotEventDecoder,
    sink: &AdapterActivityWriter,
    progress: &mut TurnProgress,
) -> Result<IdleOutcome, ProviderError> {
    let ledger = reader.ledger();
    loop {
        let ReceivedEvent {
            event,
            at_ms: received_at_ms,
            at: received_at,
        } = tokio::select! {
            settled = ledger.idle_settled() => {
                protocol(settled)?;
                return protocol(ledger.terminal_outcome());
            }
            event = events.recv() => event.map_err(|error| {
                native_failure(ProviderOperation::ThreadClose, ProviderErrorKind::Transport)
                    .with_source(error)
            })?,
        };
        if crate::events::decoder::child_event(&event) {
            decoder.decode_at(&event, received_at_ms, sink).await?;
            continue;
        }
        progress.tool_waits.record(&event, received_at);
        protocol(ledger.record_event(&event))?;
        match event.event_type.as_str() {
            "user.message" => {
                if let Some(message) = fields::<Identity>(&event.data).message_id
                    && let Some(submission) = protocol(ledger.accepted_submission(message))?
                {
                    decoder.consumed_input(&event, submission, sink).await?;
                }
            }
            "assistant.idle" => progress.aborted |= fields::<Idle>(&event.data).aborted,
            "assistant.turn_start" => start.publish_started(received_at_ms).await?,
            "session.todos_changed" => {
                decoder.todos_changed(sink).await?;
                continue;
            }
            _ => {}
        }
        if completes_exchange(&event, turn.delegation) {
            let aborted = progress.aborted || fields::<Idle>(&event.data).aborted;
            if decoder.root_address().is_none() && !aborted {
                continue;
            }
            decoder.decode_at(&event, received_at_ms, sink).await?;
            progress.checkpoint = if event.ephemeral == Some(true) {
                event.parent_id.clone()
            } else {
                Some(event.id.clone())
            };
            let outcome = if aborted {
                IdleOutcome::Aborted
            } else {
                IdleOutcome::Completed
            };
            protocol(ledger.record_idle(&event, outcome, received_at_ms))?;
            continue;
        }
        decoder.decode_at(&event, received_at_ms, sink).await?;
        // An abort that discards still-queued input is terminal once no root turn runs;
        // Copilot reports no `user.message` for that input and need not emit an idle.
        if protocol(ledger.settle_on_abort(&event, received_at_ms))? {
            return Ok(IdleOutcome::Aborted);
        }
    }
}

/// Combine the failures the SDK saw only as cancelled callbacks with the turn's own failure.
async fn callback_failure(
    turn: &CopilotTurn,
    ended: Option<&ProviderError>,
) -> Option<ProviderError> {
    let mut failures = turn
        .binding
        .callbacks
        .take_callback_failures()
        .await
        .into_iter();
    let first = failures.next()?;
    let ended = ended.map(|error| crate::error::after_input_send(error.clone(), OPERATION));
    Some(
        ended
            .into_iter()
            .chain(failures)
            .fold(first, ProviderError::with_secondary),
    )
}

/// Classify a failed check of native turn evidence.
fn protocol<T>(result: crate::failure::Result<T>) -> Result<T, ProviderError> {
    normalize_internal(result, OPERATION, ProviderErrorKind::Protocol)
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
    fn record(&mut self, event: &SessionEvent, at: Instant) {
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

fn completes_exchange(event: &SessionEvent, delegation: bool) -> bool {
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
