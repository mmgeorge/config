//! Keep Copilot observation and decoding alive across foreground result waiters.

use std::collections::{HashMap, VecDeque};
use std::sync::Arc;

use forge_provider_api::completion::ProviderCompletion;
use forge_provider_api::lifecycle::ObservationFailure;
use forge_provider_api::{
    AdapterActivity, AdapterActivityWriter, ProviderError, ProviderFailureKind, ProviderOperation,
};
use copilot_sdk::SessionEvent;
use tokio::sync::{Mutex, mpsc, oneshot, watch};
use tokio::task::JoinHandle;

use crate::client_generation::ClientGeneration;
use crate::events::decoder::{CopilotEventDecoder, ReplayDigest, child_event};
use crate::events::stream::{ObservationTimes, SessionEventStream};

/// Retain decoder identity and output after the prompt's host result has returned.
pub(crate) struct TurnContext {
    pub(crate) decoder: CopilotEventDecoder,
    pub(crate) output: ProviderCompletion,
    pub(crate) sink: AdapterActivityWriter,
}

#[derive(Clone, Copy, Eq, PartialEq)]
struct DeliveryGeneration(uuid::Uuid);

enum Command {
    Bind {
        writer: Box<AdapterActivityWriter>,
        reply: oneshot::Sender<Result<(), ProviderError>>,
    },
    Attach {
        generation: DeliveryGeneration,
        context: Arc<Mutex<TurnContext>>,
        reply: oneshot::Sender<Result<mpsc::UnboundedReceiver<SessionEvent>, ProviderError>>,
    },
    Release {
        generation: DeliveryGeneration,
    },
    Close {
        reply: oneshot::Sender<()>,
    },
}

enum IntakeState {
    Unbound(VecDeque<SessionEvent>),
    Active {
        generation: DeliveryGeneration,
        context: Arc<Mutex<TurnContext>>,
        sender: mpsc::UnboundedSender<SessionEvent>,
    },
    Retained(Arc<Mutex<TurnContext>>),
}

enum TurnReceiveState {
    Live,
    Failed(ObservationFailure),
}

/// Own the session reader independently of each temporary foreground subscriber.
pub(crate) struct SessionIntake {
    pub(crate) mcp: Arc<std::sync::Mutex<crate::mcp::StatusMap>>,
    commands: mpsc::UnboundedSender<Command>,
    failure: watch::Receiver<Option<ObservationFailure>>,
    client: ClientGeneration,
    task: Mutex<Option<JoinHandle<Result<(), ProviderError>>>>,
    observation_times: ObservationTimes,
}

/// Release a foreground observer while retaining its decoder for late native events.
pub(crate) struct TurnReceiver {
    receiver: mpsc::UnboundedReceiver<SessionEvent>,
    commands: mpsc::UnboundedSender<Command>,
    generation: DeliveryGeneration,
    failure: watch::Receiver<Option<ObservationFailure>>,
    state: TurnReceiveState,
    observation_times: ObservationTimes,
}

impl SessionIntake {
    pub(crate) fn new(mut stream: SessionEventStream, client: ClientGeneration) -> Self {
        let (commands, mut receive) = mpsc::unbounded_channel();
        let failure = client.failures();
        let mut failures = failure.clone();
        let native = client.clone();
        let observation_times = stream.observation_times();
        let observations = observation_times.clone();
        let mcp = Arc::new(std::sync::Mutex::new(crate::mcp::StatusMap::default()));
        let statuses = mcp.clone();
        let task = tokio::spawn(async move {
            let mut state = IntakeState::Unbound(VecDeque::new());
            let mut retired: Vec<Arc<Mutex<TurnContext>>> = Vec::new();
            let mut closing = None;
            let mut binding_writer: Option<AdapterActivityWriter> = None;
            let mut session_diagnostics = HashMap::new();
            let result: Result<(), ProviderError> = async {
                loop {
                    if let Some(failure) = failures.borrow().clone() { return Err(ProviderError::Observation(failure)); }
                    tokio::select! {
                        changed = failures.changed() => {
                            if changed.is_err() { return Ok(()); }
                            if let Some(failure) = failures.borrow().clone() { return Err(ProviderError::Observation(failure)); }
                        },
                        command = receive.recv() => match command {
                            Some(Command::Bind { writer, reply }) => {
                                if let IntakeState::Unbound(pending) = &mut state {
                                    let mut retained = VecDeque::new();
                                    while let Some(event) = pending.pop_front() {
                                        if event.event_type == "session.error" && !crate::events::decoder::child_event(&event) {
                                            publish_session_error(&writer, &mut session_diagnostics, &event).await?;
                                        } else if !child_event(&event) && mcp_event(&event) {
                                            publish_mcp_notice(&writer, &mut session_diagnostics, &event).await?;
                                        } else if !child_event(&event)
                                            && let Some(activity) = super::notice::session(&event, writer.scope().thread_id()) {
                                            publish_session_diagnostic(&writer, &mut session_diagnostics, &event, activity).await?;
                                        } else { retained.push_back(event); }
                                    }
                                    *pending = retained;
                                }
                                binding_writer = Some(*writer);
                                let _ = reply.send(Ok(()));
                            },
                            Some(Command::Attach { generation, context, reply }) => {
                                if matches!(state, IntakeState::Active { .. }) {
                                    let _ = reply.send(Err(native_failure(forge_provider_api::ProviderOperation::TurnStart, forge_provider_api::ProviderFailureKind::Rejected)));
                                    continue;
                                }
                                let (sender, receiver) = mpsc::unbounded_channel();
                                if let IntakeState::Retained(previous) = &state && !Arc::ptr_eq(previous, &context) {
                                    retired.push(previous.clone());
                                }
                                if let IntakeState::Unbound(pending) = &mut state {
                                    for event in pending.drain(..) {
                                        sender.send(event).map_err(|_| ProviderError::Observation(ObservationFailure::Disconnected))?;
                                    }
                                }
                                state = IntakeState::Active { generation, context, sender };
                                let _ = reply.send(Ok(receiver));
                            },
                            Some(Command::Release { generation }) => {
                                if let IntakeState::Active { generation: active, context, .. } = &state && *active == generation {
                                    state = IntakeState::Retained(context.clone());
                                }
                            },
                            Some(Command::Close { reply }) => { closing = Some(reply); return Ok(()); },
                            None => return Ok(()),
                        },
                        event = stream.recv() => {
                            let event = event.map_err(|error| {
                                error.into_provider().unwrap_or_else(|error| {
                                    crate::error::contextual_failure(
                                        ProviderOperation::ThreadClose,
                                        ProviderFailureKind::Transport,
                                        error,
                                    )
                                })
                            })?;
                            let child = crate::events::decoder::child_event(&event);
                            if !child && mcp_event(&event) {
                                statuses.lock().expect("MCP status lock poisoned").observe(&event);
                                if let Some(writer) = &binding_writer {
                                    publish_mcp_notice(writer, &mut session_diagnostics, &event).await?;
                                    continue;
                                }
                            }
                            if event.event_type == "session.error" && !child
                                && let Some(writer) = &binding_writer {
                                publish_session_error(writer, &mut session_diagnostics, &event).await?;
                                continue;
                            }
                            if !child && let Some(writer) = &binding_writer
                                && let Some(activity) = super::notice::session(&event, writer.scope().thread_id()) {
                                publish_session_diagnostic(writer, &mut session_diagnostics, &event, activity).await?;
                                continue;
                            }
                            let mut original = None;
                            for retained in &retired {
                                if retained.lock().await.decoder.owns_event(&event) {
                                    if original.is_some() {
                                        return Err(ProviderError::Observation(ObservationFailure::ownership_conflict()));
                                    }
                                    original = Some(retained.clone());
                                }
                            }
                            if let Some(original) = original {
                                decode_retained(&original, event, &observations).await?;
                                continue;
                            }
                            match &mut state {
                                IntakeState::Unbound(pending) => {
                                    pending.push_back(event);
                                },
                                IntakeState::Active { sender, context, .. } => {
                                    if let Err(error) = sender.send(event) {
                                        let retained = context.clone();
                                        decode_retained(&retained, error.0, &observations).await?;
                                        state = IntakeState::Retained(retained);
                                    }
                                },
                                IntakeState::Retained(context) => decode_retained(context, event, &observations).await?,
                            }
                        },
                    }
                }
            }.await;
            let cleanup = stream
                .close()
                .await
                .map_err(crate::error::subscription_cleanup_failure);
            let current = match state {
                IntakeState::Active {
                    context, sender, ..
                } => {
                    drop(sender);
                    Some(context)
                }
                IntakeState::Retained(context) => Some(context),
                IntakeState::Unbound(_) => None,
            };
            if let Some(error) = result.as_ref().err().or_else(|| cleanup.as_ref().err()) {
                let stage = if result.is_err() {
                    "Copilot SDK event intake"
                } else {
                    "Copilot SDK subscription cleanup"
                };
                native.fail(ObservationFailure::Protocol.at_provider_stage(stage, error));
                let reason = native
                    .failure()
                    .expect("generation failure is sticky after publication");
                if let Some(context) = &current {
                    context.lock().await.sink.fail(
                        forge_provider_api::events::EventDeliveryError::Observation(reason),
                    );
                }
            }
            if let Some(reply) = closing {
                let _ = reply.send(());
            }
            match (result, cleanup) {
                (Err(primary), Err(cleanup)) => Err(forge_provider_runtime::error::with_cleanup(
                    primary,
                    vec![cleanup],
                )),
                (_, cleanup) => cleanup,
            }
        });
        Self {
            mcp,
            commands,
            failure,
            client,
            task: Mutex::new(Some(task)),
            observation_times,
        }
    }

    /// Publish thread errors immediately even before the first prompt creates a decoder.
    pub(crate) async fn bind(&self, writer: AdapterActivityWriter) -> Result<(), ProviderError> {
        let (reply, response) = oneshot::channel();
        self.commands
            .send(Command::Bind {
                writer: Box::new(writer),
                reply,
            })
            .map_err(|_| self.closed())?;
        response.await.map_err(|_| self.closed())?
    }

    pub(crate) async fn attach(
        &self,
        context: Arc<Mutex<TurnContext>>,
    ) -> Result<TurnReceiver, ProviderError> {
        if let Some(failure) = self.failure.borrow().clone() {
            return Err(ProviderError::Observation(failure));
        }
        let generation = DeliveryGeneration(uuid::Uuid::new_v4());
        context.lock().await.sink.invocation_scope()?;
        let (reply, response) = oneshot::channel();
        self.commands
            .send(Command::Attach {
                generation,
                context,
                reply,
            })
            .map_err(|_| self.closed())?;
        let receiver = response.await.map_err(|_| self.closed())??;
        Ok(TurnReceiver {
            receiver,
            commands: self.commands.clone(),
            generation,
            failure: self.failure.clone(),
            state: TurnReceiveState::Live,
            observation_times: self.observation_times.clone(),
        })
    }

    pub(crate) async fn close(&self) -> Result<(), ProviderError> {
        let mut task = self.task.lock().await;
        let Some(pending) = task.as_mut() else {
            return Ok(());
        };
        let (reply, response) = oneshot::channel();
        if self.commands.send(Command::Close { reply }).is_ok() {
            let _ = response.await;
        }
        let result = pending.await.map_err(|error| {
            crate::error::native_failure(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderFailureKind::Protocol,
            )
            .with_source(error)
        })?;
        task.take();
        result
    }

    /// Report whether the shared native transport has already been stopped.
    pub(crate) fn client_stopped(&self) -> bool {
        self.client.is_stopped()
    }

    fn closed(&self) -> ProviderError {
        ProviderError::Observation(
            self.failure
                .borrow()
                .clone()
                .unwrap_or(ObservationFailure::Disconnected),
        )
    }
}

impl Drop for SessionIntake {
    fn drop(&mut self) {
        if let Some(task) = self.task.get_mut().take() {
            task.abort();
        }
    }
}

impl TurnReceiver {
    /// Get first SDK receipt time for an event held behind native send acknowledgement.
    pub(crate) fn receipt_time(&self, event: &SessionEvent) -> (i64, std::time::Instant) {
        self.observation_times.receipt_time(event)
    }

    /// Preserve sticky observation loss during an auxiliary history read.
    pub(crate) fn ensure_healthy(&self) -> Result<(), ProviderError> {
        match self.failure.borrow().clone() {
            Some(failure) => Err(ProviderError::Observation(failure)),
            None => Ok(()),
        }
    }

    /// Fence new writes on loss, drain the accepted prefix, then preserve its first typed failure.
    pub(crate) async fn recv(&mut self) -> Result<SessionEvent, ProviderError> {
        let mut failure = self.failure.clone();
        loop {
            if let TurnReceiveState::Failed(reason) = &self.state {
                return self
                    .receiver
                    .try_recv()
                    .map_err(|_| ProviderError::Observation(reason.clone()));
            }
            let reported = failure.borrow().clone();
            if let Some(reason) = reported {
                self.receiver.close();
                self.state = TurnReceiveState::Failed(reason);
                continue;
            }
            tokio::select! {
                biased;
                changed = failure.changed() => {
                    if changed.is_err() {
                        self.receiver.close();
                        self.state = TurnReceiveState::Failed(ObservationFailure::Disconnected);
                    }
                }
                event = self.receiver.recv() => match event {
                    Some(event) => return Ok(event),
                    None => {
                        let reason = failure.borrow().clone().unwrap_or(ObservationFailure::Disconnected);
                        self.state = TurnReceiveState::Failed(reason);
                    }
                }
            }
        }
    }
}

impl Drop for TurnReceiver {
    fn drop(&mut self) {
        let _ = self.commands.send(Command::Release {
            generation: self.generation,
        });
    }
}

async fn decode_retained(
    context: &Arc<Mutex<TurnContext>>,
    event: SessionEvent,
    observations: &ObservationTimes,
) -> Result<(), ProviderError> {
    let mut context = context.lock().await;
    let TurnContext {
        decoder,
        output,
        sink,
    } = &mut *context;
    if !crate::events::decoder::child_event(&event)
        && event.event_type == "assistant.turn_start"
        && !decoder.owns_event(&event)
        && decoder
            .root_address()
            .is_none_or(|address| address.turn_id.as_str() != event.id)
    {
        return Err(ProviderError::Observation(
            ObservationFailure::UnexpectedExecution,
        ));
    }
    decoder
        .decode_at(&event, observations.observed_at(&event), output, sink)
        .await?;
    Ok(())
}

/// Identify malformed SDK error events without retaining their payloads in notices.
#[derive(Debug, thiserror::Error)]
enum SessionErrorViolation {
    #[error("a session error changed after publication")]
    ConflictingReplay,
    #[error("a session error has no identity")]
    MissingIdentity,
}

/// Deduplicate session errors without assigning them to whichever turn is currently visible.
async fn publish_session_error(
    writer: &AdapterActivityWriter,
    observed: &mut HashMap<String, ReplayDigest>,
    event: &SessionEvent,
) -> Result<(), ProviderError> {
    let activity = crate::error::session_error(
        writer.scope().thread_id().clone(),
        crate::transport::wire::fields(&event.data),
    );
    publish_session_diagnostic(writer, observed, event, activity).await
}

fn mcp_event(event: &SessionEvent) -> bool {
    matches!(
        event.event_type.as_str(),
        "session.mcp_servers_loaded"
            | "session.mcp_server_status_changed"
            | "session.mcp_server_removed"
            | "session.mcp_server_needs_reconnect"
            | "mcp.oauth_required"
            | "mcp.headers_refresh_required"
    )
}

async fn publish_mcp_notice(
    writer: &AdapterActivityWriter,
    observed: &mut HashMap<String, ReplayDigest>,
    event: &SessionEvent,
) -> Result<(), ProviderError> {
    if let Some(activity) = super::notice::mcp(event, writer.scope().thread_id()) {
        publish_session_diagnostic(writer, observed, event, activity).await?;
    }
    Ok(())
}

async fn publish_session_diagnostic(
    writer: &AdapterActivityWriter,
    observed: &mut HashMap<String, ReplayDigest>,
    event: &SessionEvent,
    activity: AdapterActivity,
) -> Result<(), ProviderError> {
    let digest = ReplayDigest::payload(event);
    if let Some(previous) = observed.get(&event.id) {
        if previous != &digest {
            return Err(ProviderError::Observation(ObservationFailure::Protocol.with_cause(
                "Copilot reused a session diagnostic ID with different contents",
                SessionErrorViolation::ConflictingReplay,
            )));
        }
        return Ok(());
    }
    if event.id.trim().is_empty() {
        return Err(ProviderError::Observation(ObservationFailure::Protocol.with_cause(
            "Copilot session diagnostic omitted its event ID",
            SessionErrorViolation::MissingIdentity,
        )));
    }
    writer.send_wait(activity).await?;
    observed.insert(event.id.clone(), digest);
    Ok(())
}

fn native_failure(
    operation: forge_provider_api::ProviderOperation,
    kind: forge_provider_api::ProviderFailureKind,
) -> ProviderError {
    ProviderError::from(forge_provider_api::ProviderFailure::new(operation, kind))
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_provider_api::{BindingId, InvocationScope};
    use copilot_sdk::Client;

    /// Construct native envelopes without contacting a billable provider.
    fn event(id: &str, kind: &str, contents: impl serde::Serialize) -> SessionEvent {
        crate::test_peer::event(id, None, None, kind, "2026-11-05T00:00:00Z", contents)
    }

    /// Create an independent retained decoder on the same host binding.
    async fn context(label: &str) -> (TurnContext, forge_provider_api::ProviderEventStream) {
        let scope =
            InvocationScope::new(forge_provider_api::testing::root_thread("session"), label);
        let (sink, stream) =
            forge_provider_api::events::channel(BindingId::new("intake").unwrap(), scope.clone());
        let sink = sink.activity_writer();
        let mut decoder = CopilotEventDecoder::new(scope, ".".into());
        let mut output = ProviderCompletion {
            provider_session_id: Some("native".try_into().unwrap()),
            ..Default::default()
        };
        decoder
            .decode(
                &event(
                    &format!("start-{label}"),
                    "assistant.turn_start",
                    crate::test_peer::turn("0"),
                ),
                &mut output,
                &sink,
            )
            .await
            .unwrap();
        (
            TurnContext {
                decoder,
                output,
                sink,
            },
            stream,
        )
    }

    async fn decode(context: &mut TurnContext, event: SessionEvent) -> crate::failure::Result<()> {
        context
            .decoder
            .decode(&event, &mut context.output, &context.sink)
            .await?;
        Ok(())
    }

    /// Report each idle diagnostic once, without assigning it to a turn.
    #[tokio::test]
    async fn provider_error_message_idle_session_keeps_binding_scope() -> crate::failure::Result<()>
    {
        let thread_id = forge_provider_api::testing::root_thread("session");
        let (sink, mut stream) = forge_provider_api::events::channel(
            BindingId::new("intake").unwrap(),
            forge_provider_api::EventScope::Binding {
                thread_id: thread_id.clone(),
            },
        );
        let writer = sink.activity_writer();
        let mut observed = HashMap::new();
        let diagnostic = event("native-id", "session.error", {
            #[derive(serde::Serialize)]
            #[serde(rename_all = "camelCase")]
            struct SessionError<'a> {
                error_type: &'a str,
                message: &'a str,
                data: &'a str,
            }
            SessionError {
                error_type: "unfamiliar",
                message: "  δ\nnext  ",
                data: "private",
            }
        });
        for _ in 0..2 {
            publish_session_error(&writer, &mut observed, &diagnostic).await?;
        }
        let forge_provider_api::ProviderEvent::Thread {
            thread_id: owner,
            event: forge_provider_api::ThreadEvent::Error { error, message },
        } = stream.try_recv().unwrap().event
        else {
            panic!("expected a nonterminal thread diagnostic");
        };
        assert_eq!(owner, thread_id);
        assert_eq!(
            error.kind(),
            forge_provider_api::ProviderFailureKind::Unknown
        );
        assert_eq!(message.as_deref(), Some("  δ\nnext  "));
        assert!(stream.try_recv().is_err());
        Ok(())
    }

    /// Publish root occupancy on the Harness thread, not Copilot's native session ID.
    #[tokio::test]
    async fn root_context_usage_reaches_harness() -> crate::failure::Result<()> {
        let (mut context, mut stream) = context("occupancy").await;
        decode(
            &mut context,
            event("usage", "session.usage_info", {
                #[derive(serde::Serialize)]
                #[serde(rename_all = "camelCase")]
                struct Usage {
                    current_tokens: u64,
                    token_limit: u64,
                }
                Usage {
                    current_tokens: 68000,
                    token_limit: 272000,
                }
            }),
        )
        .await?;
        let usage = context
            .output
            .metrics
            .context_usage
            .as_ref()
            .expect("root context usage");
        assert_eq!((usage.used, usage.size), (68_000, 272_000));
        while let Ok(envelope) = stream.try_recv() {
            if let forge_provider_api::ProviderEvent::Thread {
                thread_id,
                event: forge_provider_api::ThreadEvent::ContextUsage(reported),
            } = envelope.event
            {
                assert_eq!(&thread_id, context.sink.scope().thread_id());
                assert_eq!(&reported, usage);
                return Ok(());
            }
        }
        crate::failure::bail!("missing root context usage event")
    }

    /// Runtime discovery requires a successful original tool and deduplicates repeated load reports.
    #[tokio::test]
    async fn instruction_discovery_requires_native_provenance_and_success()
    -> crate::failure::Result<()> {
        let (mut context, mut stream) = context("instructions").await;
        let instruction = "\n<system_reminder>\nCustom instructions from nested/AGENTS.md. Apply these to any code you write here:\n\nRules\n</system_reminder>";
        decode(
            &mut context,
            event(
                "tool-start",
                "tool.execution_start",
                crate::fixture::started(
                    "read",
                    "view",
                    Some(crate::fixture::path("nested/sample.txt")),
                ),
            ),
        )
        .await?;
        #[derive(serde::Serialize)]
        #[serde(rename_all = "camelCase")]
        struct Execution<'a> {
            tool_call_id: &'a str,
            tool_result: ToolResult<'a>,
        }
        #[derive(serde::Serialize)]
        #[serde(rename_all = "camelCase")]
        struct ToolResult<'a> {
            result_type: &'a str,
            new_messages: [Message<'a>; 1],
        }
        #[derive(serde::Serialize)]
        struct Message<'a> {
            source: &'a str,
            content: &'a str,
        }
        for (id, result, source) in [
            ("denied", "denied", "instruction-discovery"),
            ("untrusted", "success", "other"),
            ("loaded", "success", "instruction-discovery"),
            ("duplicate", "success", "instruction-discovery"),
        ] {
            decode(
                &mut context,
                event(
                    id,
                    "model.tool_execution",
                    Execution {
                        tool_call_id: "read",
                        tool_result: ToolResult {
                            result_type: result,
                            new_messages: [Message {
                                source,
                                content: instruction,
                            }],
                        },
                    },
                ),
            )
            .await?;
        }
        let mut reads = Vec::new();
        while let Ok(envelope) = stream.try_recv() {
            if let forge_provider_api::ProviderEvent::Turn {
                event: forge_provider_api::TurnEvent::InstructionRead(read),
                ..
            } = envelope.event
            {
                reads.push(read);
            }
        }
        assert_eq!(reads.len(), 1);
        assert_eq!(reads[0].file_name, "AGENTS.md");
        Ok(())
    }

    /// The retraction request owns its truncation result, so the echoed notification is silent.
    #[tokio::test]
    async fn history_truncation_echo_is_not_reported_as_unsupported() -> crate::failure::Result<()>
    {
        let (mut context, mut stream) = context("rewind").await;
        decode(
            &mut context,
            event("rewind", "session.snapshot_rewind", {
                #[derive(serde::Serialize)]
                #[serde(rename_all = "camelCase")]
                struct Truncation<'a> {
                    up_to_event_id: &'a str,
                    events_removed: u64,
                    event_ids: [&'a str; 2],
                }
                Truncation {
                    up_to_event_id: "input",
                    events_removed: 2,
                    event_ids: ["input", "answer"],
                }
            }),
        )
        .await?;
        while let Some(envelope) = stream.try_next()? {
            assert!(
                !matches!(
                    envelope.event,
                    forge_provider_api::ProviderEvent::Provider {
                        event: forge_provider_api::ProviderConnectionEvent::Warning(_)
                    }
                ),
                "the adapter's own history truncation produced a warning"
            );
        }
        Ok(())
    }

    /// Create a session reader whose producer remains owned until explicit close.
    async fn fixture() -> (SessionIntake, mpsc::Sender<SessionEvent>) {
        let (read, _read_peer) = tokio::io::duplex(4096);
        let (write, _write_peer) = tokio::io::duplex(4096);
        let client = Client::from_streams(copilot_sdk::ClientMode::CodingAgent, read, write, std::env::temp_dir()).unwrap();
        let (sender, receiver) = mpsc::channel(32);
        let producer = tokio::spawn(std::future::pending::<crate::failure::Result<()>>());
        (
            SessionIntake::new(
                SessionEventStream::fixture(receiver, producer),
                ClientGeneration::new(client, None),
            ),
            sender,
        )
    }

    /// Preserve event order across an attachment without filling the SDK channel.
    #[tokio::test]
    async fn queued_events_precede_live_events_after_attachment() -> crate::failure::Result<()> {
        let (intake, sender) = fixture().await;
        let (context, _events) = context("burst").await;
        for id in ["first", "second"] {
            sender
                .send(event(
                    id,
                    "assistant.streaming_delta",
                    crate::test_peer::Empty {},
                ))
                .await
                .expect("the intake fixture retains its event receiver");
        }
        let mut receiver = intake.attach(Arc::new(Mutex::new(context))).await?;
        sender
            .send(event(
                "third",
                "assistant.streaming_delta",
                crate::test_peer::Empty {},
            ))
            .await
            .expect("the intake fixture retains its event receiver");
        for id in ["first", "second", "third"] {
            assert_eq!(receiver.recv().await?.id, id);
        }
        intake.close().await?;
        Ok(())
    }

    /// Preserve both observation loss and an independent subscription reader failure.
    #[tokio::test]
    async fn close_retains_observation_and_subscription_collection_failures() {
        let (read, _read_peer) = tokio::io::duplex(4096);
        let (write, _write_peer) = tokio::io::duplex(4096);
        let client = Client::from_streams(copilot_sdk::ClientMode::CodingAgent, read, write, std::env::temp_dir()).unwrap();
        let generation = ClientGeneration::new(client, None);
        generation.fail(ObservationFailure::Disconnected);
        let (_events, receiver) = mpsc::channel(1);
        let (finished, completed) = oneshot::channel();
        let producer = tokio::spawn(async move {
            finished.send(()).unwrap();
            panic!("subscription worker panic detail");
        });
        completed.await.unwrap();
        let intake =
            SessionIntake::new(SessionEventStream::fixture(receiver, producer), generation);

        let error = intake.close().await.unwrap_err();
        let ProviderError::Combined { primary, secondary } = error else {
            panic!("close lost the subscription collection failure");
        };
        assert!(matches!(
            *primary,
            ProviderError::Observation(ref failure)
                if failure.kind() == forge_provider_api::lifecycle::ObservationFailureKind::Disconnected
        ));
        assert_eq!(secondary.len(), 1);
        assert_eq!(
            secondary[0].message(),
            Some("the Copilot subscription reader panicked during collection"),
        );
    }

    /// Preserve concise reasoning as status-eligible summaries for streaming and snapshot delivery.
    #[tokio::test]
    async fn concise_reasoning_reaches_status_as_summary() -> crate::failure::Result<()> {
        use forge_provider_api::{
            ItemCompletion, ItemEvent, ItemStart, ProviderEvent, ReasoningKind,
        };

        for streamed in [false, true] {
            let (mut context, mut events) = context("reasoning").await;
            if streamed {
                decode(
                    &mut context,
                    event("reasoning-delta", "assistant.reasoning_delta", {
                        #[derive(serde::Serialize)]
                        #[serde(rename_all = "camelCase")]
                        struct Delta<'a> {
                            reasoning_id: &'a str,
                            delta_content: &'a str,
                        }
                        Delta {
                            reasoning_id: "summary",
                            delta_content: "Inspecting",
                        }
                    }),
                )
                .await?;
            }
            decode(
                &mut context,
                event("reasoning-complete", "assistant.reasoning", {
                    #[derive(serde::Serialize)]
                    #[serde(rename_all = "camelCase")]
                    struct Reasoning<'a> {
                        reasoning_id: &'a str,
                        content: &'a str,
                    }
                    Reasoning {
                        reasoning_id: "summary",
                        content: "Inspecting the status adapter.",
                    }
                }),
            )
            .await?;
            let mut reasoning = Vec::new();
            while let Some(event) = events.try_next()? {
                if let ProviderEvent::Item { item_id, event, .. } = event.event {
                    reasoning.push((item_id, event));
                }
            }
            assert_eq!(reasoning.len(), 2);
            assert_eq!(reasoning[0].0, reasoning[1].0);
            assert!(
                matches!(&reasoning[0].1,
                    ItemEvent::Started(ItemStart::Reasoning(start))
                        if start.kind == ReasoningKind::Summary
                            && start.text.as_str() == if streamed { "Inspecting" } else { "Inspecting the status adapter." }
                ),
                "concise reasoning cannot reach the summary-only status renderer: {reasoning:?}"
            );
            assert!(matches!(&reasoning[1].1,
                ItemEvent::Completed(ItemCompletion::Reasoning(completion))
                    if completion.text.as_str() == "Inspecting the status adapter."
            ));
        }
        Ok(())
    }
}
